(ns sg.flybot.pullable.remote.sync-node-test
  "The WebSocket client on ClojureScript (node), against the JVM server in
   `sync-test-server`, whose URL `bb cljs-test` passes in `SYNC_URL`.
   Each test works on its own post, since the server's data is shared."
  (:require
   [cljs.test :refer [deftest is testing async]]
   [sg.flybot.pullable.remote.sync :as remote-sync]
   [sg.flybot.pullable.remote.sync.ws :as ws]
   [sg.flybot.pullable.sync.connection :as conn]
   [sg.flybot.pullable.sync.lww :as lww]
   [goog.date :as gdate]))

(def ^:private url (.. js/process -env -SYNC_URL))

;; the server's java.time.LocalDate, as a goog.date.Date here
(def ^:private handlers
  {'time/date {:type  gdate/Date
               :write #(.toIsoString ^js % true)
               :read  #(gdate/Date.fromIsoString %)}})

(def ^:private layout
  {:collections {[:posts] :post/id}
   :types       {'[:posts ?_ :likes] :counter}})

;;=============================================================================
;; Helpers
;;=============================================================================

(defn- run-steps
  "Run `steps`, each a fn of `next`, one after another, then `done`."
  [done steps]
  (if-let [[step & more] (seq steps)]
    (step #(run-steps done more))
    (done)))

(defn- wait-for
  "Call `next` once `(pred)` is truthy, polling for up to 5s; on timeout,
   fail with `what` and call `next` anyway."
  [what pred next]
  (let [deadline (+ (js/Date.now) 5000)]
    (letfn [(poll []
              (cond
                (pred)                      (do (is true what) (next))
                (> (js/Date.now) deadline)  (do (is false (str "timed out waiting for " what)) (next))
                :else                       (js/setTimeout poll 20)))]
      (poll))))

(def ^:private statuses
  "actor -> the :open/:closed events of its connection"
  (atom {}))

(defn- client
  "A connection; its :open/:closed events go to `statuses`."
  ([actor] (client actor {}))
  ([actor opts]
   (swap! statuses assoc actor [])
   (remote-sync/connect (ws/transport url)
                        (merge {:replica   (lww/replica (assoc layout :actor actor))
                                :retry-ms  [50 200]
                                :handlers  handlers
                                :on-status #(swap! statuses update actor conj %)}
                               opts))))

(defn- subscribe
  "Step: subscribe `c` to its member posts, results into `seen`."
  [c seen]
  (fn [next]
    (conn/subscribe! c :mine '{:posts ?all} {:mode :replica :scope [:member]}
                     #(reset! seen %)
                     (fn [r] (reset! seen r) (next)))))

(defn- post [seen id]
  (some #(when (= id (:post/id %)) %) (get-in @seen [:result 'all])))

(defn- drop-socket!
  "Close `c`'s socket as a network failure would; it reconnects."
  [c]
  (remote-sync/reconnect! c))

;;=============================================================================
;; Tests
;;=============================================================================

(deftest url-given-test
  (is (string? url) "run through bb cljs-test, which starts the server"))

(deftest replica-test
  (async done
    (let [c1 (client "a1") c2 (client "a2")
          s1 (atom nil) s2 (atom nil)
          ack (atom nil)]
      (run-steps
       #(do (remote-sync/close! c1) (remote-sync/close! c2) (done))
       [(subscribe c1 s1)
        (fn [next]
          (testing "the member's replica, without what its tree hides"
            (is (= ["post 1" "post 2" "post 3"] (map :title (get-in @s1 [:result 'all]))))
            (is (not-any? :secret (get-in @s1 [:result 'all]))))
          (next))
        (subscribe c2 s2)
        (fn [next]
          (conn/change! c1 :mine #(assoc-in % [:posts {:post/id 1} :title] "ONE")
                        (fn [r] (reset! ack r) (next))))
        (fn [next]
          (testing "a change is acked and reaches the other client"
            (is (uuid? (:result @ack)))
            (wait-for "c2 to see ONE" #(= "ONE" (:title (post s2 1))) next)))
        (fn [next]
          (testing "both clients use :mine; each has its own"
            (is (not= (remote-sync/client-id c1) (remote-sync/client-id c2))))
          (next))]))))

(deftest concurrent-likes-test
  (async done
    (let [c1 (client "b1") c2 (client "b2")
          s1 (atom nil) s2 (atom nil)
          acks (atom 0)
          like (fn [c] (conn/change! c :mine #(update-in % [:posts {:post/id 2} :likes] inc)
                                     (fn [r] (when (uuid? (:result r)) (swap! acks inc)))))]
      (run-steps
       #(do (remote-sync/close! c1) (remote-sync/close! c2) (done))
       [(subscribe c1 s1)
        (subscribe c2 s2)
        (fn [next]
          (like c1)
          (like c2)
          (wait-for "both likes acked" #(= 2 @acks) next))
        (fn [next]
          (testing "both likes count on both clients"
            (wait-for "both clients at 2 likes"
                      #(= 2 (:likes (post s1 2)) (:likes (post s2 2)))
                      next)))]))))

(deftest reconnect-test
  (async done
    (let [c1  (client "c1" {:retry-ms [400 400]})
          c2  (client "c2")
          s1  (atom nil) s2 (atom nil)
          ack (atom nil)]
      (run-steps
       #(do (remote-sync/close! c1) (remote-sync/close! c2) (done))
       [(subscribe c1 s1)
        (subscribe c2 s2)
        (fn [next]
          (drop-socket! c1)
          (wait-for "c1 to close" #(not (remote-sync/open? c1)) next))
        (fn [next]
          (testing "a change made while c1 is away reaches it after reconnecting"
            (conn/change! c2 :mine #(assoc-in % [:posts {:post/id 3} :title] "while away") (fn [_]))
            (wait-for "c1 to see it" #(= "while away" (:title (post s1 3))) next)))
        (fn [next]
          (is (= [:open :closed :open] (get @statuses "c1")))
          (drop-socket! c1)
          (wait-for "c1 to close again" #(not (remote-sync/open? c1)) next))
        (fn [next]
          (testing "an edit made offline shows at once and is sent on reconnect"
            (conn/change! c1 :mine #(assoc-in % [:posts {:post/id 3} :title] "offline")
                          (fn [r] (reset! ack r)))
            (is (= "offline" (:title (post s1 3))))
            (wait-for "the ack" #(some? @ack) next)))
        (fn [next]
          (is (uuid? (:result @ack)))
          (wait-for "c2 to see it" #(= "offline" (:title (post s2 3))) next))]))))

(deftest view-test
  (async done
    (let [c (client "d1")]
      (conn/subscribe! c :titles '{:member {:posts {{:post/id 2} {:title ?t}}}} (fn [_])
                       (fn [r]
                         (is (= '{t "post 2"} (:result r)))
                         (remote-sync/close! c)
                         (done))))))

(def ^:private big-body (apply str (repeat 30000 "é😀x")))

(defn- hide
  "Step: hide posts `ids` from the member's tree on the server."
  [ids]
  (fn [next]
    (-> (js/fetch (str (.replace url #"^ws" "http") "/../hide?" (apply str (interpose "," ids))))
        (.then (fn [_] (next))))))

(deftest large-messages-test
  (async done
    (let [c1 (client "f1") c2 (client "f2")
          s1 (atom nil) s2 (atom nil)
          bigger (str big-body big-body)
          ack (atom nil)]
      (run-steps
       #(do (remote-sync/close! c1) (remote-sync/close! c2) (done))
       [(subscribe c1 s1)
        (fn [next]
          (testing "a snapshot over many frames arrives whole"
            (is (= big-body (:body (post s1 1)))))
          (next))
        (subscribe c2 s2)
        (fn [next]
          (conn/change! c1 :mine #(assoc-in % [:posts {:post/id 2} :body] bigger)
                        (fn [r] (reset! ack r) (next))))
        (fn [next]
          (testing "so does a large change from the client, and its push"
            (is (uuid? (:result @ack)))
            (wait-for "c2 to get the body" #(= bigger (:body (post s2 2))) next)))]))))

(deftest revoke-test
  (async done
    (let [c (client "g1" {:retry-ms [300 300]})
          s (atom nil)
          ids #(set (map :post/id (get-in @s [:result 'all])))]
      (run-steps
       #(do (remote-sync/close! c) (done))
       [(subscribe c s)
        (fn [next] (is (contains? (ids) 3)) (next))
        (fn [next]
          (drop-socket! c)
          (wait-for "closed" #(not (remote-sync/open? c)) next))
        (hide [3])
        (fn [next]
          (testing "a post hidden while disconnected is dropped on resuming"
            (wait-for "post 3 to go" #(and (remote-sync/open? c) (not (contains? (ids) 3))) next)))
        (hide [2 3])
        (fn [next]
          (testing "reconnect! does the same for a connected client"
            (remote-sync/reconnect! c)
            (wait-for "post 2 to go" #(= #{1} (ids)) next)))
        (hide [])]))))

(defn- server-get
  "Step: GET `path` on the test server, the body into `into`."
  [path into]
  (fn [next]
    (-> (js/fetch (str (.replace url #"^ws" "http") "/.." path))
        (.then #(.text %))
        (.then (fn [t] (reset! into t) (next))))))

(deftest handlers-test
  (async done
    (let [c   (client "h1")
          s   (atom nil)
          ack (atom nil)
          got (atom nil)]
      (run-steps
       #(do (remote-sync/close! c) (done))
       [(subscribe c s)
        (fn [next]
          (testing "the server's LocalDate arrives as a goog.date.Date"
            (let [d (:on (post s 3))]
              (is (instance? gdate/Date d))
              (is (= "2026-12-03" (when d (.toIsoString ^js d true))))))
          (next))
        (fn [next]
          (conn/change! c :mine #(assoc-in % [:posts {:post/id 3} :on] (gdate/Date. 2027 0 15))
                        (fn [r] (reset! ack r) (next))))
        (server-get "/date?3" got)
        (fn [next]
          (testing "and a new one is stored as a LocalDate"
            (is (uuid? (:result @ack)))
            (is (= "java.time.LocalDate 2027-01-15" @got)))
          (next))
        (fn [next]
          (testing "a value with no handler: the change fails and is rolled back"
            (conn/change! c :mine #(assoc-in % [:posts {:post/id 3} :at] (js/Map.))
                          (fn [r]
                            (is (= :send (-> r :error :type)))
                            (is (nil? (:at (post s 3))))
                            (next)))))]))))

(deftest close-test
  (async done
    (let [c (client "e1")]
      (wait-for "open" #(remote-sync/open? c)
                (fn []
                  (remote-sync/close! c)
                  (wait-for "closed" #(not (remote-sync/open? c))
                            (fn []
                              ;; no reconnecting after close!
                              (js/setTimeout (fn []
                                               (is (= [:open :closed] (get @statuses "e1")))
                                               (done))
                                             300))))))))
