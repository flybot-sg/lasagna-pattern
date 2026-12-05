(ns sg.flybot.pullable.remote.transports-node-test
  "The SSE client, and CBOR over WebSockets, on ClojureScript (node),
   against the JVM server in `sync-test-server` (`bb cljs-test`). The
   server's data is shared with `sync-node-test`: these tests change only
   attributes of their own (`:sse-note`, `:cbor-note`, `:sse-big`)."
  (:require
   [cljs.test :refer [deftest is testing async]]
   [clojure.string :as str]
   [sg.flybot.pullable.remote.format :as format]
   [sg.flybot.pullable.remote.format.cbor :as cbor]
   [sg.flybot.pullable.remote.sync :as remote-sync]
   [sg.flybot.pullable.remote.sync.sse :as sse]
   [sg.flybot.pullable.remote.sync.ws :as ws]
   [sg.flybot.pullable.sync.connection :as conn]
   [sg.flybot.pullable.sync.lww :as lww]
   [goog.date :as gdate]
   ["http" :as http]))

(def ^:private ws-url (.. js/process -env -SYNC_URL))
(def ^:private sse-url (some-> ws-url (str/replace #"^ws" "http") (str/replace #"/sync$" "/sse")))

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

(defn- run-steps [done steps]
  (if-let [[step & more] (seq steps)]
    (step #(run-steps done more))
    (done)))

(defn- wait-for [what pred next]
  (let [deadline (+ (js/Date.now) 5000)]
    (letfn [(poll []
              (cond
                (pred)                      (do (is true what) (next))
                (> (js/Date.now) deadline)  (do (is false (str "timed out waiting for " what)) (next))
                :else                       (js/setTimeout poll 20)))]
      (poll))))

(def ^:private statuses (atom {}))

(defn- sse-client
  ([actor] (sse-client actor {}))
  ([actor opts]
   (swap! statuses assoc actor [])
   (remote-sync/connect (sse/transport sse-url)
                        (merge {:replica   (lww/replica (assoc layout :actor actor))
                                :retry-ms  [50 200]
                                :handlers  handlers
                                :on-status #(swap! statuses update actor conj %)}
                               opts))))

(defn- subscribe [c seen]
  (fn [next]
    (conn/subscribe! c :mine '{:posts ?all} {:mode :replica :scope [:member]}
                     #(reset! seen %)
                     (fn [r] (reset! seen r) (next)))))

(defn- post [seen id]
  (some #(when (= id (:post/id %)) %) (get-in @seen [:result 'all])))

(defn- change [c id attr v ack]
  (fn [next]
    (conn/change! c :mine #(assoc-in % [:posts {:post/id id} attr] v)
                  (fn [r] (reset! ack r) (next)))))

;;=============================================================================
;; SSE
;;=============================================================================

(deftest sse-replica-test
  (async done
    (let [c1 (sse-client "s1") c2 (sse-client "s2")
          s1 (atom nil) s2 (atom nil)
          ack (atom nil)]
      (run-steps
       #(do (remote-sync/close! c1) (remote-sync/close! c2) (done))
       [(subscribe c1 s1)
        (fn [next]
          (testing "the member's replica, over an event stream"
            (is (= [1 2 3] (map :post/id (get-in @s1 [:result 'all]))))
            (is (not-any? :secret (get-in @s1 [:result 'all])))
            (is (instance? gdate/Date (:on (post s1 3))) "with handlers"))
          (next))
        (subscribe c2 s2)
        (change c1 1 :sse-note "hello" ack)
        (fn [next]
          (testing "a change POSTed is acked and pushed to the other client"
            (is (uuid? (:result @ack)))
            (wait-for "c2 to see it" #(= "hello" (:sse-note (post s2 1))) next)))]))))

(deftest sse-large-messages-test
  (async done
    (let [c1  (sse-client "s3") c2 (sse-client "s4")
          s1  (atom nil) s2 (atom nil)
          big (apply str (repeat 60000 "é😀x"))
          ack (atom nil)]
      (run-steps
       #(do (remote-sync/close! c1) (remote-sync/close! c2) (done))
       [(subscribe c1 s1)
        (fn [next]
          (testing "a large snapshot arrives whole"
            (is (= 120000 (count (:body (post s1 1))))))
          (next))
        (subscribe c2 s2)
        (change c1 3 :sse-big big ack)
        (fn [next]
          (testing "so does a large change, and its push"
            (is (uuid? (:result @ack)))
            (wait-for "c2 to get it" #(= big (:sse-big (post s2 3))) next)))]))))

(deftest sse-reconnect-test
  (async done
    (let [c1  (sse-client "s5" {:retry-ms [300 300]})
          c2  (sse-client "s6")
          s1  (atom nil) s2 (atom nil)
          ack (atom nil)]
      (run-steps
       #(do (remote-sync/close! c1) (remote-sync/close! c2) (done))
       [(subscribe c1 s1)
        (subscribe c2 s2)
        (fn [next]
          (remote-sync/reconnect! c1)
          (wait-for "c1 to close" #(not (remote-sync/open? c1)) next))
        (fn [next]
          (testing "a change made while c1 is away reaches it after reconnecting"
            (conn/change! c2 :mine #(assoc-in % [:posts {:post/id 2} :sse-note] "while away") (fn [_]))
            (wait-for "c1 to see it" #(= "while away" (:sse-note (post s1 2))) next)))
        (fn [next]
          (is (= [:open :closed :open] (get @statuses "s5")))
          (remote-sync/reconnect! c1)
          (wait-for "c1 to close again" #(not (remote-sync/open? c1)) next))
        (fn [next]
          (testing "an edit made offline is sent on reconnect"
            (conn/change! c1 :mine #(assoc-in % [:posts {:post/id 2} :sse-note] "offline")
                          (fn [r] (reset! ack r)))
            (is (= "offline" (:sse-note (post s1 2))))
            (wait-for "the ack" #(some? @ack) next)))
        (fn [next]
          (is (uuid? (:result @ack)))
          (wait-for "c2 to see it" #(= "offline" (:sse-note (post s2 2))) next))]))))

(deftest sse-handlers-test
  (async done
    (let [c (sse-client "s7")
          s (atom nil)]
      (run-steps
       #(do (remote-sync/close! c) (done))
       [(subscribe c s)
        (fn [next]
          (testing "a value with no handler: the change fails and is rolled back"
            (conn/change! c :mine #(assoc-in % [:posts {:post/id 3} :sse-note] (js/Map.))
                          (fn [r]
                            (is (= :send (-> r :error :type)))
                            (is (nil? (:sse-note (post s 3))))
                            (next)))))]))))

(deftest sse-binary-only-test
  (is (thrown-with-msg? js/Error #"carry text"
                        (remote-sync/connect (sse/transport sse-url)
                                             {:replica (lww/replica (assoc layout :actor "s8"))
                                              :formats [(cbor/cbor)]}))))

(deftest sse-close-test
  (async done
    (let [c (sse-client "s9")]
      (wait-for "open" #(remote-sync/open? c)
                (fn []
                  (remote-sync/close! c)
                  (js/setTimeout (fn []
                                   (is (= [:open :closed] (get @statuses "s9")))
                                   (done))
                                 300))))))

;;=============================================================================
;; Reading an event stream
;;=============================================================================

(defn- raw-sse
  "Call `(f url stop)` with a server that writes `parts` of an event
   stream, one every 50ms, then holds it open."
  [parts f]
  (let [res* (atom nil)
        srv  (http/createServer
              (fn [_ ^js res]
                (reset! res* res)
                (.writeHead res 200 #js {"Content-Type" "text/event-stream"})
                (letfn [(write [ps]
                          (when-let [[p & more] (seq ps)]
                            (.write res p)
                            (js/setTimeout #(write more) 50)))]
                  (write parts))))]
    (.listen srv 0 "127.0.0.1"
             #(f (str "http://127.0.0.1:" (.-port (.address srv)) "/sse")
                 (fn [] (some-> ^js @res* .end) (.close srv))))))

(defn- watch-statuses
  "Connect over SSE to `url`; once `pred` holds of the statuses seen (or
   after 5s), call `(next statuses)`."
  [url transport-opts pred next]
  (let [seen (atom [])
        c    (remote-sync/connect (sse/transport url transport-opts)
                                  {:replica   (lww/replica (assoc layout :actor "raw"))
                                   :formats   [(format/edn)]
                                   :retry-ms  [60000 60000]
                                   :on-status #(swap! seen conj %)})]
    (wait-for "the statuses" #(pred @seen)
              (fn [] (let [s @seen] (remote-sync/close! c) (next s))))))

(deftest sse-line-endings-test
  (async done
    (raw-sse [": hi\r\n" "event: format\r" "\ndata: edn\r" "\r"]
             (fn [url stop]
               (watch-statuses url {} #(= [:open] %)
                               (fn [seen]
                                 (testing "lines end at \\r\\n, \\r or \\n, and a \\r\\n cut between two reads is one end"
                                   (is (= [:open] seen)))
                                 (stop)
                                 (done)))))))

(deftest sse-line-limit-test
  (async done
    (raw-sse ["event: format\ndata: edn\n\ndata: " (apply str (repeat 10000 "x"))]
             (fn [url stop]
               (watch-statuses url {:max-size 100} #(= [:open :closed] %)
                               (fn [seen]
                                 (testing "a stream whose line never ends is closed by the client"
                                   (is (= [:open :closed] seen)))
                                 (stop)
                                 (done)))))))

;;=============================================================================
;; CBOR and EDN over WebSockets
;;=============================================================================

(defn- ws-client [actor fmt]
  (remote-sync/connect (ws/transport ws-url)
                       {:replica  (lww/replica (assoc layout :actor actor))
                        :retry-ms [50 200]
                        :handlers handlers
                        :formats  [fmt]}))

(deftest ws-formats-test
  (async done
    (let [c1 (ws-client "w1" (cbor/cbor {:handlers handlers}))
          c2 (ws-client "w2" (format/edn {:handlers handlers}))
          s1 (atom nil) s2 (atom nil)
          ack (atom nil)]
      (run-steps
       #(do (remote-sync/close! c1) (remote-sync/close! c2) (done))
       [(subscribe c1 s1)
        (fn [next]
          (testing "CBOR, in binary frames: chunks of a large snapshot, and handlers"
            (is (= 120000 (count (:body (post s1 1)))))
            (is (instance? gdate/Date (:on (post s1 3)))))
          (next))
        (subscribe c2 s2)
        (change c1 1 :cbor-note "from cbor" ack)
        (fn [next]
          (testing "a CBOR client's change reaches an EDN client"
            (is (uuid? (:result @ack)))
            (wait-for "c2 to see it" #(= "from cbor" (:cbor-note (post s2 1))) next)))]))))
