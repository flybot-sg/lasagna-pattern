(ns sg.flybot.lasagna.remote.sync-test
  "sync over real connections: Jetty and the JVM client, every test once per
   transport (WebSocket, SSE) and wire format. See `sync-transport-test`
   for what is about the transports themselves."
  (:require [clojure.test :as t :refer [deftest is testing use-fixtures]]
            [ring.adapter.jetty :as jetty]
            [sg.flybot.lasagna.remote.format :as format]
            [sg.flybot.lasagna.remote.format.cbor :as cbor]
            [sg.flybot.lasagna.remote.sync :as remote-sync :refer
             [close! clients start disconnect! connect reconnect! open?]]
            [sg.flybot.lasagna.remote.sync.sse :as sse]
            [sg.flybot.lasagna.remote.sync.ws :as ws]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.connection :as conn]
            [sg.flybot.lasagna.sync.lww :as lww]
            [sg.flybot.lasagna.sync.server :as server]
            [sg.flybot.lasagna.sync.path :as path]
            [sg.flybot.lasagna.sync.subscription :as subscription]
            [sg.flybot.lasagna.remote.sync.transport :as transport]))

;;=============================================================================
;; Fixture: data, a sync server, Jetty
;;=============================================================================

(def ^:private db (atom nil))
(def ^:private hidden (atom #{}))   ; post ids the member's tree does not show

(defn- posts
  "A lasagna-like collection of the posts in `db`, without :secret when
   `redact?`."
  [redact?]
  (let [shown #(cond-> % redact? (dissoc :secret))]
    (reify
      clojure.lang.ILookup
      (valAt [this q] (.valAt this q nil))
      (valAt [_ q nf] (let [p (get @db (:post/id q))]
                        (if (and p (not (and redact? (@hidden (:post/id p))))) (shown p) nf)))
      clojure.lang.Seqable
      (seq [_] (seq (map shown (remove #(and redact? (@hidden (:post/id %)))
                                       (sort-by :post/id (vals @db)))))))))

(def ^:private handlers
  {'time/instant {:type  java.time.Instant
                  :write str
                  :read  #(java.time.Instant/parse %)}})

(def ^:private epoch (java.time.Instant/ofEpochMilli 0))

(def ^:private layout
  {:collections {[:posts] :post/id}
   :types       {'[:posts ?_ :likes] :counter}})

(def ^:private srv (atom nil))
(def ^:private urls (atom nil))

(def ^:private runs
  "Each test runs once per transport and format: the client offers only
   `:format`; the server has them all."
  [{:transport :ws  :format #(format/transit-json {:handlers handlers})}
   {:transport :ws  :format #(format/edn {:handlers handlers})}
   {:transport :ws  :format #(format/transit-msgpack {:handlers handlers})}
   {:transport :ws  :format #(cbor/cbor {:handlers handlers})}
   {:transport :sse :format #(format/transit-json {:handlers handlers})}
   {:transport :sse :format #(format/edn {:handlers handlers})}])

(def ^:private ^:dynamic *run* nil)

(defn- run-once
  [t]
  (reset! hidden #{})
  (reset! db {1 {:post/id 1 :title "one" :likes 0 :secret "s" :at epoch}
              2 {:post/id 2 :title "two" :likes 0 :secret "s"}})
  (reset! srv (remote-sync/start
                {:registry (sync/registry {:replica (lww/replica (assoc layout
                                                                   :actor
                                                                     "server"))
                                           :source {:posts (posts false)}
                                           :history (sync/memory-history)
                                           :handlers handlers})
                 :handlers handlers
                 ;; a member's tree, whatever the request
                 :data (fn [_request] {:member {:posts (posts true)}})
                 :accept (fn [{:keys [paths before after]} cb]
                           (doseq [[_ q attr :as p] paths
                                   :let [v (path/get-path after p nil)]]
                             (cond
                               ;; the entity was deleted
                               (nil? attr) (swap! db dissoc (:post/id q))
                               ;; a counter: store this change's difference,
                               ;; since other changes may be stored meanwhile
                               (= :likes attr) (swap! db update-in
                                                 [(:post/id q) attr]
                                                 +
                                                 (- v
                                                    (path/get-path before p 0)))
                               :else (swap! db assoc-in [(:post/id q) attr] v)))
                           (cb {:result :ok}))
                 :formats (conj (format/formats {:handlers handlers})
                                (cbor/cbor {:handlers handlers}))}))
  (let [jetty (jetty/run-jetty
                (-> (fn [_] {:status 404})
                    (ws/wrap-sync @srv {:path "/ws"})
                    ;; heartbeats often: a client gone is noticed at once
                    (sse/wrap-sync @srv {:path "/sse" :heartbeat-ms 100}))
                {:port 0 :join? false})
        port (.getPort (.getURI jetty))]
    (reset! urls {:ws (str "ws://localhost:" port "/ws")
                  :sse (str "http://localhost:" port "/sse")})
    (try (t) (finally (.stop jetty)))))

(use-fixtures :each
  (fn [t]
    (doseq [run runs]
      (binding [*run* run]
        (testing (str (name (:transport run)) " " (format/id ((:format run))))
          (run-once t))))))

;;=============================================================================
;; Helpers
;;=============================================================================

(defn- eventually
  "Wait up to 5s for `(f)` to be truthy; returns its last value."
  [f]
  (loop [n 250]
    (let [v (f)]
      (if (or v (zero? n)) v (do (Thread/sleep 20) (recur (dec n)))))))

(defn- call
  "Run an async op and wait for its callback's argument."
  [f & args]
  (let [p (promise)]
    (apply f (concat args [#(deliver p %)]))
    (deref p 5000 ::timeout)))

(defn- transport []
  (let [url (get @urls (:transport *run*))]
    (case (:transport *run*)
      :ws  (ws/transport url)
      :sse (sse/transport url))))

(defn- client [actor opts]
  (let [c (remote-sync/connect (transport)
                               (merge {:replica  (lww/replica (assoc layout :actor actor))
                                       :retry-ms [50 200]
                                       :handlers handlers
                                       :formats  [((:format *run*))]}
                                      opts))]
    (eventually #(remote-sync/open? c))
    c))

(defn- post [seen id]
  (some #(when (= id (:post/id %)) %) (get-in @seen [:result 'all])))

(defn- subscribe! [c seen]
  (call conn/subscribe! c :mine '{:posts ?all} {:mode :replica :scope [:member]}
        #(reset! seen %)))

;;=============================================================================
;; Tests
;;=============================================================================

(deftest replica-over-websocket-test
  (let [seen (atom nil)
        c    (client "c1" {})]
    (reset! seen (subscribe! c seen))
    (testing "the member's replica, without what its tree hides"
      (is (= ["one" "two"] (map :title (get-in @seen [:result 'all]))))
      (is (not-any? :secret (get-in @seen [:result 'all]))))
    (testing "a change reaches storage"
      (is (uuid? (:result (call conn/change! c :mine #(assoc-in % [:posts {:post/id 1} :title] "ONE")))))
      (is (= "ONE" (get-in @db [1 :title]))))
    (testing "a change made outside sync reaches the client"
      (swap! db assoc-in [2 :title] "TWO")
      (server/notify! @srv {:changes [['?_ :posts {:post/id 2}]]})
      (is (= "TWO" (eventually #(#{"TWO"} (:title (post seen 2)))))))
    (remote-sync/close! c)))

(deftest clients-are-separate-test
  (let [s1 (atom nil)
        s2 (atom nil)
        c1 (client "c1" {})
        c2 (client "c2" {})]
    (reset! s1 (subscribe! c1 s1))
    (reset! s2 (subscribe! c2 s2))
    (testing "both use :mine, each gets its own subscription"
      (is (= #{[(remote-sync/client-id c1) :mine]
               [(remote-sync/client-id c2) :mine]}
             (subscription/subscriptions (server/registry @srv)))))
    (testing "concurrent likes from two clients both count"
      ;; sent together, so the server may accept them at the same time
      (let [like (fn [c]
                   (let [p (promise)]
                     (conn/change!
                       c
                       :mine
                       #(update-in % [:posts {:post/id 1} :likes] inc)
                       #(deliver p %))
                     p))
            acks (mapv like [c1 c2])]
        (is (every? #(uuid? (:result (deref % 5000 nil))) acks)))
      (is (= 2 (get-in @db [1 :likes])))
      (is (= 2
             (eventually #(let [a (:likes (post s1 1))
                                b (:likes (post s2 1))]
                            (when (= 2 a b) a))))))
    (remote-sync/close! c1)
    (remote-sync/close! c2)))

(deftest delete-test
  (let [s1 (atom nil) s2 (atom nil)
        c1 (client "c1" {})
        c2 (client "c2" {})]
    (reset! s1 (subscribe! c1 s1))
    (reset! s2 (subscribe! c2 s2))
    (testing "a member deletes a post whose :secret its role hides"
      (is (uuid? (:result (call conn/change! c1 :mine #(update % :posts assoc {:post/id 1} nil)))))
      (is (nil? (get @db 1)) "gone from storage, :secret included"))
    (testing "and it is gone for the other client"
      (is (eventually #(and (nil? (post s2 1)) (some? (post s2 2))))))
    (remote-sync/close! c1)
    (remote-sync/close! c2)))

(deftest reconnect-test
  (let [seen (atom nil)
        c (client "c1" {:retry-ms [300 300]})
        cid (remote-sync/client-id c)]
    (reset! seen (subscribe! c seen))
    (testing "a dropped connection detaches the client's subscriptions"
      (remote-sync/disconnect! @srv cid)
      (is (eventually #(not (remote-sync/open? c))))
      (is (eventually #(get-in (server/registry @srv)
                               [::sync/subs [cid :mine] :detached-at]))))
    (testing "changes while disconnected arrive after reconnecting"
      (swap! db assoc-in [1 :title] "while away")
      (server/notify! @srv {:changes [['?_ :posts {:post/id 1}]]})
      (is (eventually #(remote-sync/open? c)))
      (is (= "while away"
             (eventually #(#{"while away"} (:title (post seen 1))))))
      (is (nil? (get-in (server/registry @srv)
                        [::sync/subs [cid :mine] :detached-at]))))
    (testing "an edit made offline reaches storage after reconnecting"
      (remote-sync/disconnect! @srv cid)
      (is (eventually #(not (remote-sync/open? c))))
      (let [r (promise)]
        (conn/change! c
                      :mine
                      #(assoc-in % [:posts {:post/id 2} :title] "offline")
                      #(deliver r %))
        (is (= "offline" (:title (post seen 2))) "shown at once")
        (is (uuid? (:result (deref r 5000 ::timeout))))
        (is (= "offline" (get-in @db [2 :title])))))
    (remote-sync/close! c)
    (testing "closing for good: subscriptions are detached, then expire"
      (is (eventually #(get-in (server/registry @srv)
                               [::sync/subs [cid :mine] :detached-at])))
      (Thread/sleep 5)
      (server/expire! @srv 1)
      (is (empty? (subscription/subscriptions (server/registry @srv)))))))

(deftest revoke-on-reconnect-test
  (let [seen (atom nil)
        c    (client "c1" {:retry-ms [300 300]})
        cid  (remote-sync/client-id c)]
    (reset! seen (subscribe! c seen))
    (is (some? (post seen 2)))
    (testing "the member loses post 2 while disconnected: resuming drops it"
      (remote-sync/disconnect! @srv cid)
      (is (eventually #(not (remote-sync/open? c))))
      (reset! hidden #{2})
      (is (eventually #(remote-sync/open? c)))
      (is (eventually #(nil? (post seen 2))))
      (is (= [1] (map :post/id (get-in @seen [:result 'all])))))
    (testing "reconnect! does the same for a connected client"
      (reset! hidden #{1 2})
      (remote-sync/reconnect! c)
      (is (eventually #(empty? (get-in @seen [:result 'all])))))
    (remote-sync/close! c)))

(deftest large-messages-test
  ;; Jetty's text message limit is 64 KB by default, left as it is here
  (let [big  (apply str (repeat 50000 "é😀x"))   ; 200k chars, 350 KB of UTF-8
        seen (atom nil)]
    (swap! db assoc-in [1 :title] big)
    (let [c (client "c1" {})]
      (reset! seen (subscribe! c seen))
      (testing "a snapshot larger than a frame arrives whole"
        (is (= big (:title (post seen 1)))))
      (testing "so does a large change from the client"
        (let [bigger (str big big)]
          (is (uuid? (:result (call conn/change! c :mine #(assoc-in % [:posts {:post/id 2} :title] bigger)))))
          (is (= bigger (get-in @db [2 :title])))))
      (remote-sync/close! c))))

(deftest handlers-test
  (let [seen (atom nil)
        c    (client "c1" {})
        later (java.time.Instant/ofEpochSecond 86400)]
    (reset! seen (subscribe! c seen))
    (testing "an Instant arrives as an Instant"
      (is (= epoch (:at (post seen 1)))))
    (testing "and goes back as one"
      (is (uuid? (:result (call conn/change! c :mine #(assoc-in % [:posts {:post/id 1} :at] later)))))
      (is (= later (get-in @db [1 :at]))))
    (testing "a change holding a type with no handler fails at once and is rolled back"
      (let [r (call conn/change! c :mine #(assoc-in % [:posts {:post/id 1} :at] (java.time.Duration/ofSeconds 1)))]
        (is (= :send (-> r :error :type)))
        (is (re-find #"No handler for java.time.Duration" (-> r :error :message)))
        (is (= later (:at (post seen 1))))
        (is (= {} (:pending (conn/view c :mine))))))
    (remote-sync/close! c))
  (testing "a server value with no handler: the subscription gets an error"
    (swap! db assoc-in [2 :took] (java.time.Duration/ofSeconds 1))
    (let [seen (atom nil)
          c    (client "c2" {})
          r    (subscribe! c seen)]
      (is (= :encode (-> r :error :type)))
      (remote-sync/close! c))))

(t/deftest drop-channel!-kept-1
  (t/is
    (= (let [srv (atom nil)
             once (atom false)
             ch (reify
                  transport/Channel
                    (send! [_ _] nil)
                    (close! [_ _] nil)
                    (wire-format [_] (format/edn)))]
         (reset! srv (start {:registry ((requiring-resolve
                                          'sg.flybot.lasagna.sync/registry))
                             :data (fn [_]
                                     (when (compare-and-set! once false true)
                                       (transport/closed! @srv "a" ch))
                                     {:n 1})}))
         (transport/opened! @srv "a" {} ch)
         (transport/received! @srv
                              "a"
                              {:type :subscribe :sub :s :pattern '{:n ?n}})
         (Thread/sleep 5)
         (server/expire! @srv 0)
         {:connected (set (keys (clients @srv)))
          :subscriptions-after-expiry (set (subscription/subscriptions
                                             (server/registry @srv)))})
       {:connected #{} :subscriptions-after-expiry #{}})))

(t/deftest drop-channel!-kept-2
  (t/is
    (= (let [srv (atom nil)
             once (atom false)
             ch (reify
                  transport/Channel
                    (send! [_ _] nil)
                    (close! [_ _] nil)
                    (wire-format [_] (format/edn)))]
         (reset! srv (start {:registry ((requiring-resolve
                                          'sg.flybot.lasagna.sync/registry))
                             :data (fn [_]
                                     (when (compare-and-set! once false true)
                                       (transport/closed! @srv "a" ch))
                                     {:n 1})}))
         (transport/opened! @srv "a" {} ch)
         (transport/received! @srv
                              "a"
                              {:type :subscribe :sub nil :pattern '{:n ?n}})
         (Thread/sleep 5)
         (server/expire! @srv 0)
         {:connected (set (keys (clients @srv)))
          :subscriptions-after-expiry (set (subscription/subscriptions
                                             (server/registry @srv)))})
       {:connected #{} :subscriptions-after-expiry #{}})))

(t/deftest drop-channel!-kept-3
  (t/is
    (= (let [srv (atom nil)
             once (atom false)
             ch (reify
                  transport/Channel
                    (send! [_ _] nil)
                    (close! [this _] (transport/closed! @srv "a" this))
                    (wire-format [_] (format/edn)))]
         (reset! srv (start {:registry ((requiring-resolve
                                          'sg.flybot.lasagna.sync/registry))
                             :data (fn [_]
                                     (when (compare-and-set! once false true)
                                       (disconnect! @srv "a"))
                                     {:n 1})}))
         (transport/opened! @srv "a" {} ch)
         (transport/received! @srv
                              "a"
                              {:type :subscribe :sub :s :pattern '{:n ?n}})
         (Thread/sleep 5)
         (server/expire! @srv 0)
         {:connected (set (keys (clients @srv)))
          :subscriptions-after-expiry (set (subscription/subscriptions
                                             (server/registry @srv)))})
       {:connected #{} :subscriptions-after-expiry #{}})))

(t/deftest linked-connection-kept-1
  (t/is
    (= (let [ifs (into-array
                   Class
                   (distinct (map (fn [v] (:on-interface @(:protocol (meta v))))
                               [#'transport/send! #'transport/close!
                                #'transport/wire-format])))
             ch (java.lang.reflect.Proxy/newProxyInstance
                  (.getClassLoader ^Class (first ifs))
                  ifs
                  (reify
                    java.lang.reflect.InvocationHandler
                      (invoke [_ _ m args]
                        (case (keyword (.getName m))
                          :wire_format (first (format/formats {:handlers nil}))
                          :equals false
                          nil))))
             opens (atom 0)
             t (reify
                 transport/Transport
                   (open! [_ _ _ hs]
                     (swap! opens inc)
                     ((:on-open hs) ch)
                     ((:on-close hs))))
             c (connect t {:retry-ms [20 60000]})]
         (Thread/sleep 2000)
         (close! c)
         {:more-than-15-opens-in-2-seconds? (> @opens 15)})
       {:more-than-15-opens-in-2-seconds? false})))

(t/deftest drop-channel!-kept-4
  (t/is
    (= (let [srv (start {:registry ((requiring-resolve
                                      'sg.flybot.lasagna.sync/registry))
                         :data (constantly {:n 1})})
             chan (fn [sent]
                    (reify
                      transport/Channel
                        (send! [_ m] (swap! sent conj m))
                        (close! [_ _] nil)
                        (wire-format [_] (format/edn))))
             sent (atom [])
             a (chan (atom []))
             b (chan sent)
             sub {:type :subscribe :sub :s :pattern '{:n ?n}}
             again (delay (future (transport/opened! srv "u" {} b)
                                  (transport/received! srv "u" sub)))
             cid (reify
                   Object
                     (hashCode [_] 1)
                     (toString [_] "u")
                     (equals [_ o]
                       (when-not (contains? (clients srv) "u")
                         (deref @again 1000 nil))
                       (= "u" o)))]
         (transport/opened! srv "u" {} a)
         (transport/received! srv "u" sub)
         (transport/closed! srv cid a)
         @@again
         (Thread/sleep 5)
         (server/expire! srv 0)
         {:connected (vec (keys (clients srv)))
          :told (mapv :type @sent)
          :subscriptions (vec (subscription/subscriptions (server/registry
                                                            srv)))})
       {:connected ["u"] :told [:snapshot] :subscriptions [["u" :s]]})))

(t/deftest drop-channel!-kept-5
  (t/is
    (= (let [n (atom 1)
             srv (start {:registry ((requiring-resolve
                                      'sg.flybot.lasagna.sync/registry))
                         :data (fn [_] {:n @n})})
             chan (fn [sent]
                    (reify
                      transport/Channel
                        (send! [_ m] (swap! sent conj m))
                        (close! [_ _] nil)
                        (wire-format [_] (format/edn))))
             sent (atom [])
             first-sent (atom [])
             a (chan first-sent)
             b (chan sent)
             sub {:type :subscribe :sub :s :pattern '{:n ?n}}
             again (delay (future (transport/opened! srv "u" {} b)
                                  (transport/received!
                                    srv
                                    "u"
                                    (assoc sub
                                      :version (:version (first
                                                           @first-sent))))))
             cid (reify
                   Object
                     (hashCode [_] 1)
                     (toString [_] "u")
                     (equals [_ o]
                       (when-not (contains? (clients srv) "u")
                         (deref @again 1000 nil))
                       (= "u" o)))]
         (transport/opened! srv "u" {} a)
         (transport/received! srv "u" sub)
         (transport/closed! srv cid a)
         @@again
         (Thread/sleep 5)
         (server/expire! srv 0)
         (reset! n 2)
         (server/notify! srv)
         {:connected (vec (keys (clients srv)))
          :told (mapv :type @sent)
          :subscriptions (vec (subscription/subscriptions (server/registry
                                                            srv)))})
       {:connected ["u"] :told [:resumed :push] :subscriptions [["u" :s]]})))

(t/deftest drop-channel!-kept-6
  (t/is
    (= (let [srv (start {:registry ((requiring-resolve
                                      'sg.flybot.lasagna.sync/registry))
                         :data (constantly {:n 1})})
             chan (fn [sent]
                    (reify
                      transport/Channel
                        (send! [_ m] (swap! sent conj m))
                        (close! [_ _] nil)
                        (wire-format [_] (format/edn))))
             sent (atom [])
             first-sent (atom [])
             a (chan first-sent)
             b (chan sent)
             sub {:type :subscribe :sub :s :pattern '{:n ?n}}
             again (delay (future (transport/opened! srv "u" {} b)
                                  (transport/received!
                                    srv
                                    "u"
                                    (assoc sub
                                      :version (:version (first
                                                           @first-sent))))))
             cid (reify
                   Object
                     (hashCode [_] 1)
                     (toString [_] "u")
                     (equals [_ o]
                       (when-not (contains? (clients srv) "u")
                         (deref @again 1000 nil))
                       (= "u" o)))]
         (transport/opened! srv "u" {} a)
         (transport/received! srv "u" sub)
         (transport/received! srv "u" (assoc sub :sub :t))
         (transport/closed! srv cid a)
         @@again
         (Thread/sleep 5)
         (server/expire! srv 0)
         {:connected (vec (keys (clients srv)))
          :told (mapv :type @sent)
          :subscriptions (vec (subscription/subscriptions (server/registry
                                                            srv)))})
       {:connected ["u"] :told [:resumed] :subscriptions [["u" :s]]})))

(t/deftest link-uses?-kept-1
  (t/is
    (= (let [calls (atom [])
             stub (reify
                    conn/Connection
                      (restore! [_ cb]
                        (swap! calls conj :restore)
                        (cb {:result :restored}))
                      (resubscribe! [_ _] (swap! calls conj :resubscribe)))
             ch (reify
                  transport/Channel
                    (send! [_ _] (swap! calls conj :send))
                    (close! [_ _] (swap! calls conj :close-channel))
                    (wire-format [_] (format/transit-json)))
             t (reify
                 transport/Transport
                   (open! [_ _ _ {:keys [on-open]}] (on-open ch)))]
         (with-redefs [conn/connect (fn [_] stub)]
           (connect t
                    {:client-id "c"
                     :store :a-store
                     :on-restore (fn [_] (swap! calls conj :on-restore))
                     :on-status (fn [s] (swap! calls conj [:on-status s]))}))
         @calls)
       [:restore :on-restore :resubscribe [:on-status :open]])))

(t/deftest link-uses?-kept-2
  (t/is
    (= (let [rep (fn [a]
                   ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                     {:actor a
                      :collections {[:posts] :post/id}
                      :types {'[:posts ?_ :likes] :counter
                              '[:posts ?_ :tags] :set}}))
             tree {:posts [{:post/id 1 :title :old}]}
             s (start {:registry
                         ((requiring-resolve 'sg.flybot.lasagna.sync/registry)
                           {:replica (rep "server") :source (fn [] tree)})
                       :data (fn [_] tree)
                       :accept (fn [_ cb] (cb {:result :ok}))})
             c (atom nil)
             out (atom {})
             go (atom nil)
             t (reify
                 transport/Transport
                   (open! [_ cid _ {:keys [on-open on-message on-close]}]
                     (reset! go
                       (fn []
                         (let [f (format/transit-json)
                               closed (atom false)
                               up (promise)
                               end (fn []
                                     (when (compare-and-set! closed false true)
                                       (transport/closed! s cid @up)
                                       (on-close)))
                               ch (fn [to]
                                    (reify
                                      transport/Channel
                                        (send! [_ m]
                                          (let [x (format/encode f m)]
                                            (when-not @closed
                                              (to (format/decode f x)))))
                                        (close! [_ _] (end))
                                        (wire-format [_] f)))]
                           (deliver up (ch on-message))
                           (transport/opened! s cid {} @up)
                           (on-open (ch (fn [m]
                                          (transport/received! s cid m)))))))))
             on (fn [st]
                  (when (= :open st)
                    (conn/change!
                      @c
                      :s
                      (fn [d] (assoc-in d [:posts {:post/id 1} :title] :new))
                      (fn [r]
                        (swap! out assoc
                          :change
                          (if-let [e (:error r)]
                            {:refused (:type e)}
                            :accepted))))))]
         (reset! c (connect t
                            {:client-id "c"
                             :replica (rep "c")
                             :retry-ms [20 20]
                             :on-status on}))
         (conn/subscribe! @c
                          :s
                          '{:posts ?all}
                          {:mode :replica}
                          (fn [_])
                          (fn [_]))
         (@go)
         (let [r @out]
           (close! @c)
           r))
       {:change :accepted})))

(t/deftest link-uses?-kept-3
  (t/is
    (= (let [rep (fn [a]
                   ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                     {:actor a
                      :collections {[:posts] :post/id}
                      :types {'[:posts ?_ :likes] :counter
                              '[:posts ?_ :tags] :set}}))
             tree {:posts [{:post/id 1 :title :old}]}
             serve (fn []
                     (start {:registry ((requiring-resolve
                                          'sg.flybot.lasagna.sync/registry)
                                         {:replica (rep "server")
                                          :source (fn [] tree)})
                             :data (fn [_] tree)
                             :accept (fn [_ cb] (cb {:result :ok}))}))
             srv (atom (serve))
             c (atom nil)
             log (atom [])
             q (java.util.concurrent.LinkedBlockingQueue.)
             t (reify
                 transport/Transport
                   (open! [_ cid _ {:keys [on-open on-message on-close]}]
                     (let [s @srv
                           f (format/transit-json)
                           closed (atom false)
                           up (promise)
                           end (fn []
                                 (when (compare-and-set! closed false true)
                                   (transport/closed! s cid @up)
                                   (on-close)))
                           ch (fn [who to]
                                (reify
                                  transport/Channel
                                    (send! [_ m]
                                      (let [x (format/encode f m)]
                                        (when-not @closed
                                          (swap! log conj
                                            [who (:type m) (:sub m)])
                                          (to (format/decode f x)))))
                                    (close! [_ _] (end))
                                    (wire-format [_] f)))]
                       (deliver up (ch :to-client on-message))
                       (transport/opened! s cid {} @up)
                       (on-open (ch :to-server
                                    (fn [m] (transport/received! s cid m))))
                       (.put q :opened))))
             on (fn [st]
                  (when (= :open st)
                    (conn/subscribe! @c
                                     :t
                                     '{:posts ?all}
                                     {:mode :replica}
                                     (fn [_])
                                     (fn [_]))))]
         (reset! c (connect t
                            {:client-id "c"
                             :replica (rep "c")
                             :retry-ms [20 20]
                             :on-status (fn [st] (when @c (on st)))}))
         (.poll q)
         (conn/subscribe! @c
                          :s
                          '{:posts ?all}
                          {:mode :replica}
                          (fn [_])
                          (fn [_]))
         (reset! log [])
         (reconnect! @c)
         (.poll q 3000 java.util.concurrent.TimeUnit/MILLISECONDS)
         (let [r @log]
           (close! @c)
           r))
       [[:to-server :subscribe :s] [:to-client :resumed :s]
        [:to-server :subscribe :t] [:to-client :snapshot :t]])))

(t/deftest linked-connection-kept-2
  (t/is
    (= (let [log (atom [])
             tries (atom [])
             note (fn [x] (swap! log conj x) nil)
             t (reify
                 transport/Transport
                   (open! [_ _ _ cbs]
                     (let [up (atom true)
                           ch (reify
                                transport/Channel
                                  (send! [_ m] (note :sent))
                                  (close! [_ _]
                                    (when (compare-and-set! up true false)
                                      (note :closed)
                                      ((:on-close cbs))))
                                  (wire-format [_] (format/edn)))]
                       (swap! tries conj
                         {:open (fn [] (note :opened) ((:on-open cbs) ch))})
                       nil)))
             c (connect t
                        {:retry-ms [5000 5000]
                         :on-status (fn [st]
                                      (when (= :open st) (note :told-open)))})]
         (reconnect! c)
         ((:open (first @tries)))
         (let [r {:log @log :open? (open? c)}]
           (close! c)
           r))
       {:log [:opened :closed] :open? false})))

(t/deftest linked-connection-kept-3
  (t/is
    (= (let [session (atom :a)
             log (atom [])
             tries (atom [])
             note (fn [& xs] (swap! log conj (vec xs)) nil)
             n (fn [x] (count (filter #(= x %) @log)))
             t (reify
                 transport/Transport
                   (open! [_ _ _ cbs]
                     (let [s @session
                           up (atom true)
                           ch (reify
                                transport/Channel
                                  (send! [_ m] (note :sent s (:type m)))
                                  (close! [_ _]
                                    (when (compare-and-set! up true false)
                                      (note :closed s)
                                      ((:on-close cbs))))
                                  (wire-format [_] (format/edn)))]
                       (note :asked s)
                       (swap! tries conj
                         {:s s
                          :open (fn [] (note :opened s) ((:on-open cbs) ch))})
                       nil)))
             c (connect t {:retry-ms [20 20]})
             open-of (fn [s]
                       (when-let [a (first (filter #(= s (:s %)) @tries))]
                         ((:open a))))]
         (reset! session :b)
         (reconnect! c)
         (open-of :a)
         (Thread/sleep 300)
         (reset! session :c)
         (reconnect! c)
         (open-of :b)
         (Thread/sleep 300)
         (open-of :c)
         (let [r {:open? (open? c)
                  :a-closed (n [:closed :a])
                  :b-closed (n [:closed :b])
                  :c-opened (n [:opened :c])
                  :c-closed (n [:closed :c])}]
           (close! c)
           r))
       {:open? true :a-closed 1 :b-closed 1 :c-opened 1 :c-closed 0})))

(t/deftest linked-connection-kept-4
  (t/is
    (= (let [session (atom :a)
             log (atom [])
             tries (atom [])
             note (fn [& xs] (swap! log conj (vec xs)) nil)
             n (fn [x] (count (filter #(= x %) @log)))
             t (reify
                 transport/Transport
                   (open! [_ _ _ cbs]
                     (let [s @session
                           up (atom true)
                           ch (reify
                                transport/Channel
                                  (send! [_ m] (note :sent s (:type m)))
                                  (close! [_ _]
                                    (when (compare-and-set! up true false)
                                      (note :closed s)
                                      ((:on-close cbs))))
                                  (wire-format [_] (format/edn)))]
                       (note :asked s)
                       (swap! tries conj
                         {:s s
                          :open (fn [] (note :opened s) ((:on-open cbs) ch))})
                       nil)))
             c (connect t {:retry-ms [20 20]})
             open-of (fn [s]
                       (when-let [a (first (filter #(= s (:s %)) @tries))]
                         ((:open a))))]
         (open-of :a)
         (reset! session :b)
         (reconnect! c)
         (Thread/sleep 300)
         (reset! session :c)
         (reconnect! c)
         (open-of :b)
         (Thread/sleep 300)
         (open-of :c)
         (let [r {:open? (open? c)
                  :a-closed (n [:closed :a])
                  :b-closed (n [:closed :b])
                  :c-opened (n [:opened :c])
                  :c-closed (n [:closed :c])}]
           (close! c)
           r))
       {:open? true :a-closed 1 :b-closed 1 :c-opened 1 :c-closed 0})))

(t/deftest Clients-kept-1
  (t/is
    (= (let [fmt (format/edn)
             registry (requiring-resolve 'sg.flybot.lasagna.sync/registry)
             replica (requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
             coll {[:posts] :post/id}
             tree {:posts [{:post/id 1 :title "a"}]}
             got (atom [])
             answers (atom [])
             srv (start {:registry (registry {:replica (replica {:actor "server"
                                                                 :collections
                                                                   coll})
                                              :source tree})
                         :data (constantly {:m tree})
                         :on-error (fn [_ _])
                         :accept (fn [_ cb]
                                   (cb {:error {:type :db
                                                :cause (ex-info "boom" {})}})
                                   (throw (ex-info "after" {})))})
             t (reify
                 transport/Transport
                   (open! [_ cid _ {:keys [on-open on-message on-close]}]
                     (let [up? (atom true)
                           sch (promise)
                           end (fn []
                                 (when (compare-and-set! up? true false)
                                   (transport/closed! srv cid @sch)
                                   (on-close)))
                           ch (fn [f]
                                (reify
                                  transport/Channel
                                    (send! [_ m]
                                      (let [s (format/encode fmt m)]
                                        (when @up? (f (format/decode fmt s)))))
                                    (close! [_ _] (end))
                                    (wire-format [_] fmt)))]
                       (deliver sch
                                (ch (fn [m] (swap! got conj m) (on-message m))))
                       (transport/opened! srv cid {} @sch)
                       (on-open (ch (fn [m]
                                      (transport/received! srv cid m)))))))
             c (connect t {:replica (replica {:actor "me" :collections coll})})]
         (conn/subscribe! c
                          :mine
                          '{:posts ?all}
                          {:mode :replica :scope [:m]}
                          (fn [_])
                          (fn [_]))
         (reset! got [])
         (conn/change! c
                       :mine
                       #(assoc-in % [:posts {:post/id 1} :title] "b")
                       #(swap! answers conj (get-in % [:error :type])))
         (let [r {:answers @answers
                  :pending (count (:pending (conn/view c :mine)))
                  :received (mapv (fn [m] [(:type m) (get-in m [:error :type])
                                           (contains? m :change-id)])
                              @got)}]
           (close! c)
           r))
       {:answers [:encode] :pending 0 :received [[:reject :encode true]]})))

(t/deftest Clients-kept-2
  (t/is
    (= (let [fmt (format/edn)
             registry (requiring-resolve 'sg.flybot.lasagna.sync/registry)
             replica (requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
             coll {[:posts] :post/id}
             tree {:posts [{:post/id 1 :title "a"}]}
             held (atom [])
             answers (atom {})
             srv (start {:registry (registry {:replica (replica {:actor "server"
                                                                 :collections
                                                                   coll})
                                              :source tree})
                         :data (constantly {:m tree})
                         :on-error (fn [_ _])
                         :accept (fn [_ cb] (swap! held conj cb))})
             t (reify
                 transport/Transport
                   (open! [_ cid _ {:keys [on-open on-message on-close]}]
                     (let [up? (atom true)
                           sch (promise)
                           end (fn []
                                 (when (compare-and-set! up? true false)
                                   (transport/closed! srv cid @sch)
                                   (on-close)))
                           ch (fn [f]
                                (reify
                                  transport/Channel
                                    (send! [_ m]
                                      (let [s (format/encode fmt m)]
                                        (when @up? (f (format/decode fmt s)))))
                                    (close! [_ _] (end))
                                    (wire-format [_] fmt)))]
                       (deliver sch (ch on-message))
                       (transport/opened! srv cid {} @sch)
                       (on-open (ch (fn [m]
                                      (transport/received! srv cid m)))))))
             c (connect t {:replica (replica {:actor "me" :collections coll})})]
         (conn/subscribe! c
                          :mine
                          '{:posts ?all}
                          {:mode :replica :scope [:m]}
                          (fn [_])
                          (fn [_]))
         (let [before (conn/data c :mine)]
           (conn/change! c
                         :mine
                         #(assoc-in % [:posts {:post/id 1} :title] "b")
                         #(swap! answers assoc :first %))
           (conn/change! c
                         :mine
                         #(assoc-in % [:posts {:post/id 1} :title] "c")
                         #(swap! answers assoc :second %))
           (loop [n 0]
             (when-let [cb (and (< n 10) (peek @held))]
               (swap! held pop)
               (cb {:error {:type :db :cause (ex-info "boom" {})}})
               (recur (inc n))))
           (let [r {:answers (update-vals @answers #(get-in % [:error :type]))
                    :pending (count (:pending (conn/view c :mine)))
                    :rolled-back? (= before (conn/data c :mine))}]
             (close! c)
             r)))
       {:answers {:first :encode :second :encode}
        :pending 0
        :rolled-back? true})))

(t/deftest Clients-kept-3
  (t/is
    (= (let [v (let [fmt (format/edn)
                     registry (requiring-resolve
                                'sg.flybot.lasagna.sync/registry)
                     replica (requiring-resolve
                               'sg.flybot.lasagna.sync.lww/replica)
                     coll {[:posts] :post/id}
                     tree {:posts [{:post/id 1 :title "a"}]}
                     sent (atom [])
                     answer (atom :none)
                     opens (atom 0)
                     again (promise)
                     srv (start
                           {:registry (registry {:replica (replica
                                                            {:actor "server"
                                                             :collections coll})
                                                 :source tree})
                            :data (constantly {:m tree})
                            :on-error (fn [_ _])
                            :accept (fn [_ cb]
                                      (cb {:error {:type :db
                                                   :message "failed"
                                                   :cause (ex-info "boom"
                                                                   {})}}))})
                     t (reify
                         transport/Transport
                           (open! [_ cid _
                                   {:keys [on-open on-message on-close]}]
                             (let [up? (atom true)
                                   sch (promise)
                                   end (fn []
                                         (when (compare-and-set! up? true false)
                                           (transport/closed! srv cid @sch)
                                           (on-close)))
                                   ch (fn [f]
                                        (reify
                                          transport/Channel
                                            (send! [_ m]
                                              (let [s (format/encode fmt m)]
                                                (when @up?
                                                  (f (format/decode fmt s)))))
                                            (close! [_ _] (end))
                                            (wire-format [_] fmt)))]
                               (deliver sch (ch on-message))
                               (transport/opened! srv cid {} @sch)
                               (on-open
                                 (ch (fn [m]
                                       (swap! sent conj (:type m))
                                       (transport/received! srv cid m)))))))
                     c (connect
                         t
                         {:replica (replica {:actor "me" :collections coll})
                          :retry-ms [10 10]
                          :on-status (fn [s]
                                       (when (and (= :open s)
                                                  (= 2 (swap! opens inc)))
                                         (deliver again true)))})]
                 (conn/subscribe! c
                                  :mine
                                  '{:posts ?all}
                                  {:mode :replica :scope [:m]}
                                  (fn [_])
                                  (fn [_]))
                 (conn/change! c
                               :mine
                               #(assoc-in % [:posts {:post/id 1} :title] "b")
                               #(reset! answer %))
                 (reconnect! c)
                 (let [back (deref again 5000 false)
                       r {:reconnected back
                          :times-change-was-sent (count (filter #{:change}
                                                          @sent))
                          :callback-answer @answer
                          :pending-changes (count (:pending
                                                    (conn/view c :mine)))}]
                   (close! c)
                   r))]
         (boolean (and ((fn [v]
                          (and (true? (:reconnected v))
                               (= 1 (:times-change-was-sent v))
                               (= :encode
                                  (get-in v [:callback-answer :error :type]))
                               (= 0 (:pending-changes v))))
                         v))))
       true)))

(t/deftest Clients-kept-4
  (t/is
    (= (let [told (atom [])
             srv (start {:registry ((requiring-resolve
                                      'sg.flybot.lasagna.sync/registry))
                         :on-error (fn [e _]
                                     (swap! told conj (.getName (class e))))
                         :data (fn [_] {:n 1})})]
         (transport/opened! srv
                            :a
                            {:who :a}
                            (reify
                              transport/Channel
                                (send! [_ _] (throw (StackOverflowError.)))
                                (close! [_ _] nil)
                                (wire-format [_] (format/edn))))
         {:received (try (transport/received! srv :a nil)
                         (catch Throwable e [:threw (.getName (class e))]))
          :told @told})
       {:received true :told ["java.lang.StackOverflowError"]})))

(t/deftest Clients-kept-5
  (t/is
    (= (let [sent (atom [])
             srv (start {:registry ((requiring-resolve
                                      'sg.flybot.lasagna.sync/registry))
                         :data (fn [_] (throw (AssertionError. "no user")))})]
         (transport/opened! srv
                            :a
                            {}
                            (reify
                              transport/Channel
                                (send! [_ m] (swap! sent conj m))
                                (close! [_ _] nil)
                                (wire-format [_] (format/edn))))
         (let [r (try (transport/received!
                        srv
                        :a
                        {:type :subscribe :sub :x :pattern '{:n ?n}})
                      (catch Throwable e [:threw (.getName (class e))]))]
           {:received r
            :sent (mapv (fn [m] [(:type m) (:type (:error m))]) @sent)}))
       {:received true :sent [[:error :unavailable]]})))

(t/deftest Clients-kept-6
  (t/is
    (= (let [sent (atom [])
             srv (start {:registry ((requiring-resolve
                                      'sg.flybot.lasagna.sync/registry))
                         :on-error (fn [_ _]
                                     (throw (AssertionError. "log failed")))
                         :data (fn [_] (throw (StackOverflowError.)))})]
         (transport/opened! srv
                            :a
                            {}
                            (reify
                              transport/Channel
                                (send! [_ m] (swap! sent conj m))
                                (close! [_ _] nil)
                                (wire-format [_] (format/edn))))
         (let [r (try (transport/received!
                        srv
                        :a
                        {:type :subscribe :sub :x :pattern '{:n ?n}})
                      (catch Throwable e [:threw (.getName (class e))]))]
           {:received r
            :sent (mapv (fn [m] [(:type m) (:type (:error m))]) @sent)}))
       {:received true :sent [[:error :unavailable]]})))

(t/deftest connect-kept-1
  (t/is (= (let [sent (atom [])
                 hs (atom nil)
                 c (connect (reify
                              transport/Transport
                                (open! [_ _ _ h] (reset! hs h) nil))
                            {:retry-ms [3600000 3600000] :client-id "c"})]
             (conn/subscribe! c :big '{:n ?n} (fn [_]) (fn [_]))
             (conn/unsubscribe! c :big (fn [_]))
             ((:on-open @hs)
               (reify
                 transport/Channel
                   (send! [_ m] (swap! sent conj [(:type m) (:sub m)]) nil)
                   (close! [_ _] nil)
                   (wire-format [_] (format/edn))))
             @sent)
           [[:unsubscribe :big]])))

(t/deftest connect-kept-2
  (t/is
    (= (let [sent (atom [])
             hs (atom nil)
             open
               (fn []
                 ((:on-open @hs)
                   (reify
                     transport/Channel
                       (send! [_ m] (swap! sent conj [(:type m) (:sub m)]) nil)
                       (close! [_ _] nil)
                       (wire-format [_] (format/edn)))))
             c (connect (reify
                          transport/Transport
                            (open! [_ _ _ h] (reset! hs h) (open)))
                        {:retry-ms [3600000 3600000] :client-id "c"})
             sub (fn [id] (conn/subscribe! c id '{:n ?n} (fn [_]) (fn [_])))
             unsub (fn [id] (conn/unsubscribe! c id (fn [_])))
             down (fn [] ((:on-close @hs)))
             up (fn [] (reset! sent []) (open) @sent)]
         (sub :big)
         (down)
         (unsub :big)
         (unsub :big)
         (up))
       [[:unsubscribe :big]])))

(t/deftest connect-kept-3
  (t/is
    (= (let [sent (atom [])
             hs (atom nil)
             open
               (fn []
                 ((:on-open @hs)
                   (reify
                     transport/Channel
                       (send! [_ m] (swap! sent conj [(:type m) (:sub m)]) nil)
                       (close! [_ _] nil)
                       (wire-format [_] (format/edn)))))
             c (connect (reify
                          transport/Transport
                            (open! [_ _ _ h] (reset! hs h) (open)))
                        {:retry-ms [3600000 3600000] :client-id "c"})
             sub (fn [id] (conn/subscribe! c id '{:n ?n} (fn [_]) (fn [_])))
             unsub (fn [id] (conn/unsubscribe! c id (fn [_])))
             down (fn [] ((:on-close @hs)))
             up (fn [] (reset! sent []) (open) @sent)]
         (sub :big)
         (down)
         (unsub :big)
         (down)
         (down)
         (up))
       [[:unsubscribe :big]])))

(t/deftest open-link!-kept-1
  (t/is (= (let [opens (atom [])
                 c (connect (reify
                              transport/Transport
                                (open! [_ _ _ cbs] (swap! opens conj cbs)))
                            {:retry-ms [200 200]})]
             ((:on-close (first @opens)))
             (close! c)
             (let [n (count @opens)]
               (Thread/sleep 700)
               {:attempts-when-closed n :attempts-later (count @opens)}))
           {:attempts-when-closed 1 :attempts-later 1})))

(t/deftest open-link!-kept-2
  (t/is (= (let [opens (atom [])
                 c (connect (reify
                              transport/Transport
                                (open! [_ _ _ cbs] (swap! opens conj cbs)))
                            {:retry-ms [200 200]})]
             ((:on-close (first @opens)))
             (close! c)
             (reconnect! c)
             (let [n (count @opens)]
               (Thread/sleep 700)
               {:attempts-when-closed n :attempts-later (count @opens)}))
           {:attempts-when-closed 1 :attempts-later 1})))

(t/deftest open-link!-kept-3
  (t/is (= (let [opens (atom [])
                 c (connect (reify
                              transport/Transport
                                (open! [_ _ _ cbs] (swap! opens conj cbs)))
                            {:retry-ms [200 200]})]
             ((:on-close (first @opens)))
             (reconnect! c)
             (close! c)
             (close! c)
             (let [n (count @opens)]
               (Thread/sleep 700)
               {:attempts-when-closed n :attempts-later (count @opens)}))
           {:attempts-when-closed 1 :attempts-later 1})))
