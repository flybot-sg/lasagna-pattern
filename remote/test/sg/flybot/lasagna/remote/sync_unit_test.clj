(ns sg.flybot.lasagna.remote.sync-unit-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.remote.format :as format]
            [sg.flybot.lasagna.remote.sync :as sync-own :refer
             [clients close! connect default-client-id disconnect! open? resync!
              start]]
            [sg.flybot.lasagna.remote.sync.transport :as transport]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.connection :as conn]
            [sg.flybot.lasagna.sync.server :as server]
            [sg.flybot.lasagna.sync.subscription :as subscription]
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(defrecord FakeChannel [sent]
  transport/Channel
    (send! [_ msg] (swap! sent conj msg))
    (close! [_ _] (reset! sent ::sync-own/closed))
    (wire-format [_] (format/edn)))

(defrecord R [a])

(deftest Clients-test
  ;; client ids
  (is (= "abc" (default-client-id {:query-string "client=abc"})))
  (is (= "s1/abc"
         (default-client-id {:query-string "client=abc" :session/key "s1"})))
  (is (nil? (default-client-id {:query-string "other=1"})))
  (is (nil? (default-client-id {})))
  ;; a server with fake channels, as a transport would report them
  (let [channel (fn channel [] (->FakeChannel (atom [])))
        db (atom {:n 1})
        srv (start {:registry (sync/registry)
                    :data (fn [req] {:n (:n @db) :who (:who req)})})]
    (is (= [:transit-json :edn :transit-msgpack]
           (map format/id (transport/formats srv))))
    (let [say (fn say [cid msg] (transport/received! srv cid msg))
          ;; two clients use the same subscription id, each with its own data
          a (channel)
          b (channel)]
      (transport/opened! srv "a" {:who "a"} a)
      (transport/opened! srv "b" {:who "b"} b)
      (say "a" {:type :subscribe :sub :mine :pattern '{:who ?w}})
      (say "b" {:type :subscribe :sub :mine :pattern '{:who ?w}})
      (is (= '[{w "a"}] (map :result @(:sent a))))
      (is (= '[{w "b"}] (map :result @(:sent b))))
      (is (= #{["a" :mine] ["b" :mine]}
             (subscription/subscriptions (server/registry srv))))
      (is (= {"a" {:who "a"} "b" {:who "b"}} (clients srv)))
      ;; pushes reach the right channel, with the client's own id
      (say "a" {:type :subscribe :sub :n :pattern '{:n ?n}})
      (swap! db update :n inc)
      (server/notify! srv)
      (is (= [[:snapshot :mine] [:snapshot :n] [:push :n]]
             (map (juxt :type :sub) @(:sent a))))
      ;; a message that is not one gets an error, nothing else happens
      (is (true? (transport/received! srv "b" ::transport/unreadable)))
      (is (= :bad-message
             (-> @(:sent b)
                 peek
                 :error
                 :type)))
      (transport/received! srv "b" {:no-type 1})
      (is (= :bad-message
             (-> @(:sent b)
                 peek
                 :error
                 :type)))
      ;; and a message from a client that is not connected is dropped
      (is (false? (say "nobody" {:type :subscribe :sub :x :pattern '{:n ?n}})))
      (is (false? (contains? (subscription/subscriptions (server/registry srv))
                             ["nobody" :x])))
      ;; the same client on a new channel replaces the old one
      (let [a2 (channel)]
        (transport/opened! srv "a" {:who "a"} a2)
        (is (= ::sync-own/closed @(:sent a)))
        ;; the old channel closing then does not detach the new one's subscriptions
        (transport/closed! srv "a" a)
        (is (nil? (get-in (server/registry srv)
                          [::sync/subs ["a" :mine] :detached-at])))
        ;; the current channel closing detaches them, so the client can resume
        (transport/closed! srv "b" b)
        (is (true? (number? (get-in (server/registry srv)
                                    [::sync/subs ["b" :mine] :detached-at]))))
        (is (= ["a"] (keys (clients srv))))
        ;; resync! by client
        (reset! (:sent a2) [])
        (resync! srv (fn [cid _] (= "a" cid)))
        (is (like? (fn [ms] (= #{[:snapshot :mine] [:snapshot :n]} (set ms)))
                   (map (juxt :type :sub) @(:sent a2))))
        ;; disconnect! closes the client's channel
        (disconnect! srv "a")
        (is (= ::sync-own/closed @(:sent a2)))
        ;; a tree that fails to build: reported, and unavailable to the client,
        ;; never an empty tree
        (let [errors (atom [])
              flaky (start {:registry (sync/registry)
                            :data (fn [req]
                                    (throw (ex-info "db down"
                                                    {:who (:who req)})))
                            :on-error (fn [e req]
                                        (swap! errors conj
                                          [(ex-message e) (:who req)]))})
              f (channel)]
          (transport/opened! flaky "f" {:who "f"} f)
          (transport/received!
            flaky
            "f"
            {:type :subscribe :sub :mine :pattern '{:who ?w}})
          (is (= :unavailable
                 (-> @(:sent f)
                     peek
                     :error
                     :type)))
          (is (= [["db down" "f"]] @errors))
          ;; a message that cannot be encoded: the server gets the exception, and the
          ;; client an error that does not say what it was
          (is
            (=
              [[[{:type :error
                  :sub :mine
                  :error {:type :encode :message "Internal server error"}}]
                "remote.sync: a message cannot be encoded, give :on-error to log it - no handler\n"
                ["db down" "f"]]
               [[{:type :error
                  :sub :mine
                  :error {:type :encode :message "Internal server error"}}] ""
                ["no handler" "f"]]]
              (for [hook [nil
                          (fn [e req]
                            (swap! errors conj [(ex-message e) (:who req)]))]
                    :let [sent (atom [])
                          out (java.io.StringWriter.)
                          srv (start {:registry (sync/registry)
                                      :data (constantly {:n 1})
                                      :on-error hook})]]
                (binding [*err* out]
                  (transport/opened! srv
                                     "f"
                                     {:who "f"}
                                     (reify
                                       transport/Channel
                                         (send! [_ msg]
                                           (if (:result msg)
                                             (throw (ex-info "no handler" {}))
                                             (swap! sent conj msg)))
                                         (close! [_ _])
                                         (wire-format [_] (format/edn))))
                  (transport/received!
                    srv
                    "f"
                    {:type :subscribe :sub :mine :pattern '{:n ?n}})
                  [@sent (str out) (peek @errors)]))))
          ;; :formats must have one
          (is (like? #:error{:message #"at least one format"}
                     (thrown (fn []
                               (start {:registry (sync/registry)
                                       :data (constantly {})
                                       :formats []})))))
          (is
            (= {:reported ["constraint"]}
               (let [rep (fn [a]
                           ((requiring-resolve
                              'sg.flybot.lasagna.sync.lww/replica)
                             {:actor a :collections {[:posts] :post/id}}))
                     db (atom [{:post/id 1 :title :a}])
                     q (atom [])
                     cbs (atom nil)
                     errors (atom [])
                     srv (start {:registry (sync/registry
                                             {:replica (rep "server")
                                              :source (fn [] {:posts @db})})
                                 :data (fn [_] {:posts @db})
                                 :on-error (fn [e _]
                                             (swap! errors conj (ex-message e)))
                                 :accept (fn [_ _]
                                           (throw (ex-info "constraint" {})))})
                     drain (fn []
                             (while (seq @q)
                               (let [f (first @q)]
                                 (swap! q subvec 1)
                                 (f))))
                     c (connect (reify
                                  transport/Transport
                                    (open! [_ _ _ m] (reset! cbs m)))
                                {:replica (rep "c") :client-id "c"})]
                 (transport/opened! srv
                                    "c"
                                    {}
                                    (reify
                                      transport/Channel
                                        (send! [_ m]
                                          (swap! q conj
                                            (fn [] ((:on-message @cbs) m))))
                                        (close! [_ _])
                                        (wire-format [_] (format/edn))))
                 ((:on-open @cbs)
                   (reify
                     transport/Channel
                       (send! [_ m]
                         (swap! q conj
                           (fn []
                             (try (transport/received! srv "c" m)
                                  (catch Throwable _ nil)))))
                       (close! [_ _])
                       (wire-format [_] (format/edn))))
                 (drain)
                 (conn/subscribe! c
                                  :s
                                  '{:posts ?all}
                                  {:mode :replica}
                                  (fn [_])
                                  (fn [_]))
                 (drain)
                 (conn/change! c
                               :s
                               (fn [t]
                                 (assoc-in t [:posts {:post/id 1} :title] :x))
                               (fn [_]))
                 (drain)
                 {:reported (vec (distinct @errors))})))
          (is
            (= {:accept-asked-3-times-or-more false
                :client-was-answered true
                :server-has [:a]}
               (let [rep (fn [a]
                           ((requiring-resolve
                              'sg.flybot.lasagna.sync.lww/replica)
                             {:actor a :collections {[:posts] :post/id}}))
                     wait (fn [f]
                            (loop [n 250]
                              (or (f)
                                  (when (pos? n)
                                    (Thread/sleep 20)
                                    (recur (dec n))))))
                     db (atom [{:post/id 1 :title :a}])
                     tried (atom 0)
                     answers (atom [])
                     subscribed (promise)
                     srv (start {:registry (sync/registry
                                             {:replica (rep "server")
                                              :source (fn [] {:posts @db})})
                                 :data (fn [_] {:posts @db})
                                 :accept (fn [_ _]
                                           (swap! tried inc)
                                           (throw (ex-info "constraint" {})))})
                     j ((requiring-resolve 'ring.adapter.jetty/run-jetty)
                         ((requiring-resolve
                            'sg.flybot.lasagna.remote.sync.sse/wrap-sync)
                           (fn [_] {:status 404})
                           srv
                           {:heartbeat-ms 100})
                         {:port 0 :join? false})
                     c (connect ((requiring-resolve
                                   'sg.flybot.lasagna.remote.sync.sse/transport)
                                  (str "http://localhost:"
                                       (.getPort (.getURI j))
                                       "/sync"))
                                {:replica (rep "c") :retry-ms [20 100]})]
                 (try (wait (fn [] (open? c)))
                      (conn/subscribe! c
                                       :s
                                       '{:posts ?all}
                                       {:mode :replica}
                                       (fn [_])
                                       (fn [r] (deliver subscribed r)))
                      (deref subscribed 5000 nil)
                      (conn/change!
                        c
                        :s
                        (fn [t] (assoc-in t [:posts {:post/id 1} :title] :x))
                        (fn [r] (swap! answers conj r)))
                      (wait (fn [] (or (seq @answers) (>= @tried 3))))
                      {:accept-asked-3-times-or-more (>= @tried 3)
                       :client-was-answered (boolean (seq @answers))
                       :server-has (mapv :title @db)}
                      (finally (close! c) (.stop j))))))
          (is
            (= {:thrown [] :sent-to-client [:snapshot :reject] :answers [true]}
               (let [rep (fn [a]
                           ((requiring-resolve
                              'sg.flybot.lasagna.sync.lww/replica)
                             {:actor a :collections {[:posts] :post/id}}))
                     db (atom [{:post/id 1 :title :a}])
                     q (atom [])
                     cbs (atom nil)
                     got (atom [])
                     thrown (atom [])
                     answers (atom [])
                     srv (start {:registry (sync/registry
                                             {:replica (rep "server")
                                              :source (fn [] {:posts @db})})
                                 :data (fn [_] {:posts @db})
                                 :on-error (fn [e _]
                                             (assert (instance? Exception e))
                                             nil)
                                 :accept (fn [_ _]
                                           (throw (AssertionError.
                                                    "assertion failed")))})
                     drain (fn []
                             (while (seq @q)
                               (let [f (first @q)]
                                 (swap! q subvec 1)
                                 (f))))
                     c (connect (reify
                                  transport/Transport
                                    (open! [_ _ _ m] (reset! cbs m)))
                                {:replica (rep "c") :client-id "c"})]
                 (transport/opened! srv
                                    "c"
                                    {}
                                    (reify
                                      transport/Channel
                                        (send! [_ m]
                                          (swap! got conj (:type m))
                                          (swap! q conj
                                            (fn [] ((:on-message @cbs) m))))
                                        (close! [_ _])
                                        (wire-format [_] (format/edn))))
                 ((:on-open @cbs)
                   (reify
                     transport/Channel
                       (send! [_ m]
                         (swap! q conj
                           (fn []
                             (try (transport/received! srv "c" m)
                                  (catch Throwable e
                                    (swap! thrown conj :thrown))))))
                       (close! [_ _])
                       (wire-format [_] (format/edn))))
                 (drain)
                 (conn/subscribe! c
                                  :s
                                  '{:posts ?all}
                                  {:mode :replica}
                                  (fn [_])
                                  (fn [_]))
                 (drain)
                 (conn/change! c
                               :s
                               (fn [t]
                                 (assoc-in t [:posts {:post/id 1} :title] :x))
                               (fn [r] (swap! answers conj (some? (:error r)))))
                 (drain)
                 {:thrown @thrown :sent-to-client @got :answers @answers})))
          (is
            (= '{:type :snapshot :sub :s :result {r :member}}
               (let [chan (fn [a]
                            (reify
                              transport/Channel
                                (send! [_ m] (swap! a conj m))
                                (close! [_ _] nil)
                                (wire-format [_] (format/edn))))
                     srv (start {:registry (sync/registry)
                                 :data (fn [req] {:role (:role req)})})
                     s1 (atom [])
                     s2 (atom [])
                     a (chan s1)
                     b (chan s2)]
                 (transport/opened! srv "u" {:role :admin} a)
                 (transport/received!
                   srv
                   "u"
                   {:type :subscribe :sub :s :pattern '{:role ?r}})
                 (transport/closed! srv "u" a)
                 (transport/opened! srv "u" {:role :member} b)
                 (resync! srv (constantly true))
                 (select-keys (peek @s2) [:type :sub :result]))))
          (is
            (= '{:type :snapshot :sub :s :result {r :member}}
               (let [chan (fn [a]
                            (reify
                              transport/Channel
                                (send! [_ m] (swap! a conj m))
                                (close! [_ _] nil)
                                (wire-format [_] (format/edn))))
                     srv (start {:registry (sync/registry)
                                 :data (fn [req] {:role (:role req)})})
                     s1 (atom [])
                     s2 (atom [])
                     a (chan s1)
                     b (chan s2)]
                 (transport/opened! srv "u" {:role :admin} a)
                 (transport/received!
                   srv
                   "u"
                   {:type :subscribe :sub :s :pattern '{:role ?r}})
                 (transport/opened! srv "u" {:role :member} b)
                 (transport/closed! srv "u" a)
                 (transport/received! srv "u" {:type :resync :sub :s})
                 (select-keys (peek @s2) [:type :sub :result]))))
          (is
            (= '[{r :member} {r :guest} {r :admin}]
               (let [chan (fn [a]
                            (reify
                              transport/Channel
                                (send! [_ m] (swap! a conj m))
                                (close! [_ _] nil)
                                (wire-format [_] (format/edn))))
                     srv (start {:registry (sync/registry)
                                 :data (fn [req] {:role (:role req)})})
                     a (chan (atom []))]
                 (transport/opened! srv "u" {:role :admin} a)
                 (transport/received!
                   srv
                   "u"
                   {:type :subscribe :sub :s :pattern '{:role ?r}})
                 (transport/closed! srv "u" a)
                 (mapv (fn [role]
                         (let [s (atom [])
                               ch (chan s)]
                           (transport/opened! srv "u" {:role role} ch)
                           (transport/received! srv "u" {:type :resync :sub :s})
                           (transport/closed! srv "u" ch)
                           (:result (peek @s))))
                   [:member :guest :admin]))))
          (is
            (true?
              (let [v (let [cr (str (char 13))
                            bad (keyword (str "a" cr "b"))
                            errs (atom [])
                            sent (atom [])
                            f (format/edn)
                            srv (start {:registry (sync/registry)
                                        :data (fn [_] {:n 1})
                                        :on-error (fn [e _]
                                                    (swap! errs conj
                                                      (ex-message e)))})]
                        (transport/opened!
                          srv
                          "a"
                          {}
                          (reify
                            transport/Channel
                              (send! [_ m]
                                (if (.contains (str (format/encode f m)) cr)
                                  (throw (ex-info "carriage return" {}))
                                  (swap! sent conj m)))
                              (close! [_ _] nil)
                              (wire-format [_] f)))
                        (let [r (try (transport/received! srv
                                                          "a"
                                                          {:type :subscribe
                                                           :sub bad
                                                           :pattern '{:n ?n}})
                                     (catch Exception e
                                       [:threw (ex-message e)]))]
                          {:subscribe r
                           :sent (count @sent)
                           :reported @errs
                           :subscription-kept (contains?
                                                (subscription/subscriptions
                                                  (server/registry srv))
                                                ["a" bad])}))]
                (boolean (and ((fn [v]
                                 (and (true? (:subscribe v))
                                      (pos? (:sent v))
                                      (boolean (seq (:reported v)))))
                                v))))))
          (is
            (= {:notify :returned
                :clients 20
                :with-a-good-id 19
                :got-the-push 19}
               (let [cr (str (char 13))
                     bad (keyword (str "a" cr "b"))
                     db (atom {:n 1})
                     srv (start {:registry (sync/registry)
                                 :data (fn [_] @db)
                                 :on-error (fn [_ _] nil)})
                     attempt (fn [f]
                               (try (f)
                                    :returned
                                    (catch Exception e
                                      [:threw (ex-message e)])))
                     open (fn [cid]
                            (let [a (atom [])
                                  f (format/edn)]
                              (transport/opened!
                                srv
                                cid
                                {}
                                (reify
                                  transport/Channel
                                    (send! [_ m]
                                      (if (.contains (str (format/encode f m))
                                                     cr)
                                        (throw (ex-info "carriage return" {}))
                                        (swap! a conj (:type m))))
                                    (close! [_ _] nil)
                                    (wire-format [_] f)))
                              a))
                     boxes (mapv (fn [i] (open (str "c" i))) (range 20))]
                 (dotimes [i 20]
                   (attempt (fn []
                              (transport/received! srv
                                                   (str "c" i)
                                                   {:type :subscribe
                                                    :sub (if (= i 7) bad :x)
                                                    :pattern '{:n ?n}}))))
                 (swap! db update :n inc)
                 (let [n (attempt (fn [] (server/notify! srv)))]
                   {:notify n
                    :clients 20
                    :with-a-good-id 19
                    :got-the-push (count (filter (fn [b] (some #{:push} @b))
                                           boxes))}))))
          (is
            (= {:subscribe-a :returned
                :subscribe-b :returned
                :notify :returned
                :a-only-encode-errors true
                :b [:snapshot :push]
                :reported true}
               (let [id [:x (java.util.BitSet.)]
                     db (atom {:n 1})
                     errs (atom [])
                     f (format/edn)
                     srv (start {:registry (sync/registry)
                                 :data (fn [_] @db)
                                 :on-error (fn [e _]
                                             (swap! errs conj (ex-message e)))})
                     attempt (fn [g]
                               (try (g)
                                    :returned
                                    (catch Exception e
                                      [:threw (ex-message e)])))
                     open (fn [cid]
                            (let [a (atom [])]
                              (transport/opened! srv
                                                 cid
                                                 {}
                                                 (reify
                                                   transport/Channel
                                                     (send! [_ m]
                                                       (format/encode f m)
                                                       (swap! a conj
                                                         [(:type m)
                                                          (:type (:error m))]))
                                                     (close! [_ _] nil)
                                                     (wire-format [_] f)))
                              a))
                     say (fn [cid i]
                           (attempt
                             (fn []
                               (transport/received!
                                 srv
                                 cid
                                 {:type :subscribe :sub i :pattern '{:n ?n}}))))
                     a (open "a")
                     b (open "b")
                     sa (say "a" id)
                     sb (say "b" :x)]
                 (swap! db update :n inc)
                 (let [n (attempt (fn [] (server/notify! srv)))]
                   {:subscribe-a sa
                    :subscribe-b sb
                    :notify n
                    :a-only-encode-errors (and (boolean (seq @a))
                                               (every? #{[:error :encode]} @a))
                    :b (mapv first @b)
                    :reported (boolean (seq @errs))}))))
          ;; a fake transport: what open! is given
          (let [opens (atom [])
                t (reify
                    transport/Transport
                      (open! [_ _ _ cbs] (swap! opens conj cbs)))
                lenient (format/transit-json {:strict? false})
                c (connect t
                           {:formats [lenient (format/edn)]
                            :retry-ms [60000 60000]})
                sub! (fn sub! [id]
                       (conn/subscribe! c id {:x (->R 1)} (fn [_]) (fn [_])))]
            ;; while closed, before any channel: checked in each format the
            ;; transport may take, so strict EDN refuses the record
            (is
              (like?
                #:error{:message
                          "No handler for sg.flybot.lasagna.remote.sync_unit_test.R"}
                (thrown (fn [] (sub! :a)))))
            ;; once the channel took the lenient format, the record goes
            (let [sent (atom [])]
              ((:on-open (first @opens))
                (reify
                  transport/Channel
                    (send! [_ m] (swap! sent conj m))
                    (close! [_ _])
                    (wire-format [_] lenient)))
              (sub! :b)
              (is (= :b
                     (-> @sent
                         peek
                         :sub)))
              ;; and is checked in that format while closed again
              ((:on-close (first @opens)))
              (is (false? (open? c)))
              (is (nil? (sub! :c)))
              (close! c)
              ;; :formats must have one
              (is (like? #:error{:message #"at least one format"}
                         (thrown (fn [] (connect t {:formats []}))))))))))))
