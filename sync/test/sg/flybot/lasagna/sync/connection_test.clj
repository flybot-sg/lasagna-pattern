(ns sg.flybot.lasagna.sync.connection-test
  (:require [clojure.test :as t :refer [deftest is]]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.connection :refer
             [change! connect listen! receive! restore! resubscribe! subscribe!
              unsubscribe! view]]
            [sg.flybot.lasagna.sync.lww :as lww]
            [sg.flybot.lasagna.sync.path :as path]
            [sg.flybot.lasagna.sync.server :as server]
            [sg.flybot.lasagna.sync.store :as store]))

(deftest connect-test
  ;; an in-memory "transport": the server registry in an atom
  (let [db (atom {:posts [{:id 1}]})
        reg (atom (sync/registry))
        outbox (atom [])
        ; server -> client, delivered by `flush!`
        sent (atom [])
        ; every client message
        to-server (fn to-server [msg]
                    (swap! sent conj msg)
                    (let [[r msgs]
                            (sync/handle @reg msg {:data #(deref db) :start 1})]
                      (reset! reg r)
                      (swap! outbox into msgs)))
        conn (connect {:send to-server})
        flush! (fn flush! []
                 (let [msgs @outbox]
                   (reset! outbox [])
                   (doseq [m msgs] (receive! conn m))))
        first-result (atom nil)
        changes (atom [])]
    (subscribe! conn
                :posts
                '{:posts ?posts}
                #(swap! changes conj %)
                #(reset! first-result %))
    (flush!)
    (is (= {:result '{posts [{:id 1}]}} @first-result))
    ;; the user changes data and notifies; the listener sees the change
    (swap! db update :posts conj {:id 2})
    (let [notify! (fn notify! []
                    (let [[r msgs] (sync/notify @reg)]
                      (reset! reg r)
                      (swap! outbox into msgs)))]
      (notify!)
      (flush!)
      (is (= {:result '{posts [{:id 1} {:id 2}]}} (last @changes)))
      ;; a push for a version the client does not hold triggers a resync
      (receive!
        conn
        {:type :push :sub :posts :base 99 :version 100 :delta {:replace {}}})
      (is (= {:type :resync :sub :posts} (last @sent)))
      (flush!)
      (is (= '{posts [{:id 1} {:id 2}]} (:result (view conn :posts))))
      (is (nil? (:stale? (view conn :posts))))
      ;; an invalid pattern fails the subscribe callback and is forgotten
      (let [bad (atom nil)]
        (subscribe! conn :bad '{:a (? :nope)} (fn [_]) #(reset! bad %))
        (flush!)
        (is (= :invalid-pattern
               (-> @bad
                   :error
                   :type)))
        (is (nil? (view conn :bad)))
        ;; resubscribe! after a reconnect
        (let [again (atom nil)]
          (resubscribe! conn #(reset! again %))
          (is (= {:result #{:posts}} @again))
          (let [done (atom nil)]
            (unsubscribe! conn :posts #(reset! done %))
            (is (= {:result :posts} @done))
            (is (nil? (view conn :posts)))
            ;;---------------------------------------------------------------------------
            ;; :replica mode through sync.server
            ;;---------------------------------------------------------------------------
            (let [store (atom {:todos {{:id 1}
                                         {:id 1 :text "milk" :done false}}})
                  todos-tree (reify
                               clojure.lang.ILookup
                                 (valAt [this q] (.valAt this q nil))
                                 (valAt [_ q nf] (get-in @store [:todos q] nf))
                               clojure.lang.Seqable
                                 (seq [_] (seq (vals (:todos @store)))))
                  layout {:collections {[:todos] :id}}
                  to-client (atom [])
                  srv (server/start
                        {:registry (sync/registry
                                     {:replica (lww/replica (assoc layout
                                                              :actor "server"))
                                      :source {:todos todos-tree}})
                         :send #(swap! to-client conj %)
                         :accept (fn [{:keys [paths after]} cb]
                                   (if (some #(= :text (peek %)) paths)
                                     (cb {:error {:type :forbidden
                                                  :message
                                                    "text is read-only"}})
                                     (do (doseq [p paths]
                                           (swap! store assoc-in
                                             (into [:todos] (rest p))
                                             (path/get-path after p nil)))
                                         (cb {:result :ok}))))})
                  rconn (connect {:send #(server/receive!
                                           srv
                                           %
                                           {:data {:me {:todos todos-tree}}})
                                  :replica (lww/replica (assoc layout
                                                          :actor "me"))})
                  pump! (fn pump! []
                          (let [msgs @to-client]
                            (reset! to-client [])
                            (doseq [m msgs] (receive! rconn m))))
                  seen (atom [])
                  first-todo (atom nil)]
              (subscribe! rconn
                          :todos
                          '{:todos ?all}
                          {:mode :replica :scope [:me]}
                          #(swap! seen conj %)
                          #(reset! first-todo %))
              (pump!)
              (is (= {:result '{all [{:id 1 :text "milk" :done false}]}}
                     @first-todo))
              ;; an accepted change: shown at once, then acked
              (let [ok (atom nil)]
                (change! rconn
                         :todos
                         #(assoc-in % [:todos {:id 1} :done] true)
                         #(reset! ok %))
                (is (= {:result '{all [{:id 1 :text "milk" :done true}]}}
                       (last @seen)))
                (is (nil? @ok))
                (pump!)
                (is (true? (uuid? (:result @ok))))
                (is (true? (get-in @store [:todos {:id 1} :done])))
                ;; a rejected change: shown at once, rolled back on reject
                (let [no (atom nil)]
                  (change! rconn
                           :todos
                           #(assoc-in % [:todos {:id 1} :text] "eggs")
                           #(reset! no %))
                  (is (= "eggs"
                         (-> (last @seen)
                             :result
                             (get 'all)
                             first
                             :text)))
                  (pump!)
                  (is (= :forbidden
                         (-> @no
                             :error
                             :type)))
                  (is (= "milk"
                         (-> (last @seen)
                             :result
                             (get 'all)
                             first
                             :text)))
                  ;; a paths hint compares only where the edit is
                  (let [hinted (atom nil)]
                    (change! rconn
                             :todos
                             #(assoc-in % [:todos {:id 1} :done] false)
                             {:paths [[:todos {:id 1}]]}
                             #(reset! hinted %))
                    (pump!)
                    (is (true? (uuid? (:result @hinted))))
                    (is (false? (get-in @store [:todos {:id 1} :done])))
                    ;; an edit that changes nothing
                    (let [same (atom nil)]
                      (change! rconn :todos identity #(reset! same %))
                      (is (= {:result nil} @same))
                      ;;---------------------------------------------------------------------------
                      ;; Offline: a store keeps subscriptions and pending changes across restarts
                      ;;---------------------------------------------------------------------------
                      (let [disk (store/memory-store)
                            online? (atom true)
                            conn-with-store
                              (fn conn-with-store []
                                (connect {:send #(when @online?
                                                   (server/receive!
                                                     srv
                                                     %
                                                     {:data
                                                        {:me {:todos
                                                                todos-tree}}}))
                                          :replica (lww/replica (assoc layout
                                                                  :actor "me"))
                                          :store disk}))
                            c1 (conn-with-store)]
                        (subscribe! c1
                                    :t
                                    '{:todos ?all}
                                    {:mode :replica :scope [:me]}
                                    (fn [_])
                                    (fn [_]))
                        (doseq [m @to-client] (receive! c1 m))
                        (reset! to-client [])
                        ;; offline: an edit stays pending and is saved
                        (reset! online? false)
                        (change! c1
                                 :t
                                 #(assoc-in % [:todos {:id 1} :done] true)
                                 (fn [_]))
                        (is (= 1
                               (count (:pending (:view (:result
                                                         (let [r (atom nil)]
                                                           (sync/load-item
                                                             disk
                                                             :t
                                                             #(reset! r %))
                                                           @r)))))))
                        ;; restart: a new connection restores the view and the pending edit
                        (let [c2 (conn-with-store)
                              restored (atom nil)]
                          (restore! c2 #(reset! restored %))
                          (is (= {:result #{:t}} @restored))
                          (let [heard (atom nil)]
                            (listen! c2 :t #(reset! heard %))
                            (is (true? (-> @heard
                                           :result
                                           (get 'all)
                                           first
                                           :done)))
                            (is (false? (get-in @store [:todos {:id 1} :done])))
                            ;; back online: resubscribe! resumes and sends the pending edit
                            (reset! online? true)
                            (resubscribe! c2 (fn [_]))
                            (doseq [m @to-client] (receive! c2 m))
                            (reset! to-client [])
                            (is (true? (get-in @store [:todos {:id 1} :done])))
                            (is (= {} (:pending (view c2 :t))))
                            ;; unsubscribing removes it from the store
                            (unsubscribe! c2 :t (fn [_]))
                            (is (= {:result #{}}
                                   (let [r (atom nil)]
                                     (sync/item-keys disk #(reset! r %))
                                     @r)))
                            ;; change! needs a :replica subscription
                            (let [nope (atom nil)]
                              (change! conn :posts identity #(reset! nope %))
                              (is (= :not-replica
                                     (-> @nope
                                         :error
                                         :type)))
                              (let [saved-version
                                      (fn saved-version [s id]
                                        (let [r (atom nil)]
                                          (sync/load-item s id #(reset! r %))
                                          (get-in @r [:result :view :version])))
                                    ;; pushes are saved once per :persist-ms, not one by one
                                    n (atom 0)
                                    reg (atom (sync/registry))
                                    disk (store/memory-store)
                                    c-ref (atom nil)
                                    c (connect
                                        {:send
                                           (fn [m]
                                             (let [[r ms] (sync/handle
                                                            @reg
                                                            m
                                                            {:start 1
                                                             :data #(hash-map
                                                                      :n
                                                                      @n)})]
                                               (reset! reg r)
                                               (run! #(receive! @c-ref %) ms)))
                                         :store disk
                                         :persist-ms 100})
                                    _ (reset! c-ref c)
                                    _ (subscribe! c
                                                  :n
                                                  '{:n ?n}
                                                  (fn [_])
                                                  (fn [_]))
                                    held (:version (view c :n))]
                                (is (some? held))
                                (is (= held (saved-version disk :n)))
                                (dotimes [_ 5]
                                  (swap! n inc)
                                  (let [[r ms] (sync/notify @reg)]
                                    (reset! reg r)
                                    (run! #(receive! c %) ms)))
                                (is (not= held (:version (view c :n))))
                                (is (= '{n 5} (:result (view c :n))))
                                (is (= held (saved-version disk :n)))
                                (Thread/sleep 300)
                                (is (= (:version (view c :n))
                                       (saved-version disk :n)))))))))))))))))))

(t/deftest receive-answer!-kept-1
  (t/is
    (= (let [sent (atom [])
             v {'all [{:post/id 1 :title :old}]}
             push (fn [n]
                    {:type :push
                     :sub :s
                     :from n
                     :to (inc n)
                     :version (inc n)
                     :delta nil})
             c (connect {:send (fn [m] (swap! sent conj (:type m)))})]
         (subscribe! c :s '{:posts ?all} (fn [_]) (fn [_]))
         (receive!
           c
           {:type :snapshot :sub :s :version 1 :data v :value v :result v})
         (doseq [n [7 8 9 10]] (receive! c (push n)))
         @sent)
       [:subscribe :resync :resync :resync :resync])))

(t/deftest receive-answer!-kept-2
  (t/is
    (= (let [sent (atom [])
             v {'all [{:post/id 1 :title :old}]}
             push (fn [n]
                    {:type :push
                     :sub :s
                     :from n
                     :to (inc n)
                     :version (inc n)
                     :delta nil})
             c (connect {:send (fn [m] (swap! sent conj (:type m)))})]
         (subscribe! c :s '{:posts ?all} (fn [_]) (fn [_]))
         (receive!
           c
           {:type :snapshot :sub :s :version 1 :data v :value v :result v})
         (receive! c (push 7))
         (receive! c {:type :error :sub :s :error {:type :unavailable}})
         (receive! c (push 8))
         @sent)
       [:subscribe :resync :resync])))

(t/deftest receive-answer!-kept-3
  (t/is
    (= (let [sent (atom [])
             v {'all [{:post/id 1 :title :old}]}
             push (fn [n]
                    {:type :push
                     :sub :s
                     :from n
                     :to (inc n)
                     :version (inc n)
                     :delta nil})
             err {:type :error :sub :s :error {:type :encode}}
             c (connect {:send (fn [m] (swap! sent conj (:type m)))})]
         (subscribe! c :s '{:posts ?all} (fn [_]) (fn [_]))
         (receive!
           c
           {:type :snapshot :sub :s :version 1 :data v :value v :result v})
         (doseq [n [7 8 9]]
           (receive! c (push n))
           (receive! c err))
         (receive! c (push 10))
         @sent)
       [:subscribe :resync :resync :resync :resync])))

(t/deftest change*!-kept-1
  (t/is
    (= (let [c (connect {:send (fn [_])
                         :replica ((requiring-resolve
                                     'sg.flybot.lasagna.sync.lww/replica)
                                    {:actor "c"
                                     :collections {[:posts] :post/id}})})
             got (atom [])]
         (subscribe! c :s '{:posts ?all} {:mode :replica} (fn [_]) (fn [_]))
         (let [threw (try (change! c
                                   :s
                                   (fn [d] (update d :n inc))
                                   (fn [r] (swap! got conj r)))
                          nil
                          (catch Throwable e (.getName (class e))))
               e (:error (first @got))]
           {:threw threw
            :calls (count @got)
            :error? (and (keyword? (:type e)) (string? (:message e)))}))
       {:threw nil :calls 1 :error? true})))

(t/deftest change*!-kept-2
  (t/is
    (= (let [c (connect {:send (fn [_])
                         :replica ((requiring-resolve
                                     'sg.flybot.lasagna.sync.lww/replica)
                                    {:actor "c"
                                     :collections {[:posts] :post/id}})})
             got (atom [])]
         (subscribe! c :s '{:posts ?all} {:mode :replica} (fn [_]) (fn [_]))
         (receive! c
                   {:type :error
                    :sub :s
                    :error {:type :unavailable :message "not now"}})
         (let [threw (try (change!
                            c
                            :s
                            (fn [d]
                              (assoc-in d [:posts {:post/id 1} :title] "x"))
                            (fn [r] (swap! got conj r)))
                          nil
                          (catch Throwable e (.getName (class e))))
               e (:error (first @got))]
           {:threw threw
            :calls (count @got)
            :error? (and (keyword? (:type e)) (string? (:message e)))}))
       {:threw nil :calls 1 :error? true})))

(t/deftest change*!-kept-3
  (t/is
    (= (let [c (connect {:send (fn [_])
                         :replica ((requiring-resolve
                                     'sg.flybot.lasagna.sync.lww/replica)
                                    {:actor "c"
                                     :collections {[:posts] :post/id}})})
             got (atom [])]
         (subscribe! c :s '{:posts ?all} {:mode :replica} (fn [_]) (fn [_]))
         (unsubscribe! c :s (fn [_]))
         (subscribe! c :s '{:posts ?all} {:mode :replica} (fn [_]) (fn [_]))
         (let [threw (try (change!
                            c
                            :s
                            (fn [d]
                              (assoc-in d [:posts {:post/id 1} :title] "x"))
                            (fn [r] (swap! got conj r)))
                          nil
                          (catch Throwable e (.getName (class e))))
               e (:error (first @got))]
           {:threw threw
            :calls (count @got)
            :error? (and (keyword? (:type e)) (string? (:message e)))}))
       {:threw nil :calls 1 :error? true})))

(t/deftest after-throw-kept-1
  (t/is (= (let [sent (atom [])
                 errors (atom [])
                 store (reify
                         sync/Store
                           (save-item [_ _ _ _]
                             (throw (java.io.IOException. "disk full"))))
                 c (connect {:persist-ms 0
                             :on-store-error #(swap! errors conj %)
                             :store store
                             :send (fn [m] (swap! sent conj (:type m)))})
                 r (try (subscribe! c :s '{:posts ?all} (fn [_]) (fn [_]))
                        :returned
                        (catch Exception _ :threw))]
             {:subscribe r :sent @sent :error-types (set (map :type @errors))})
           {:subscribe :returned :sent [:subscribe] :error-types #{:store}})))

(t/deftest after-throw-kept-2
  (t/is (= (let [sent (atom [])
                 errors (atom [])
                 store (reify
                         sync/Store
                           (save-item [_ _ _ _]
                             (throw (ex-info "cannot write"
                                             {:type :unwritable}))))
                 c (connect {:persist-ms 0
                             :on-store-error #(swap! errors conj %)
                             :store store
                             :send (fn [m] (swap! sent conj (:type m)))})
                 r (try (subscribe! c :s '{:posts ?all} (fn [_]) (fn [_]))
                        :returned
                        (catch Exception _ :threw))]
             {:subscribe r :sent @sent :reported? (boolean (seq @errors))})
           {:subscribe :returned :sent [:subscribe] :reported? true})))

(t/deftest after-throw-kept-3
  (t/is
    (= (let [v #(deref (requiring-resolve %))
             f (java.io.File/createTempFile "case" ".edn")
             _ (.delete f)
             sent (atom [])
             got (atom [])
             c (connect {:persist-ms 0
                         :store ((v 'sg.flybot.lasagna.sync.store/file-store)
                                  (str f))
                         :send (fn [m] (swap! sent conj (:type m)))})
             try* (fn [g] (try (g) :returned (catch Exception _ :threw)))
             r (try* #(subscribe! c
                                  (java.time.Instant/ofEpochSecond 0)
                                  '{:posts ?all}
                                  (fn [_])
                                  (fn [x] (swap! got conj x))))]
         (.delete f)
         (.delete (java.io.File. (str f ".tmp")))
         {:subscribe r :callback @got :sent @sent})
       {:subscribe :returned :callback [] :sent [:subscribe]})))

(t/deftest resubscribe*!-kept-1
  (t/is (= (let [answers (atom [])
                 c (connect {:send (fn [_] (throw (ex-info "No handler" {})))})]
             (try (subscribe! c :only '{:a ?a} (fn [_]) (fn [_]))
                  (catch Exception _ nil))
             (try (resubscribe! c (fn [r] (swap! answers conj r)))
                  (catch Exception _ nil))
             (mapv (fn [r] (or (contains? r :result) (contains? r :error)))
               @answers))
           [true])))

(t/deftest resubscribe*!-kept-2
  (t/is
    (= (let [down (atom false)
             answers (atom [])
             c (connect {:send (fn [_]
                                 (when @down
                                   (throw (ex-info "Disconnected" {}))))})]
         (subscribe! c :one '{:a ?a} (fn [_]) (fn [_]))
         (reset! down true)
         (let [threw (try (unsubscribe! c :one (fn [r] (swap! answers conj r)))
                          nil
                          (catch Exception e (ex-message e)))]
           {:threw threw :answers @answers}))
       {:threw nil :answers [{:error {:type :send :message "Disconnected"}}]})))

(t/deftest resubscribe*!-kept-3
  (t/is (= (let [calls (atom 0)
                 c (connect {:send (fn [m]
                                     (when (= :bad (:sub m))
                                       (throw (ex-info "No handler" {}))))})]
             (try (subscribe! c :bad '{:a ?a} (fn [_]) (fn [_]))
                  (catch Exception _ nil))
             (subscribe! c :good '{:b ?b} (fn [_]) (fn [_]))
             (try (resubscribe! c
                                (fn [_]
                                  (swap! calls inc)
                                  (throw (ex-info "Callback failed" {}))))
                  (catch Exception _ nil))
             @calls)
           1)))

(t/deftest receive-answer!-kept-4
  (t/is (= (let [heard (atom [])
                 c (connect {:send (fn [_])})]
             (listen! c :s (fn [_]))
             (receive!
               c
               {:type :error :sub :s :error {:type :invalid :message "bad"}})
             (listen! c :s (fn [x] (swap! heard conj x)))
             @heard)
           [])))

(t/deftest receive-answer!-kept-5
  (t/is (= (let [sent (atom [])
                 c (connect {:send (fn [m] (swap! sent conj m))})]
             (subscribe! c :s '{:user {:name ?n}} (fn [_]) (fn [_]))
             (receive! c
                       {:type :error
                        :sub :s
                        :error {:type :match-failure :message "no match"}})
             (reset! sent [])
             (resubscribe! c (fn [_]))
             (mapv (juxt :type :sub) @sent))
           [[:subscribe :s]])))

(t/deftest receive-answer!-kept-6
  (t/is
    (= (let [heard (atom [])
             got (atom [])
             c (connect {:send (fn [_])})]
         (subscribe! c
                     :s
                     '{:user ?u}
                     (fn [x] (swap! heard conj x))
                     (fn [x] (swap! got conj x)))
         (receive! c
                   {:type :error
                    :sub :s
                    :error {:type :match-failure :message "no match"}})
         (receive! c {:type :snapshot :sub :s :version 1 :result {}})
         {:callback @got
          :listener @heard
          :view (some-> (view c :s)
                        (select-keys [:result :error :stale?]))})
       {:callback [{:error {:type :match-failure :message "no match"}}]
        :listener [{:result {}}]
        :view {:result {}}})))

(t/deftest resync?-kept-1
  (t/is (= (let [sent (atom [])
                 got (atom [])
                 c (connect {:send (fn [m] (swap! sent conj (:type m)))})]
             (subscribe! c :s '{:a ?a} (fn [_]) (fn [x] (swap! got conj x)))
             (let [n (count @sent)]
               (receive! c
                         {:type :push
                          :sub :s
                          :from 4
                          :to 5
                          :base 4
                          :version 5
                          :delta {'a 5}})
               {:by-push (subvec @sent n) :callback-got @got}))
           {:by-push [:resync] :callback-got []})))

(t/deftest resync?-kept-2
  (t/is
    (= (let [sent (atom [])
             got (atom [])
             c (connect {:send (fn [m] (swap! sent conj (:type m)))})]
         (subscribe! c :s '{:a ?a} (fn [_]) (fn [_]))
         (receive! c {:type :snapshot :sub :s :version 1 :result {'a 1}})
         (subscribe! c :s '{:a ?a} (fn [_]) (fn [x] (swap! got conj x)))
         (resubscribe! c (fn [_]))
         (let [n (count @sent)]
           (receive! c
                     {:type :push
                      :sub :s
                      :from 8
                      :to 9
                      :base 8
                      :version 9
                      :delta {'a 9}})
           {:by-push (subvec @sent n) :callback-got @got}))
       {:by-push [:resync] :callback-got []})))
