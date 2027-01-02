(ns sg.flybot.lasagna.sync.server-test
  (:require [clojure.test :as t :refer [deftest is]]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.client-view :as client-view]
            [sg.flybot.lasagna.sync.evaluation :as evaluation]
            [sg.flybot.lasagna.sync.lww :as lww]
            [sg.flybot.lasagna.sync.path :as path]
            [sg.flybot.lasagna.sync.server :as server :refer
             [detach! expire! notify! receive! registry resync! start]]
            [sg.flybot.lasagna.sync.subscription :as subscription]))

(deftest start-test
  ;;---------------------------------------------------------------------------
  ;; The user's storage and role trees. Members see posts without :secret.
  ;;---------------------------------------------------------------------------
  (let [db (atom {{:post/id 1} {:post/id 1 :title "one" :secret "s1"}
                  {:post/id 2} {:post/id 2 :title "two" :secret "s2"}})
        posts-tree
          (fn posts-tree
            ([redact?] (posts-tree redact? (constantly true)))
            ([redact? visible?]
             (reify
               clojure.lang.ILookup
                 (valAt [this q] (.valAt this q nil))
                 (valAt [_ q nf]
                   (if-let [p (get @db q)]
                     (if (visible? p) (cond-> p redact? (dissoc :secret)) nf)
                     nf))
               clojure.lang.Seqable
                 (seq [_]
                   (seq (map #(cond-> % redact? (dissoc :secret))
                          (filter visible? (sort-by :post/id (vals @db)))))))))
        source {:posts (posts-tree false)}
        role-tree {:admin {:posts (posts-tree false)}
                   :member {:posts (posts-tree true)}}
        layout {:collections {[:posts] :post/id}}
        clock (atom 1000)
        replica (fn replica [actor]
                  (lww/replica (merge layout
                                      {:actor actor :now #(deref clock)})))
        ;; the accept function persists the changed paths; titles must not be empty
        accepted (atom [])
        accept (fn accept [{:keys [paths after] :as p} cb]
                 (swap! accepted conj (:change-id p))
                 (if (some #(and (= :title (peek %))
                                 (= "" (path/get-path after % nil)))
                           paths)
                   (cb {:error {:type :invalid :message "empty title"}})
                   (do (doseq [path paths]
                         (let [[_ q attr] path
                               v (path/get-path after path ::server/gone)]
                           (if (= ::server/gone v)
                             (swap! db update q dissoc attr)
                             (swap! db assoc-in [q attr] v))))
                       (cb {:result :ok}))))
        ;; in-memory transport: messages per subscription id
        inbox (atom {})
        srv (sync/registry {:replica (replica "server") :source source})
        srv (start {:registry srv
                    :send #(swap! inbox update (:sub %) (fnil conj []) %)
                    :accept accept})
        deliver! (fn deliver! [c sub]
                   (let [msgs (get @inbox sub)]
                     (swap! inbox dissoc sub)
                     (reduce sync/receive c msgs)))]
    ;;---------------------------------------------------------------------------
    ;; Two clients subscribe to all posts: an admin and a member
    ;;---------------------------------------------------------------------------
    (receive! srv
              {:type :subscribe
               :sub :ann
               :mode :replica
               :scope [:admin]
               :pattern '{:posts ?all}}
              {:data role-tree})
    (receive! srv
              {:type :subscribe
               :sub :bob
               :mode :replica
               :scope [:member]
               :pattern '{:posts ?all}}
              {:data role-tree})
    (let [ann (deliver! (sync/client {:replica (replica "ann")}) :ann)
          bob (deliver! (sync/client {:replica (replica "bob")}) :bob)]
      ;; each runs the pattern locally; the member never received :secret
      (is (= '{all [{:post/id 1 :title "one" :secret "s1"}
                    {:post/id 2 :title "two" :secret "s2"}]}
             (:result (evaluation/run '{:posts ?all}
                                      (sync/replica-data ann :ann)))))
      (is (= '{all [{:post/id 1 :title "one"} {:post/id 2 :title "two"}]}
             (:result (evaluation/run '{:posts ?all}
                                      (sync/replica-data bob :bob)))))
      ;;---------------------------------------------------------------------------
      ;; Bob edits a title: optimistic locally, accepted, pushed to both
      ;;---------------------------------------------------------------------------
      (swap! clock inc)
      (let [bob-edit (sync/change bob
                                  :bob
                                  :c1
                                  (assoc-in (sync/replica-data bob :bob)
                                    [:posts {:post/id 1} :title]
                                    "ONE"))
            bob (first bob-edit)]
        (is (= "ONE"
               (get-in (sync/replica-data bob :bob)
                       [:posts {:post/id 1} :title])))
        (is (= [:c1] (keys (:pending (client-view/view bob :bob)))))
        (receive! srv (second bob-edit))
        (is (= [:c1] @accepted))
        (is (= "ONE" (get-in @db [{:post/id 1} :title])))
        (is (= [:push :ack] (map :type (get @inbox :bob))))
        (let [bob (deliver! bob :bob)]
          (is (= {} (:pending (client-view/view bob :bob))))
          (is (= "ONE"
                 (get-in (sync/replica-data bob :bob)
                         [:posts {:post/id 1} :title])))
          (let [ann (deliver! ann :ann)]
            (is (= "ONE"
                   (get-in (sync/replica-data ann :ann)
                           [:posts {:post/id 1} :title])))
            ;;---------------------------------------------------------------------------
            ;; A rejected change rolls back
            ;;---------------------------------------------------------------------------
            (swap! clock inc)
            (let [edit (fn edit [c sub cid path v]
                         (sync/change
                           c
                           sub
                           cid
                           (assoc-in (sync/replica-data c sub) path v)))
                  bad (edit bob :bob :c2 [:posts {:post/id 2} :title] "")]
              (receive! srv (second bad))
              (is (= [:reject] (map :type (get @inbox :bob))))
              (let [bob (deliver! (first bad) :bob)]
                (is (= "two"
                       (get-in (sync/replica-data bob :bob)
                               [:posts {:post/id 2} :title])))
                (is (= "two" (get-in @db [{:post/id 2} :title])))
                ;;---------------------------------------------------------------------------
                ;; Concurrent offline edits of one title: the later one wins, in storage
                ;; and on both clients, whatever order they arrive in
                ;;---------------------------------------------------------------------------
                (swap! clock inc)
                (let [ann-edit (edit ann
                                     :ann
                                     :a1
                                     [:posts {:post/id 2} :title]
                                     "from ann")]
                  (swap! clock inc)
                  (let [bob-edit2 (edit bob
                                        :bob
                                        :b1
                                        [:posts {:post/id 2} :title]
                                        "from bob")]
                    ;; bob's later edit arrives first, ann's earlier one second
                    (receive! srv (second bob-edit2))
                    (receive! srv (second ann-edit))
                    (is (= "from bob" (get-in @db [{:post/id 2} :title])))
                    ;; ann's losing edit changed nothing, so it was acked without asking accept
                    (is (= :b1 (last @accepted)))
                    (let [ann (deliver! (first ann-edit) :ann)
                          bob (deliver! (first bob-edit2) :bob)]
                      (is (= "from bob"
                             (get-in (sync/replica-data ann :ann)
                                     [:posts {:post/id 2} :title])))
                      (is (= "from bob"
                             (get-in (sync/replica-data bob :bob)
                                     [:posts {:post/id 2} :title])))
                      (is (= [{} {}]
                             [(:pending (client-view/view ann :ann))
                              (:pending (client-view/view bob :bob))]))
                      ;;---------------------------------------------------------------------------
                      ;; Changes made outside sync reach subscribers through notify!
                      ;;---------------------------------------------------------------------------
                      (swap! db assoc
                        {:post/id 3}
                        {:post/id 3 :title "three" :secret "s3"})
                      (notify! srv {:changes [['?_ :posts]]})
                      (let [bob (deliver! bob :bob)]
                        (is (= ["ONE" "from bob" "three"]
                               (mapv :title
                                 (get (:result (evaluation/run
                                                 '{:posts ?all}
                                                 (sync/replica-data bob :bob)))
                                      'all))))
                        (is (nil? (some :secret
                                        (get (:result
                                               (evaluation/run
                                                 '{:posts ?all}
                                                 (sync/replica-data bob :bob)))
                                             'all))))
                        ;; a delete in storage becomes tombstones
                        (swap! db dissoc {:post/id 3})
                        (notify! srv {:changes [['?_ :posts {:post/id 3}]]})
                        (let [ann (deliver! ann :ann)]
                          (is (= 2
                                 (count (:posts (sync/replica-data ann :ann)))))
                          ;;---------------------------------------------------------------------------
                          ;; Members cannot write what they cannot read
                          ;;---------------------------------------------------------------------------
                          (receive! srv
                                    {:type :subscribe
                                     :sub :bob1
                                     :mode :replica
                                     :scope [:member]
                                     :pattern '{:posts {{:post/id 1} ?p}}}
                                    {:data role-tree})
                          (swap! inbox dissoc :bob1)
                          (receive! srv
                                    {:type :change
                                     :sub :bob1
                                     :change-id :x
                                     :delta {[:posts {:post/id 2} :title]
                                               {:value "hijack"
                                                :hlc [1 0]
                                                :actor "bob"}}})
                          (is (= [:reject :forbidden]
                                 (-> (get @inbox :bob1)
                                     first
                                     ((juxt :type (comp :type :error))))))
                          ;;---------------------------------------------------------------------------
                          ;; A permission change: bob loses access to post 2. Resyncing his
                          ;; subscription with his new tree makes his replica drop it.
                          ;;---------------------------------------------------------------------------
                          (let [bob (deliver! bob :bob)]
                            (is (= [1 2]
                                   (mapv :post/id
                                     (:posts (sync/replica-data bob :bob)))))
                            (resync! srv
                                     #{:bob}
                                     {:data {:member {:posts (posts-tree
                                                               true
                                                               #(not= 2
                                                                      (:post/id
                                                                        %)))}}})
                            (let [bob (deliver! bob :bob)]
                              (is (= [1]
                                     (mapv :post/id
                                       (:posts (sync/replica-data bob :bob)))))
                              ;; a closed connection's subscriptions are detached, then expire
                              (detach! srv [:bob1])
                              (is (true? (contains? (subscription/subscriptions
                                                      (registry srv))
                                                    :bob1)))
                              (expire! srv -1)
                              (is (false? (contains? (subscription/subscriptions
                                                       (registry srv))
                                                     :bob1)))
                              (is (true? (contains? (subscription/subscriptions
                                                      (registry srv))
                                                    :ann)))
                              ;;---------------------------------------------------------------------------
                              ;; Counters end to end: two clients like the same post at the same time
                              ;;---------------------------------------------------------------------------
                              (let [likes (atom {{:id 1} {:id 1 :likes 0}})
                                    likes-tree
                                      (reify
                                        clojure.lang.ILookup
                                          (valAt [this q] (.valAt this q nil))
                                          (valAt [_ q nf] (get @likes q nf))
                                        clojure.lang.Seqable
                                          (seq [_] (seq (vals @likes))))
                                    counted {:collections {[:items] :id}
                                             :types {'[:items ?_ :likes]
                                                       :counter}}
                                    counted-replica (fn counted-replica [actor]
                                                      (lww/replica
                                                        (assoc counted
                                                          :actor actor)))
                                    out (atom {})
                                    srv2
                                      (start
                                        {:registry (sync/registry
                                                     {:replica (counted-replica
                                                                 "server")
                                                      :source {:items
                                                                 likes-tree}})
                                         :send #(swap! out update
                                                  (:sub %)
                                                  (fnil conj [])
                                                  %)
                                         ;; a counter: store the change's difference, not its
                                         ;; result, since accepts may run at the same time
                                         :accept
                                           (fn [{:keys [paths before after]} cb]
                                             (doseq [[_ q attr :as p] paths]
                                               (swap! likes update-in
                                                 [q attr]
                                                 +
                                                 (-
                                                   (path/get-path after p 0)
                                                   (path/get-path before p 0))))
                                             (cb {:result :ok}))})
                                    take! (fn take! [c sub]
                                            (let [msgs (get @out sub)]
                                              (swap! out dissoc sub)
                                              (reduce sync/receive c msgs)))]
                                (doseq [sub [:u1 :u2]]
                                  (receive! srv2
                                            {:type :subscribe
                                             :sub sub
                                             :mode :replica
                                             :scope []
                                             :pattern '{:items ?all}}
                                            {:data {:items likes-tree}}))
                                (let [u1 (take! (sync/client {:replica
                                                                (counted-replica
                                                                  "u1")})
                                                :u1)
                                      u2 (take! (sync/client {:replica
                                                                (counted-replica
                                                                  "u2")})
                                                :u2)
                                      like (fn like [c sub cid]
                                             (sync/change
                                               c
                                               sub
                                               cid
                                               (update-in
                                                 (sync/replica-data c sub)
                                                 [:items {:id 1} :likes]
                                                 inc)))
                                      l1 (like u1 :u1 :l1)
                                      l2 (like u2 :u2 :l2)]
                                  (receive! srv2 (second l1))
                                  (receive! srv2 (second l2))
                                  (is (= 2 (get-in @likes [{:id 1} :likes])))
                                  (let [u1 (take! (first l1) :u1)
                                        u2 (take! (first l2) :u2)]
                                    (is (= [2 2]
                                           [(get-in (sync/replica-data u1 :u1)
                                                    [:items {:id 1} :likes])
                                            (get-in (sync/replica-data u2 :u2)
                                                    [:items {:id 1} :likes])]))
                                    (is
                                      (=
                                        [{:type :error
                                          :sub nil
                                          :error {:type :bad-message
                                                  :message
                                                    "a message is a map"}}]
                                        (let
                                          [sent (atom [])
                                           srv
                                             (start
                                               {:registry
                                                  (sg.flybot.lasagna.sync/registry)
                                                :send (fn [m]
                                                        (swap! sent conj m))})]
                                          (receive! srv '(1 2 3))
                                          @sent)))
                                    (is
                                      (=
                                        {:likes-stored 6 :handed-over [:c1]}
                                        (let
                                          [lww
                                             (requiring-resolve
                                               'sg.flybot.lasagna.sync.lww/replica)
                                           replica
                                             (fn [a]
                                               (lww {:actor a
                                                     :now (constantly 1000)
                                                     :collections {[:posts]
                                                                     :post/id}
                                                     :types {'[:posts ?_ :likes]
                                                               :counter}}))
                                           likes (atom 0)
                                           out (atom [])
                                           held (atom [])
                                           at [:posts {:post/id 1} :likes]
                                           tree (fn []
                                                  {:posts [{:post/id 1
                                                            :likes @likes}]})
                                           srv (start
                                                 {:registry (sync/registry
                                                              {:replica
                                                                 (replica
                                                                   "server")
                                                               :source tree})
                                                  :send (fn [m]
                                                          (swap! out conj m))
                                                  :accept
                                                    (fn [{:keys [before after
                                                                 change-id]} cb]
                                                      (swap! held conj
                                                        [change-id
                                                         (fn []
                                                           (swap! likes +
                                                             (- (path/get-path
                                                                  after
                                                                  at
                                                                  0)
                                                                (path/get-path
                                                                  before
                                                                  at
                                                                  0)))
                                                           (cb {:result
                                                                  :ok}))]))})
                                           _ (receive! srv
                                                       {:type :subscribe
                                                        :sub :s
                                                        :mode :replica
                                                        :scope []
                                                        :pattern '{:posts ?all}}
                                                       {:data tree})
                                           c0 (reduce sync/receive
                                                (sync/client {:replica (replica
                                                                         "c")})
                                                @out)
                                           _ (reset! out [])
                                           [_ msg] (sync/change
                                                     c0
                                                     :s
                                                     :c1
                                                     (update-in
                                                       (sync/replica-data c0 :s)
                                                       at
                                                       inc))]
                                          (receive! srv msg)
                                          (reset! likes 5)
                                          (notify! srv)
                                          (receive! srv msg)
                                          (run! (fn [[_ f]] (f)) @held)
                                          {:likes-stored @likes
                                           :handed-over (mapv first @held)})))
                                    (is
                                      (=
                                        {:likes-stored 1 :handed-over [:c1]}
                                        (let
                                          [lww
                                             (requiring-resolve
                                               'sg.flybot.lasagna.sync.lww/replica)
                                           replica
                                             (fn [a]
                                               (lww {:actor a
                                                     :now (constantly 1000)
                                                     :collections {[:posts]
                                                                     :post/id}
                                                     :types {'[:posts ?_ :likes]
                                                               :counter}}))
                                           likes (atom 0)
                                           out (atom [])
                                           held (atom [])
                                           at [:posts {:post/id 1} :likes]
                                           tree (fn []
                                                  {:posts [{:post/id 1
                                                            :likes @likes}]})
                                           srv (start
                                                 {:registry (sync/registry
                                                              {:replica
                                                                 (replica
                                                                   "server")
                                                               :source tree})
                                                  :send (fn [m]
                                                          (swap! out conj m))
                                                  :accept
                                                    (fn [{:keys [before after
                                                                 change-id]} cb]
                                                      (swap! held conj
                                                        [change-id
                                                         (fn []
                                                           (swap! likes +
                                                             (- (path/get-path
                                                                  after
                                                                  at
                                                                  0)
                                                                (path/get-path
                                                                  before
                                                                  at
                                                                  0)))
                                                           (cb {:result
                                                                  :ok}))]))})
                                           sub-msg {:type :subscribe
                                                    :sub :s
                                                    :mode :replica
                                                    :scope []
                                                    :pattern '{:posts ?all}}
                                           _ (receive! srv sub-msg {:data tree})
                                           c0 (reduce sync/receive
                                                (sync/client {:replica (replica
                                                                         "c")})
                                                @out)
                                           _ (reset! out [])
                                           [_ msg] (sync/change
                                                     c0
                                                     :s
                                                     :c1
                                                     (update-in
                                                       (sync/replica-data c0 :s)
                                                       at
                                                       inc))]
                                          (receive! srv msg)
                                          (detach! srv [:s])
                                          (expire! srv -1)
                                          (receive! srv sub-msg {:data tree})
                                          (receive! srv msg)
                                          (run! (fn [[_ f]] (f)) @held)
                                          {:likes-stored @likes
                                           :handed-over (mapv first @held)})))
                                    (is
                                      (=
                                        {:likes-stored 1
                                         :handed-over [:c1]
                                         :acked true}
                                        (let
                                          [lww
                                             (requiring-resolve
                                               'sg.flybot.lasagna.sync.lww/replica)
                                           replica
                                             (fn [a]
                                               (lww {:actor a
                                                     :now (constantly 1000)
                                                     :collections {[:posts]
                                                                     :post/id}
                                                     :types {'[:posts ?_ :likes]
                                                               :counter}}))
                                           likes (atom 0)
                                           out (atom [])
                                           asked (atom [])
                                           self (atom nil)
                                           at [:posts {:post/id 1} :likes]
                                           tree (fn []
                                                  {:posts [{:post/id 1
                                                            :likes @likes}]})
                                           srv
                                             (start
                                               {:registry
                                                  (sync/registry
                                                    {:replica (replica "server")
                                                     :source tree})
                                                :send (fn [m]
                                                        (swap! out conj m))
                                                :accept
                                                  (fn [{:keys [before after
                                                               change-id]} cb]
                                                    (when (= 1
                                                             (count
                                                               (swap! asked conj
                                                                 change-id)))
                                                      (let [[s m] @self]
                                                        (receive! s m)))
                                                    (swap! likes +
                                                      (- (path/get-path after
                                                                        at
                                                                        0)
                                                         (path/get-path before
                                                                        at
                                                                        0)))
                                                    (cb {:result :ok}))})
                                           _ (receive! srv
                                                       {:type :subscribe
                                                        :sub :s
                                                        :mode :replica
                                                        :scope []
                                                        :pattern '{:posts ?all}}
                                                       {:data tree})
                                           c0 (reduce sync/receive
                                                (sync/client {:replica (replica
                                                                         "c")})
                                                @out)
                                           _ (reset! out [])
                                           [_ msg] (sync/change
                                                     c0
                                                     :s
                                                     :c1
                                                     (update-in
                                                       (sync/replica-data c0 :s)
                                                       at
                                                       inc))]
                                          (reset! self [srv msg])
                                          (receive! srv msg)
                                          {:likes-stored @likes
                                           :handed-over @asked
                                           :acked
                                             (boolean
                                               (some
                                                 (fn [m]
                                                   (= [:ack :c1]
                                                      [(:type m)
                                                       (:change-id m)]))
                                                 @out))})))))))))))))))))))))

(t/deftest start-kept-1
  (t/is (= (let [srv (atom nil)
                 sent (atom [])
                 once (atom false)
                 send (fn [m]
                        (when (compare-and-set! once false true)
                          (receive! @srv {:type :nonsense :sub :x}))
                        (swap! sent conj (:type m)))]
             (reset! srv (start {:registry (sync/registry) :send send}))
             (receive! @srv
                       {:type :subscribe :sub :s :pattern '{:n ?n}}
                       {:data (fn [] {:n 1}) :start 0})
             @sent)
           [:snapshot :error])))

(t/deftest start-kept-2
  (t/is (= (let [srv (atom nil)
                 inner (atom nil)
                 call (fn [sub]
                        (try (receive!
                               @srv
                               {:type :subscribe :sub sub :pattern '{:n ?n}}
                               {:data (fn [] {:n 1}) :start 0})
                             :returned
                             (catch clojure.lang.ExceptionInfo e :threw)))
                 send (fn [m]
                        (if (= :a (:sub m))
                          (reset! inner (call :b))
                          (throw (ex-info (str :send-failed) {}))))]
             (reset! srv (start {:registry (sync/registry) :send send}))
             (let [outer (call :a)] {:inner @inner :outer outer}))
           {:inner :returned :outer :threw})))

(t/deftest start-kept-3
  (t/is
    (= (let [db (atom {:n 1})
             srv (atom nil)
             sent (atom [])
             left (atom 3)
             send (fn [m]
                    (when (pos? (first (swap-vals! left dec)))
                      (swap! db update :n inc)
                      (deref (future (notify! @srv) :done) 400 :waiting))
                    (swap! sent conj m))]
         (reset! srv (start {:registry (sync/registry) :send send}))
         (receive! @srv
                   {:type :subscribe :sub :s :pattern '{:n ?n}}
                   {:data (fn [] @db) :start 0})
         (loop [i 0]
           (when (and (< (count @sent) 4) (< i 60))
             (java.lang.Thread/sleep 50)
             (recur (inc i))))
         @sent)
       '[{:type :snapshot :sub :s :version 0 :result {n 1}}
         {:type :push :sub :s :base 0 :version 1 :delta {:replace {n 2}}}
         {:type :push :sub :s :base 1 :version 2 :delta {:replace {n 3}}}
         {:type :push :sub :s :base 2 :version 3 :delta {:replace {n 4}}}])))
