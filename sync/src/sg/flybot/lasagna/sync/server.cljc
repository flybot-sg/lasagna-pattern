(ns sg.flybot.lasagna.sync.server
  "Server wrapper around the pure registry: holds it, runs your accept
   function for `:replica` changes, and sends the resulting messages.

   ```clojure
   (def srv (start {:registry (sync/registry {:replica (lww/replica {...})
                                              :source  #(source-tree)})
                    :send     (fn [msg] (send-to-client! (:sub msg) msg))
                    :accept   (fn [proposal cb]
                                ;; persist (:paths proposal) from (:after proposal)
                                ;; with your own mutations, then:
                                (cb {:result :ok}))}))

   ;; transport: for every client message
   (receive! srv msg {:data (role-tree session)})

   ;; after changing data outside sync
   (notify! srv {:changes [['?_ :posts {:post/id 1}]]})
   ```

   `accept` gets a proposal (see `sync/propose`) and a single callback,
   called once with `{:result ...}` to accept or `{:error ...}` to reject.
   Routing a message to its client by `:sub` is the transport's job, so
   subscription ids must be unique across connections."
  (:require [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.hlc :as hlc]
            [sg.flybot.lasagna.sync.evaluation :as evaluation]
            [sg.flybot.lasagna.sync.path :as path]
            sg.flybot.lasagna.sync.message
            [sg.flybot.lasagna.sync.subscription :as subscription]
            [sg.flybot.lasagna.sync.client-view :as client-view]))

(defprotocol Server
  "A running server, made by `start`. It holds the registry; nothing else
   can change it."
  (registry [srv]
    "The current registry, a value.")
  (receive! [srv msg] [srv msg opts]
    "Handle a client message. `opts` is `{:data tree}`, the subscriber's
     own data tree, needed for `:subscribe`. A malformed message is
     answered with a `:bad-message` error (see `sync/message-problem`).")
  (resync! [srv pred] [srv pred opts]
    "Send fresh snapshots to the subscriptions whose id satisfies `pred`,
     e.g. those of a session whose role changed; see `sync/resync-where`.
     `opts`: `{:data tree-or-fn-of-id}` for subscriptions whose data is not
     a function.")
  (detach! [srv ids]
    "Mark subscriptions `ids` as disconnected now, e.g. when their
     connection closes. They can be resumed until `expire!` removes them.")
  (expire! [srv ttl]
    "Remove subscriptions detached more than `ttl` ms ago. Call it
     periodically.")
  (notify! [srv] [srv opts]
    "Tell sync that data changed outside it; see `sync/notify`."))

(defn- apply!
  "Swap the server's state in `state` with `f` returning
   `[state messages]`, then send the messages."
  [state send f]
  (let [msgs (volatile! nil)]
    (swap! state (fn [s]
                   (let [[s ms] (f s)]
                     (vreset! msgs ms)
                     s)))
    (run! send @msgs)))

(defn- with-registry
  "The server's state with its registry changed by `f`, a fn of the registry
   returning `[registry messages]`. Returns `[state messages]`."
  {:examples {[{:registry 1 :running {} :claims 0} (fn [r] [(inc r) [:m]])]
                [{:registry 2 :running {} :claims 0} [:m]]
              [{:registry 1 :running {[:s :c1] 1} :claims 1} (fn [r] [r nil])]
                [{:registry 1 :running {[:s :c1] 1} :claims 1} nil]}}
  [state f]
  (let [[r ms] (f (:registry state))] [(assoc state :registry r) ms]))

(defn- claim-change
  "Put `change`, `[sub change-id]`, in progress. Returns `[state claim]`: the
   claim is a number of its own, to release it with, or nil when the change
   is in progress already."
  {:examples
     {[{:running {} :claims 0} [:s :c1]] [{:running {[:s :c1] 1} :claims 1} 1]
      ;; resent while its accept is still running
      [{:running {[:s :c1] 1} :claims 1} [:s :c1]] [{:running {[:s :c1] 1}
                                                     :claims 1} nil]
      ;; another change-id, another subscription
      [{:running {[:s :c1] 1} :claims 1} [:s :c2]]
        [{:running {[:s :c1] 1 [:s :c2] 2} :claims 2} 2]
      [{:running {[:s :c1] 1} :claims 1} [:t :c1]]
        [{:running {[:s :c1] 1 [:t :c1] 2} :claims 2} 2]
      ;; resent after it was released
      [{:running {} :claims 1} [:s :c1]] [{:running {[:s :c1] 2} :claims 2} 2]}}
  [{:keys [running claims] :as state} change]
  (if (contains? running change)
    [state nil]
    (let [claim (inc claims)]
      [(assoc state
         :claims claim
         :running (assoc running change claim)) claim])))

(defn- claim!
  "Claim `change` in `state`, see `claim-change`. Returns the claim or nil."
  [state change]
  (let [claimed (volatile! nil)]
    (swap! state (fn [s]
                   (let [[s claim] (claim-change s change)]
                     (vreset! claimed claim)
                     s)))
    @claimed))

(defn- release-change
  "The state with `change` no longer in progress, if `claim` is what holds it:
   one claimed again since then stays."
  {:examples {[{:running {[:s :c1] 1 [:s :c2] 2} :claims 2} [:s :c1] 1]
                {:running {[:s :c2] 2} :claims 2}
              [{:running {[:s :c1] 2} :claims 2} [:s :c1] 1]
                {:running {[:s :c1] 2} :claims 2}
              [{:running {} :claims 1} [:s :c1] 1] {:running {} :claims 1}}}
  [state change claim]
  (cond-> state
    (= claim (get-in state [:running change])) (update :running dissoc change)))

(defn- release-on-throw!
  "Call `f`. When it throws, `change` is no longer in progress."
  [state change claim f]
  (let [returned (volatile! false)]
    (try (let [v (f)]
           (vreset! returned true)
           v)
         (finally (when-not @returned
                    (swap! state release-change change claim))))))

(defn- proposal-step
  "What is to be done with a proposed change, the result of `sync/propose`:
   `:reject` it, `:commit` it without asking when it alters nothing, or ask
   `:accept`."
  {:examples {[{:error {:type :forbidden}}] :reject
              [{:proposal {:paths []}}] :commit
              [{:proposal {:paths [[:a]]}}] :accept}}
  [{:keys [proposal error]}]
  (cond error :reject
        (empty? (:paths proposal)) :commit
        :else :accept))

(defn- run-change!
  "Check the claimed change `msg` against the canonical state and do what
   `proposal-step` says. Its answer releases it in the same swap, before the
   messages are sent: one resent earlier is answered by them, one resent
   later is checked against the state that has the answer."
  [state send accept msg claim]
  (let [{:keys [sub change-id]} msg
        change [sub change-id]
        settle! (fn [f]
                  (apply! state
                          send
                          #(with-registry (release-change % change claim) f)))
        {:keys [proposal error] :as proposed}
          (sg.flybot.lasagna.sync/propose (:registry @state) sub msg)]
    (case (proposal-step proposed)
      :reject (settle! #(sg.flybot.lasagna.sync/reject %
                                                       {:sub sub
                                                        :change-id change-id}
                                                       error))
      :commit (settle! #(sg.flybot.lasagna.sync/commit % proposal))
      :accept (accept
                proposal
                (fn [{:keys [error]}]
                  (release-on-throw!
                    state
                    change
                    claim
                    (fn []
                      (settle!
                        (if error
                          #(sg.flybot.lasagna.sync/reject % proposal error)
                          #(sg.flybot.lasagna.sync/commit % proposal))))))))))

(defn- receive-change!
  "Handle the change `msg`, unless it is in progress already: then the answer
   of the running one answers it too. `read-first!` is called with its
   subscription before it is checked."
  [state send accept read-first! msg]
  (let [change [(:sub msg) (:change-id msg)]]
    (when-let [claim (claim! state change)]
      (release-on-throw! state
                         change
                         claim
                         (fn []
                           (read-first! (:sub msg))
                           (run-change! state send accept msg claim))))))

(defn start
  "A `Server`. Options:
   - `:registry` — a `sync/registry` (required)
   - `:send`     — fn of one server message (required)
   - `:accept`   — fn of `[proposal cb]` for `:replica` changes (default:
                   accept everything). It must call `cb`; an exception it
                   throws goes to the caller of `receive!`. While it runs for
                   a change, the same change (same subscription and
                   change-id) received again is not handed to it: its one
                   answer answers both. Once it has answered or thrown, a
                   change resent is handled anew."
  [{:keys [registry send accept] :or {accept (fn [_ cb] (cb {:result :ok}))}}]
  (assert (fn? send) "start needs a :send function")
  (let [;; :running is the changes in progress, {[sub change-id] claim}
        state (atom {:registry registry :running {} :claims 0})
        apply! (fn [f]
                 (sg.flybot.lasagna.sync.server/apply! state
                                                       send
                                                       #(with-registry % f)))
        ;; before a change is answered: read what the source could not be
        ;; read at before, where the change's subscription reads
        read-first!
          (fn [sub]
            (when (sg.flybot.lasagna.sync.subscription/unread? (:registry
                                                                 @state)
                                                               sub)
              (apply! (fn [r] (sg.flybot.lasagna.sync/read-unread r sub)))))]
    (reify
      Server
        (registry [_] (:registry @state))
        (receive! [this msg] (receive! this msg {}))
        (receive! [_ msg opts]
          (let [refusal (sg.flybot.lasagna.sync.message/refusal msg :reject)]
            (cond refusal (do (when (= :reject (:type refusal))
                                (read-first! (:sub refusal)))
                              (send refusal))
                  (not= :change (:type msg))
                    (apply! #(sg.flybot.lasagna.sync/handle % msg opts))
                  ;; the accept step; a change is checked against the canonical
                  ;; state
                  :else (receive-change! state send accept read-first! msg))))
        (resync! [this pred] (resync! this pred {}))
        (resync! [_ pred opts]
          (apply! #(sg.flybot.lasagna.sync/resync-where % pred opts)))
        (detach! [_ ids]
          (let [now (sg.flybot.lasagna.sync.hlc/now-ms)]
            (:registry (swap! state update
                         :registry
                         #(reduce (fn [r id]
                                    (sg.flybot.lasagna.sync.subscription/detach
                                      r
                                      id
                                      now))
                            %
                            ids)))))
        (expire! [_ ttl]
          (:registry (swap! state update
                       :registry
                       sg.flybot.lasagna.sync.subscription/expire
                       (sg.flybot.lasagna.sync.hlc/now-ms)
                       ttl)))
        (notify! [this] (notify! this {}))
        (notify! [_ opts] (apply! #(sg.flybot.lasagna.sync/notify % opts))))))

^:rct/test
(comment
  (require '[sg.flybot.lasagna.sync :as sync]
           '[sg.flybot.lasagna.sync.lww :as lww])
  ;;---------------------------------------------------------------------------
  ;; The user's storage and role trees. Members see posts without :secret.
  ;;---------------------------------------------------------------------------
  (def db
    (atom {{:post/id 1} {:post/id 1 :title "one" :secret "s1"}
           {:post/id 2} {:post/id 2 :title "two" :secret "s2"}}))
  (defn posts-tree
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
  (def source {:posts (posts-tree false)})
  (def role-tree
    {:admin {:posts (posts-tree false)} :member {:posts (posts-tree true)}})
  (def layout {:collections {[:posts] :post/id}})
  (def clock (atom 1000))
  (defn replica
    [actor]
    (lww/replica (merge layout {:actor actor :now #(deref clock)})))
  ;; the accept function persists the changed paths; titles must not be empty
  (def accepted (atom []))
  (defn accept
    [{:keys [paths after] :as p} cb]
    (swap! accepted conj (:change-id p))
    (if (some #(and (= :title (peek %)) (= "" (path/get-path after % nil)))
              paths)
      (cb {:error {:type :invalid :message "empty title"}})
      (do (doseq [path paths]
            (let [[_ q attr] path
                  v (path/get-path after path ::gone)]
              (if (= ::gone v)
                (swap! db update q dissoc attr)
                (swap! db assoc-in [q attr] v))))
          (cb {:result :ok}))))
  ;; in-memory transport: messages per subscription id
  (def inbox (atom {}))
  (def srv (sync/registry {:replica (replica "server") :source source}))
  (def srv
    (start {:registry srv
            :send #(swap! inbox update (:sub %) (fnil conj []) %)
            :accept accept}))
  (defn deliver!
    [c sub]
    (let [msgs (get @inbox sub)]
      (swap! inbox dissoc sub)
      (reduce sync/receive c msgs)))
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
  (def ann (deliver! (sync/client {:replica (replica "ann")}) :ann))
  (def bob (deliver! (sync/client {:replica (replica "bob")}) :bob))
  ;; each runs the pattern locally; the member never received :secret
  (:result (evaluation/run '{:posts ?all} (sync/replica-data ann :ann)))
  ;=> '{all [{:post/id 1 :title "one" :secret "s1"} {:post/id 2 :title "two" :secret "s2"}]}
  (:result (evaluation/run '{:posts ?all} (sync/replica-data bob :bob)))
  ;=> '{all [{:post/id 1 :title "one"} {:post/id 2 :title "two"}]}
  ;;---------------------------------------------------------------------------
  ;; Bob edits a title: optimistic locally, accepted, pushed to both
  ;;---------------------------------------------------------------------------
  (swap! clock inc)
  (def bob-edit
    (sync/change bob
                 :bob
                 :c1
                 (assoc-in (sync/replica-data bob :bob)
                   [:posts {:post/id 1} :title]
                   "ONE")))
  (def bob (first bob-edit))
  (get-in (sync/replica-data bob :bob) [:posts {:post/id 1} :title]) ;=> "ONE"
  (keys (:pending (client-view/view bob :bob))) ;=> [:c1]
  (receive! srv (second bob-edit))
  @accepted ;=> [:c1]
  (get-in @db [{:post/id 1} :title]) ;=> "ONE"
  (map :type (get @inbox :bob)) ;=> [:push :ack]
  (def bob (deliver! bob :bob))
  (:pending (client-view/view bob :bob)) ;=> {}
  (get-in (sync/replica-data bob :bob) [:posts {:post/id 1} :title]) ;=> "ONE"
  (def ann (deliver! ann :ann))
  (get-in (sync/replica-data ann :ann) [:posts {:post/id 1} :title]) ;=> "ONE"
  ;;---------------------------------------------------------------------------
  ;; A rejected change rolls back
  ;;---------------------------------------------------------------------------
  (swap! clock inc)
  (defn edit
    [c sub cid path v]
    (sync/change c sub cid (assoc-in (sync/replica-data c sub) path v)))
  (def bad (edit bob :bob :c2 [:posts {:post/id 2} :title] ""))
  (receive! srv (second bad))
  (map :type (get @inbox :bob)) ;=> [:reject]
  (def bob (deliver! (first bad) :bob))
  (get-in (sync/replica-data bob :bob) [:posts {:post/id 2} :title]) ;=> "two"
  (get-in @db [{:post/id 2} :title]) ;=> "two"
  ;;---------------------------------------------------------------------------
  ;; Concurrent offline edits of one title: the later one wins, in storage
  ;; and on both clients, whatever order they arrive in
  ;;---------------------------------------------------------------------------
  (swap! clock inc)
  (def ann-edit (edit ann :ann :a1 [:posts {:post/id 2} :title] "from ann"))
  (swap! clock inc)
  (def bob-edit2 (edit bob :bob :b1 [:posts {:post/id 2} :title] "from bob"))
  ;; bob's later edit arrives first, ann's earlier one second
  (receive! srv (second bob-edit2))
  (receive! srv (second ann-edit))
  (get-in @db [{:post/id 2} :title]) ;=> "from bob"
  ;; ann's losing edit changed nothing, so it was acked without asking accept
  (last @accepted) ;=> :b1
  (def ann (deliver! (first ann-edit) :ann))
  (def bob (deliver! (first bob-edit2) :bob))
  (get-in (sync/replica-data ann :ann) [:posts {:post/id 2} :title]) ;=> "from bob"
  (get-in (sync/replica-data bob :bob) [:posts {:post/id 2} :title]) ;=> "from bob"
  [(:pending (client-view/view ann :ann))
   (:pending (client-view/view bob :bob))] ;=> [{} {}]
  ;;---------------------------------------------------------------------------
  ;; Changes made outside sync reach subscribers through notify!
  ;;---------------------------------------------------------------------------
  (swap! db assoc {:post/id 3} {:post/id 3 :title "three" :secret "s3"})
  (notify! srv {:changes [['?_ :posts]]})
  (def bob (deliver! bob :bob))
  (mapv :title
    (get (:result (evaluation/run '{:posts ?all} (sync/replica-data bob :bob)))
         'all))
  ;=> ["ONE" "from bob" "three"]
  (some :secret
        (get (:result (evaluation/run '{:posts ?all}
                                      (sync/replica-data bob :bob)))
             'all)) ;=> nil
  ;; a delete in storage becomes tombstones
  (swap! db dissoc {:post/id 3})
  (notify! srv {:changes [['?_ :posts {:post/id 3}]]})
  (def ann (deliver! ann :ann))
  (count (:posts (sync/replica-data ann :ann))) ;=> 2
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
                       {:value "hijack" :hlc [1 0] :actor "bob"}}})
  (-> (get @inbox :bob1)
      first
      ((juxt :type (comp :type :error)))) ;=> [:reject :forbidden]
  ;;---------------------------------------------------------------------------
  ;; A permission change: bob loses access to post 2. Resyncing his
  ;; subscription with his new tree makes his replica drop it.
  ;;---------------------------------------------------------------------------
  (def bob (deliver! bob :bob))
  (mapv :post/id (:posts (sync/replica-data bob :bob))) ;=> [1 2]
  (resync! srv
           #{:bob}
           {:data {:member {:posts (posts-tree true #(not= 2 (:post/id %)))}}})
  (def bob (deliver! bob :bob))
  (mapv :post/id (:posts (sync/replica-data bob :bob))) ;=> [1]
  ;; a closed connection's subscriptions are detached, then expire
  (detach! srv [:bob1])
  (contains? (subscription/subscriptions (registry srv)) :bob1) ;=> true
  (expire! srv -1)
  (contains? (subscription/subscriptions (registry srv)) :bob1) ;=> false
  (contains? (subscription/subscriptions (registry srv)) :ann) ;=> true
  ;;---------------------------------------------------------------------------
  ;; Counters end to end: two clients like the same post at the same time
  ;;---------------------------------------------------------------------------
  (def likes (atom {{:id 1} {:id 1 :likes 0}}))
  (def likes-tree
    (reify
      clojure.lang.ILookup
        (valAt [this q] (.valAt this q nil))
        (valAt [_ q nf] (get @likes q nf))
      clojure.lang.Seqable
        (seq [_] (seq (vals @likes)))))
  (def counted
    {:collections {[:items] :id} :types {'[:items ?_ :likes] :counter}})
  (defn counted-replica [actor] (lww/replica (assoc counted :actor actor)))
  (def out (atom {}))
  (def srv2
    (start {:registry (sync/registry {:replica (counted-replica "server")
                                      :source {:items likes-tree}})
            :send #(swap! out update (:sub %) (fnil conj []) %)
            ;; a counter: store the change's difference, not its
            ;; result, since accepts may run at the same time
            :accept (fn [{:keys [paths before after]} cb]
                      (doseq [[_ q attr :as p] paths]
                        (swap! likes update-in
                          [q attr]
                          +
                          (- (path/get-path after p 0)
                             (path/get-path before p 0))))
                      (cb {:result :ok}))}))
  (defn take!
    [c sub]
    (let [msgs (get @out sub)]
      (swap! out dissoc sub)
      (reduce sync/receive c msgs)))
  (doseq [sub [:u1 :u2]]
    (receive! srv2
              {:type :subscribe
               :sub sub
               :mode :replica
               :scope []
               :pattern '{:items ?all}}
              {:data {:items likes-tree}}))
  (def u1 (take! (sync/client {:replica (counted-replica "u1")}) :u1))
  (def u2 (take! (sync/client {:replica (counted-replica "u2")}) :u2))
  (defn like
    [c sub cid]
    (sync/change
      c
      sub
      cid
      (update-in (sync/replica-data c sub) [:items {:id 1} :likes] inc)))
  (def l1 (like u1 :u1 :l1))
  (def l2 (like u2 :u2 :l2))
  (receive! srv2 (second l1))
  (receive! srv2 (second l2))
  (get-in @likes [{:id 1} :likes]) ;=> 2
  (def u1 (take! (first l1) :u1))
  (def u2 (take! (first l2) :u2))
  [(get-in (sync/replica-data u1 :u1) [:items {:id 1} :likes])
   (get-in (sync/replica-data u2 :u2) [:items {:id 1} :likes])]
  ;=> [2 2]
)

^:rct/test
(comment
  (= (let [sent (atom [])
           srv (start {:registry (sg.flybot.lasagna.sync/registry)
                       :send (fn [m] (swap! sent conj m))})]
       (receive! srv '(1 2 3))
       @sent)
     [{:type :error
       :sub nil
       :error {:type :bad-message :message "a message is a map"}}])
  ;=> true
)

^:rct/test
(comment
  (= (let [lww (requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
           replica (fn [a]
                     (lww {:actor a
                           :now (constantly 1000)
                           :collections {[:posts] :post/id}
                           :types {'[:posts ?_ :likes] :counter}}))
           likes (atom 0)
           out (atom [])
           held (atom [])
           at [:posts {:post/id 1} :likes]
           tree (fn [] {:posts [{:post/id 1 :likes @likes}]})
           srv (start {:registry (sync/registry {:replica (replica "server")
                                                 :source tree})
                       :send (fn [m] (swap! out conj m))
                       :accept (fn [{:keys [before after change-id]} cb]
                                 (swap! held conj
                                   [change-id
                                    (fn []
                                      (swap! likes +
                                        (- (path/get-path after at 0)
                                           (path/get-path before at 0)))
                                      (cb {:result :ok}))]))})
           _ (receive! srv
                       {:type :subscribe
                        :sub :s
                        :mode :replica
                        :scope []
                        :pattern '{:posts ?all}}
                       {:data tree})
           c0 (reduce sync/receive (sync/client {:replica (replica "c")}) @out)
           _ (reset! out [])
           [_ msg] (sync/change c0
                                :s
                                :c1
                                (update-in (sync/replica-data c0 :s) at inc))]
       (receive! srv msg)
       (reset! likes 5)
       (notify! srv)
       (receive! srv msg)
       (run! (fn [[_ f]] (f)) @held)
       {:likes-stored @likes :handed-over (mapv first @held)})
     {:likes-stored 6 :handed-over [:c1]})
  ;=> true
  (= (let [lww (requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
           replica (fn [a]
                     (lww {:actor a
                           :now (constantly 1000)
                           :collections {[:posts] :post/id}
                           :types {'[:posts ?_ :likes] :counter}}))
           likes (atom 0)
           out (atom [])
           held (atom [])
           at [:posts {:post/id 1} :likes]
           tree (fn [] {:posts [{:post/id 1 :likes @likes}]})
           srv (start {:registry (sync/registry {:replica (replica "server")
                                                 :source tree})
                       :send (fn [m] (swap! out conj m))
                       :accept (fn [{:keys [before after change-id]} cb]
                                 (swap! held conj
                                   [change-id
                                    (fn []
                                      (swap! likes +
                                        (- (path/get-path after at 0)
                                           (path/get-path before at 0)))
                                      (cb {:result :ok}))]))})
           sub-msg {:type :subscribe
                    :sub :s
                    :mode :replica
                    :scope []
                    :pattern '{:posts ?all}}
           _ (receive! srv sub-msg {:data tree})
           c0 (reduce sync/receive (sync/client {:replica (replica "c")}) @out)
           _ (reset! out [])
           [_ msg] (sync/change c0
                                :s
                                :c1
                                (update-in (sync/replica-data c0 :s) at inc))]
       (receive! srv msg)
       (detach! srv [:s])
       (expire! srv -1)
       (receive! srv sub-msg {:data tree})
       (receive! srv msg)
       (run! (fn [[_ f]] (f)) @held)
       {:likes-stored @likes :handed-over (mapv first @held)})
     {:likes-stored 1 :handed-over [:c1]})
  ;=> true
  (= (let [lww (requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
           replica (fn [a]
                     (lww {:actor a
                           :now (constantly 1000)
                           :collections {[:posts] :post/id}
                           :types {'[:posts ?_ :likes] :counter}}))
           likes (atom 0)
           out (atom [])
           asked (atom [])
           self (atom nil)
           at [:posts {:post/id 1} :likes]
           tree (fn [] {:posts [{:post/id 1 :likes @likes}]})
           srv (start {:registry (sync/registry {:replica (replica "server")
                                                 :source tree})
                       :send (fn [m] (swap! out conj m))
                       :accept (fn [{:keys [before after change-id]} cb]
                                 (when (= 1
                                          (count (swap! asked conj change-id)))
                                   (let [[s m] @self] (receive! s m)))
                                 (swap! likes +
                                   (- (path/get-path after at 0)
                                      (path/get-path before at 0)))
                                 (cb {:result :ok}))})
           _ (receive! srv
                       {:type :subscribe
                        :sub :s
                        :mode :replica
                        :scope []
                        :pattern '{:posts ?all}}
                       {:data tree})
           c0 (reduce sync/receive (sync/client {:replica (replica "c")}) @out)
           _ (reset! out [])
           [_ msg] (sync/change c0
                                :s
                                :c1
                                (update-in (sync/replica-data c0 :s) at inc))]
       (reset! self [srv msg])
       (receive! srv msg)
       {:likes-stored @likes
        :handed-over @asked
        :acked (boolean (some (fn [m] (= [:ack :c1] [(:type m) (:change-id m)]))
                              @out))})
     {:likes-stored 1 :handed-over [:c1] :acked true})
  ;=> true
)
