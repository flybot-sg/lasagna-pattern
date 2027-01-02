(ns sg.flybot.lasagna.sync.client-view
  "What a client holds of its subscriptions, as plain data: the view of each, how a server message changes it, which changes are pending, and which views are stale. Pure: it is given a client or a view, and answers a client, a view or a message. It knows no `Replica` or `ViewDelta`: where a delta is to be merged or patched, or a state digested, it is given a function that does it. Sending, waiting and storing are for its callers, see `sync.connection`.")

(defn- order-to-save
  "The change ids of `pending` in order, where a map of so many loses its
   order when it is written and read again: over 8. Else nil."
  {:examples {[nil] nil
              [{:c2 1 :c1 2}] nil
              [(apply array-map (range 16))] nil
              [(apply array-map (range 18))] [0 2 4 6 8 10 12 14 16]}}
  [pending]
  (when (< 8 (count pending)) (vec (keys pending))))

(defn- to-save
  "View `v` as it can be written and read again: with `:order` where its
   pending changes would lose theirs (see `order-to-save`)."
  {:examples {[nil] nil
              [{:version 1 :result 2}] {:version 1 :result 2}
              [{:pending {:c1 1}}] {:pending {:c1 1}}
              [{:pending (apply array-map (range 18))}]
                {:pending (apply array-map (range 18))
                 :order [0 2 4 6 8 10 12 14 16]}}}
  [v]
  (if-let [order (order-to-save (:pending v))]
    (assoc v :order order)
    v))

(defn view
  "The client's view of subscription `id`.

   - `:view` mode: `{:version :result}`
   - `:replica` mode: `{:mode :replica :version :state :pending :acked}`,
     where `:state` is the confirmed replica state and `:pending` the local
     changes not yet acked, `{change-id delta}`, iterated in the order they
     were made, however many there are. `:acked`, absent when empty,
     holds in the same form the changes that were acked before the server
     sent what they made, while a pending change that touches one of the
     same paths may be built on them. They are shown, but never sent again

   Plus `:error` when the last message was an error and `:stale? true` when
   a push did not match the version held, or a `:resumed` what the view
   holds (see `resumed-received`), and a `resync` is needed.

   Over 8 pending changes come with `:order`, their ids in the order they
   were made: a map of so many loses its order when it is saved as text and
   read again, and `restore` puts it back by that."
  [c id]
  (to-save (get-in c [:sg.flybot.lasagna.sync/views id])))

(defn- ordered
  "The map of `entries`, `[key value]` pairs with distinct keys, that is
   iterated in their order, however many there are. Taking a key out of it
   keeps the order of the others; adding one may not, see `made-after`."
  {:examples {[[[:c2 1] [:c1 2]]] {:c2 1 :c1 2} [[]] {}}}
  [entries]
  (apply array-map (mapcat identity entries)))

(defn- in-order
  "The entries of `pending` in the order of the change ids `order`. An id that
   is not pending is left out; a change that `order` does not name comes last."
  {:examples {[{:c1 1 :c2 2} [:c2 :c1]] [[:c2 2] [:c1 1]]
              [{:c1 1 :c2 2} [:c2 :gone]] [[:c2 2] [:c1 1]]
              [{} []] []
              [(into (hash-map) (map vec (partition 2 (range 18))))
               [0 2 4 6 8 10 12 14 16]]
                [[0 1] [2 3] [4 5] [6 7] [8 9] [10 11] [12 13] [14 15]
                 [16 17]]}}
  [pending order]
  (concat (keep (fn [id] (find pending id)) order)
          (remove (comp (set order) key) pending)))

(defn- from-saved
  "View `v`, as `to-save` answered it, as the client holds it: its pending
   changes in the order they were made, and no `:order` beside them."
  {:examples {[nil] nil
              [{:version 1 :result 2}] {:version 1 :result 2}
              [{:pending {:c1 1}}] {:pending {:c1 1}}
              [{:pending {:c1 1 :c2 2} :order [:c2 :c1]}] {:pending {:c2 2
                                                                     :c1 1}}}}
  [{:keys [pending order] :as v}]
  (if order
    (-> v
        (assoc :pending (ordered (in-order pending order)))
        (dissoc :order))
    v))

(defn restore
  "Put back a view of subscription `id` saved earlier (see `view`), e.g.
   from a `Store` after a restart. Its pending changes are again in the order
   they were made."
  [c id v]
  (assoc-in c [:sg.flybot.lasagna.sync/views id] (from-saved v)))

(defn forget
  "Drop the client's view of subscription `id`."
  [c id]
  (update c :sg.flybot.lasagna.sync/views dissoc id))

(defn stale
  "Ids of the subscriptions that need a `resync`."
  [c]
  (set (for [[id v] (:sg.flybot.lasagna.sync/views c) :when (:stale? v)] id)))

(defn merged-state
  "The confirmed state of `:replica` view `v` with its acked changes that are
   still kept, then its pending ones, merged on top. `merged` is a fn of
   `[state delta]` answering the state after merging `delta`."
  {:examples {[+ {:state 1 :pending {:c1 2 :c2 3}}] 6
              [+ {:state 1 :pending {}}] 1
              [+ {:state 1 :acked {:c1 5} :pending {:c2 1}}] 7
              [conj {:state [] :acked {:c1 :a} :pending {:c2 :b}}] [:a :b]
              [+ nil] nil}}
  [merged {:keys [state pending acked]}]
  (reduce merged (reduce merged state (vals acked)) (vals pending)))

(defn- made-after
  "The entries of `pending`, in order, with `delta` under `change-id` made
   after them. A change that is pending already keeps its place."
  {:examples {[{:c2 1} :c1 2] [[:c2 1] [:c1 2]]
              [{:c2 1 :c1 2} :c2 3] [[:c2 3] [:c1 2]]
              [nil :c1 2] [[:c1 2]]
              [(apply array-map (range 16)) 16 17] [[0 1] [2 3] [4 5] [6 7]
                                                    [8 9] [10 11] [12 13]
                                                    [14 15] [16 17]]}}
  [pending change-id delta]
  (if (contains? pending change-id)
    (seq (assoc pending change-id delta))
    (concat pending [[change-id delta]])))

(defn with-pending
  "Client `c` with local change `delta` of subscription `id` pending under
   `change-id`, after those made before it, and the message that tells the
   server of it. Returns `[client message]`."
  {:examples
     {[{:sg.flybot.lasagna.sync/views {:s {:state 1 :pending {}}}} :s :c1 2]
        [{:sg.flybot.lasagna.sync/views {:s {:state 1 :pending {:c1 2}}}}
         {:type :change :sub :s :change-id :c1 :delta 2}]}}
  [c id change-id delta]
  [(update-in c
              [:sg.flybot.lasagna.sync/views id :pending]
              (fn [pending] (ordered (made-after pending change-id delta))))
   {:type :change :sub id :change-id change-id :delta delta}])

(defn snapshot-received
  "Client `c` after a `:snapshot`, which takes the place of the view held;
   changes still pending are kept. `initial` is a fn of a replica delta
   answering the state it makes of an empty one."
  {:examples {[identity {:sg.flybot.lasagna.sync/views {}}
               {:type :snapshot :sub :s :version 1 :result {:a 1}}]
                {:sg.flybot.lasagna.sync/views {:s {:version 1 :result {:a 1}}}}
              [identity
               {:sg.flybot.lasagna.sync/views {:s {:mode :replica
                                                   :version 1
                                                   :state 1
                                                   :pending {:c1 5}
                                                   :stale? true}}}
               {:type :snapshot :sub :s :mode :replica :version 2 :delta 7}]
                {:sg.flybot.lasagna.sync/views
                   {:s {:mode :replica :version 2 :state 7 :pending {:c1 5}}}}
              [identity
               {:sg.flybot.lasagna.sync/views {:s {:mode :replica
                                                   :version 1
                                                   :state 0
                                                   :acked {:c1 5}
                                                   :pending {:c2 1}}}}
               {:type :snapshot :sub :s :mode :replica :version 2 :delta 5}]
                {:sg.flybot.lasagna.sync/views
                   {:s {:mode :replica :version 2 :state 5 :pending {:c2 1}}}}}}
  [initial c {:keys [sub] :as msg}]
  (assoc-in c
    [:sg.flybot.lasagna.sync/views sub]
    (if (= :replica (:mode msg))
      {:mode :replica
       :version (:version msg)
       :state (initial (:delta msg))
       :pending (or (:pending (view c sub)) {})}
      (select-keys msg [:version :result]))))

(defn push-received
  "Client `c` after a `:push`. It applies only to the exact version it was
   computed from; otherwise the view is marked stale and keeps what it has.
   One that applies says what is there, so acked changes are kept no longer.
   `merged` is a fn of `[state delta]` for a `:replica` view, `patched` one of
   `[result delta]` for a `:view` one."
  {:examples
     {[{:patched +} {:sg.flybot.lasagna.sync/views {:s {:version 1 :result 1}}}
       {:type :push :sub :s :base 1 :version 2 :delta 2}]
        {:sg.flybot.lasagna.sync/views {:s {:version 2 :result 3}}}
      [{:merged +}
       {:sg.flybot.lasagna.sync/views {:s {:mode :replica
                                           :version 1
                                           :state 1
                                           :pending {}
                                           :error {:type :x}}}}
       {:type :push :sub :s :base 1 :version 2 :delta 2}]
        {:sg.flybot.lasagna.sync/views
           {:s {:mode :replica :version 2 :state 3 :pending {}}}}
      [{:merged +}
       {:sg.flybot.lasagna.sync/views {:s {:mode :replica
                                           :version 1
                                           :state 1
                                           :acked {:c1 5}
                                           :pending {:c2 1}}}}
       {:type :push :sub :s :base 1 :version 2 :delta 5}]
        {:sg.flybot.lasagna.sync/views
           {:s {:mode :replica :version 2 :state 6 :pending {:c2 1}}}}
      [{:merged +}
       {:sg.flybot.lasagna.sync/views {:s {:mode :replica
                                           :version 1
                                           :state 1
                                           :acked {:c1 5}
                                           :pending {:c2 1}}}}
       {:type :push :sub :s :base 3 :version 4 :delta 5}]
        {:sg.flybot.lasagna.sync/views {:s {:mode :replica
                                            :version 1
                                            :state 1
                                            :acked {:c1 5}
                                            :pending {:c2 1}
                                            :stale? true}}}
      [{:patched +} {:sg.flybot.lasagna.sync/views {:s {:version 1 :result 1}}}
       {:type :push :sub :s :base 5 :version 6 :delta 2}]
        {:sg.flybot.lasagna.sync/views
           {:s {:version 1 :result 1 :stale? true}}}}}
  [{:keys [merged patched]} c {:keys [sub] :as msg}]
  (let [{:keys [version stale?] :as v} (view c sub)]
    (cond
      (not (and (some? version) (not stale?) (= version (:base msg))))
        (assoc-in c [:sg.flybot.lasagna.sync/views sub :stale?] true)
      (= :replica (:mode v))
        (-> c
            (update-in [:sg.flybot.lasagna.sync/views sub] dissoc :error :acked)
            (assoc-in [:sg.flybot.lasagna.sync/views sub :version]
                      (:version msg))
            (update-in [:sg.flybot.lasagna.sync/views sub :state]
                       merged
                       (:delta msg)))
      :else (assoc-in c
              [:sg.flybot.lasagna.sync/views sub]
              {:version (:version msg)
               :result (patched (:result v) (:delta msg))}))))

(defn- up-to-date?
  "Whether view `v` is what the `:resumed` message `msg` says is current. A
   `:view` is when it holds the very `:version` that `msg` names. A
   `:replica` is when the digest of its state is the `:digest` of `msg`, or
   `msg` has none; its version does not matter, as its deltas merge in any
   order. `digested` is a fn of a replica state answering its digest."
  {:examples
     {[count {:version 4 :result 3} {:type :resumed :version 4}] true
      [count {:version 4 :result 3 :stale? true} {:type :resumed :version 4}]
        true
      [count {:version 1 :result 0 :stale? true} {:type :resumed :version 4}]
        false
      [count {:version 1 :result 0} {:type :resumed :version 4}] false
      [count {:version 5 :result 4} {:type :resumed :version 4}] false
      [count {:error {:type :match-failure}} {:type :resumed :version 4}] false
      [count {:mode :replica :version 1 :state [1 2]}
       {:type :resumed :version 4 :digest 2}]
        true
      [count {:mode :replica :version 4 :state [1 2]}
       {:type :resumed :version 4 :digest 3}]
        false
      [count {:mode :replica :version 1 :state [1 2]}
       {:type :resumed :version 4}]
        true}}
  [digested v msg]
  (if (= :replica (:mode v))
    (or (not (contains? msg :digest)) (= (:digest msg) (digested (:state v))))
    (= (:version v) (:version msg))))

(defn resumed-received
  "Client `c` after `:resumed`. Where the view is up to date (see
   `up-to-date?`), it is stale no longer, and acked changes are kept no
   longer. Otherwise it is marked stale and keeps what it has, as it needs a
   resync: a `:view` at any other version than the one the message names,
   e.g. one that refused the replayed pushes, or a replica that differs from
   what a snapshot would give now, e.g. holding what its tree no longer
   shows. `digested` is a fn of a replica state answering the digest of its
   data."
  {:examples
     {[count
       {:sg.flybot.lasagna.sync/views
          {:s {:mode :replica :state [1 2] :stale? true}}}
       {:type :resumed :sub :s :digest 2}]
        {:sg.flybot.lasagna.sync/views {:s {:mode :replica :state [1 2]}}}
      [count {:sg.flybot.lasagna.sync/views {:s {:mode :replica :state [1 2]}}}
       {:type :resumed :sub :s :digest 3}]
        {:sg.flybot.lasagna.sync/views
           {:s {:mode :replica :state [1 2] :stale? true}}}
      [count
       {:sg.flybot.lasagna.sync/views
          {:s {:mode :replica :state [1 2] :acked {:c1 5} :pending {:c2 1}}}}
       {:type :resumed :sub :s :digest 2}]
        {:sg.flybot.lasagna.sync/views
           {:s {:mode :replica :state [1 2] :pending {:c2 1}}}}
      [count
       {:sg.flybot.lasagna.sync/views
          {:s {:mode :replica :state [1 2] :acked {:c1 5} :pending {:c2 1}}}}
       {:type :resumed :sub :s :digest 3}]
        {:sg.flybot.lasagna.sync/views {:s {:mode :replica
                                            :state [1 2]
                                            :acked {:c1 5}
                                            :pending {:c2 1}
                                            :stale? true}}}
      [count {:sg.flybot.lasagna.sync/views {}} {:type :resumed :sub :s}]
        {:sg.flybot.lasagna.sync/views {}}}}
  [digested c {:keys [sub] :as msg}]
  (let [v (view c sub)]
    (cond
      (nil? v) c
      (up-to-date? digested v msg)
        (update-in c [:sg.flybot.lasagna.sync/views sub] dissoc :stale? :acked)
      :else (assoc-in c [:sg.flybot.lasagna.sync/views sub :stale?] true))))

(defn settled
  "Client `c` after an `:ack` or `:reject`: the change it names is no longer
   pending. For a subscription the client does not hold, nothing changes."
  {:examples {[{:sg.flybot.lasagna.sync/views {:s {:pending {:c1 1 :c2 2}}}}
               {:type :ack :sub :s :change-id :c1}]
                {:sg.flybot.lasagna.sync/views {:s {:pending {:c2 2}}}}
              [{:sg.flybot.lasagna.sync/views {}}
               {:type :reject :sub :s :change-id :c1}]
                {:sg.flybot.lasagna.sync/views {}}}}
  [c {:keys [sub change-id]}]
  (if (view c sub)
    (update-in c [:sg.flybot.lasagna.sync/views sub :pending] dissoc change-id)
    c))

(defn- built-on
  "View `v` keeping of its `:acked` changes only those that a pending change
   may be built on: that share a path with one. `touched` is a fn of a delta
   answering the set of paths it touches."
  {:examples {[identity {:pending {:c2 #{:a}} :acked {:c1 #{:a} :c0 #{:b}}}]
                {:pending {:c2 #{:a}} :acked {:c1 #{:a}}}
              [identity {:pending {} :acked {:c1 #{:a}}}] {:pending {}}
              [identity {:pending {:c2 #{:a}}}] {:pending {:c2 #{:a}}}}}
  [touched {:keys [pending acked] :as v}]
  (let [live (into #{} (mapcat touched) (vals pending))
        kept
          (into {} (filter (fn [[_ delta]] (some live (touched delta)))) acked)]
    (if (seq kept) (assoc v :acked kept) (dissoc v :acked))))

(defn- answered
  "Client `c` after an `:ack` or `:reject`: the change it names is no longer
   pending (see `settled`). A rejected one is dropped. An acked one is still
   shown while a pending change may be built on it (see `built-on`): the
   answer may come before what the change made. For a change that is not
   pending, nothing else changes."
  {:examples
     {[identity
       {:sg.flybot.lasagna.sync/views {:s {:pending {:c1 #{:a} :c2 #{:a :b}}}}}
       {:type :ack :sub :s :change-id :c1}]
        {:sg.flybot.lasagna.sync/views {:s {:pending {:c2 #{:a :b}}
                                            :acked {:c1 #{:a}}}}}
      [identity
       {:sg.flybot.lasagna.sync/views {:s {:pending {:c1 #{:a} :c2 #{:a :b}}}}}
       {:type :reject :sub :s :change-id :c1}]
        {:sg.flybot.lasagna.sync/views {:s {:pending {:c2 #{:a :b}}}}}
      [identity
       {:sg.flybot.lasagna.sync/views {:s {:pending {:c2 #{:a}}
                                           :acked {:c1 #{:a}}}}}
       {:type :reject :sub :s :change-id :c2}]
        {:sg.flybot.lasagna.sync/views {:s {:pending {}}}}
      [identity {:sg.flybot.lasagna.sync/views {}}
       {:type :ack :sub :s :change-id :c1}]
        {:sg.flybot.lasagna.sync/views {}}}}
  [touched c {:keys [type sub change-id] :as msg}]
  (let [delta (get-in (view c sub) [:pending change-id])
        c (settled c msg)]
    (if (nil? delta)
      c
      (update-in c
                 [:sg.flybot.lasagna.sync/views sub]
                 (fn [v]
                   (built-on touched
                             (cond-> v
                               (= :ack type) (assoc-in [:acked change-id]
                                               delta))))))))

(defn received
  "Client `c` after server message `msg`; one of an unknown type changes
   nothing. What depends on the kind of delta is given as functions:
   `:initial` (see `snapshot-received`), `:merged` and `:patched` (see
   `push-received`), `:digested` (see `resumed-received`) and `:touched`, of
   a replica delta, answering the set of paths it touches (see `answered`)."
  {:examples {[{} {:sg.flybot.lasagna.sync/views {:s {:version 1 :result 1}}}
               {:type :error :sub :s :error {:type :match-failure}}]
                {:sg.flybot.lasagna.sync/views
                   {:s {:version 1 :result 1 :error {:type :match-failure}}}}
              [{:touched identity}
               {:sg.flybot.lasagna.sync/views {:s {:pending {:c1 #{:a}
                                                             :c2 #{:a}}}}}
               {:type :ack :sub :s :change-id :c1}]
                {:sg.flybot.lasagna.sync/views {:s {:pending {:c2 #{:a}}
                                                    :acked {:c1 #{:a}}}}}
              [{} {:sg.flybot.lasagna.sync/views {}} {:type :bogus :sub :s}]
                {:sg.flybot.lasagna.sync/views {}}}}
  [{:keys [initial digested touched] :as fns} c {:keys [type sub] :as msg}]
  (case type
    :snapshot (snapshot-received initial c msg)
    :push (push-received fns c msg)
    :resumed (resumed-received digested c msg)
    (:ack :reject) (answered touched c msg)
    :error (assoc-in c [:sg.flybot.lasagna.sync/views sub :error] (:error msg))
    c))
