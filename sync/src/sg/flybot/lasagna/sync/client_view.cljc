(ns sg.flybot.lasagna.sync.client-view
  "What a client holds of its subscriptions, as plain data: the view of each, how a server message changes it, which changes are pending, and which views are stale. Pure: it is given a client or a view, and answers a client, a view or a message. It knows no `Replica` or `ViewDelta`: where a delta is to be merged or patched, or a state digested, it is given a function that does it. Sending, waiting and storing are for its callers, see `sync.connection`.")

(defn view
  "The client's view of subscription `id`.

   - `:view` mode: `{:version :result}`
   - `:replica` mode: `{:mode :replica :version :state :pending}`, where
     `:state` is the confirmed replica state and `:pending` the local
     changes not yet acked, `{change-id delta}`

   Plus `:error` when the last message was an error and `:stale? true` when
   a push did not match the version held and a `resync` is needed."
  [c id]
  (get-in c [:sg.flybot.lasagna.sync/views id]))

(defn restore
  "Put back a view of subscription `id` saved earlier (see `view`), e.g.
   from a `Store` after a restart."
  [c id v]
  (assoc-in c [:sg.flybot.lasagna.sync/views id] v))

(defn forget
  "Drop the client's view of subscription `id`."
  [c id]
  (update c :sg.flybot.lasagna.sync/views dissoc id))

(defn stale
  "Ids of the subscriptions that need a `resync`."
  [c]
  (set (for [[id v] (:sg.flybot.lasagna.sync/views c) :when (:stale? v)] id)))

(defn merged-state
  "The confirmed state of `:replica` view `v` with its pending changes merged
   on top. `merged` is a fn of `[state delta]` answering the state after
   merging `delta`."
  {:examples {[+ {:state 1 :pending {:c1 2 :c2 3}}] 6
              [+ {:state 1 :pending {}}] 1
              [+ nil] nil}}
  [merged {:keys [state pending]}]
  (reduce merged state (vals pending)))

(defn with-pending
  "Client `c` with local change `delta` of subscription `id` pending under
   `change-id`, and the message that tells the server of it. Returns `[client
   message]`."
  {:examples
     {[{:sg.flybot.lasagna.sync/views {:s {:state 1 :pending {}}}} :s :c1 2]
        [{:sg.flybot.lasagna.sync/views {:s {:state 1 :pending {:c1 2}}}}
         {:type :change :sub :s :change-id :c1 :delta 2}]}}
  [c id change-id delta]
  [(assoc-in c [:sg.flybot.lasagna.sync/views id :pending change-id] delta)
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
                   {:s {:mode :replica :version 2 :state 7 :pending {:c1 5}}}}}}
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
      [{:patched +} {:sg.flybot.lasagna.sync/views {:s {:version 1 :result 1}}}
       {:type :push :sub :s :base 5 :version 6 :delta 2}]
        {:sg.flybot.lasagna.sync/views
           {:s {:version 1 :result 1 :stale? true}}}}}
  [{:keys [merged patched]} c {:keys [sub] :as msg}]
  (let [{:keys [version stale?] :as v} (view c sub)]
    (cond (not (and (some? version) (not stale?) (= version (:base msg))))
            (assoc-in c [:sg.flybot.lasagna.sync/views sub :stale?] true)
          (= :replica (:mode v))
            (-> c
                (update-in [:sg.flybot.lasagna.sync/views sub] dissoc :error)
                (assoc-in [:sg.flybot.lasagna.sync/views sub :version]
                          (:version msg))
                (update-in [:sg.flybot.lasagna.sync/views sub :state]
                           merged
                           (:delta msg)))
          :else (assoc-in c
                  [:sg.flybot.lasagna.sync/views sub]
                  {:version (:version msg)
                   :result (patched (:result v) (:delta msg))}))))

(defn resumed-received
  "Client `c` after `:resumed`: the view is up to date, unless it is a replica
   that differs from what a snapshot would give now, e.g. holding what its
   tree no longer shows, which needs a resync. `digested` is a fn of a replica
   state answering the digest of its data."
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
      [count {:sg.flybot.lasagna.sync/views {}} {:type :resumed :sub :s}]
        {:sg.flybot.lasagna.sync/views {}}}}
  [digested c {:keys [sub] :as msg}]
  (let [v (view c sub)]
    (cond (nil? v) c
          (and (= :replica (:mode v))
               (contains? msg :digest)
               (not= (:digest msg) (digested (:state v))))
            (assoc-in c [:sg.flybot.lasagna.sync/views sub :stale?] true)
          :else
            (update-in c [:sg.flybot.lasagna.sync/views sub] dissoc :stale?))))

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

(defn received
  "Client `c` after server message `msg`; one of an unknown type changes
   nothing. What depends on the kind of delta is given as functions:
   `:initial` (see `snapshot-received`), `:merged` and `:patched` (see
   `push-received`) and `:digested` (see `resumed-received`)."
  {:examples {[{} {:sg.flybot.lasagna.sync/views {:s {:version 1 :result 1}}}
               {:type :error :sub :s :error {:type :match-failure}}]
                {:sg.flybot.lasagna.sync/views
                   {:s {:version 1 :result 1 :error {:type :match-failure}}}}
              [{} {:sg.flybot.lasagna.sync/views {}} {:type :bogus :sub :s}]
                {:sg.flybot.lasagna.sync/views {}}}}
  [{:keys [initial digested] :as fns} c {:keys [type sub] :as msg}]
  (case type
    :snapshot (snapshot-received initial c msg)
    :push (push-received fns c msg)
    :resumed (resumed-received digested c msg)
    (:ack :reject) (settled c msg)
    :error (assoc-in c [:sg.flybot.lasagna.sync/views sub :error] (:error msg))
    c))
