(ns sg.flybot.lasagna.sync
  "Keep the result of a pattern up to date somewhere else as the underlying
   data changes.

   Built on `sg.flybot.lasagna.pattern` and following its design: data in, data out,
   no I/O. Sync never changes the user's source data; the user owns mutations
   and storage and tells sync when something changed.

   ## Pieces

   - `run`                      — run a pattern, result as plain data
   - `ViewDelta`                — diff/patch/combine results; `replace-delta`
                                  is the default, editscript is in
                                  `sg.flybot.lasagna.sync.editscript`
   - `reads` / `affected?`      — what a pattern depends on, and whether a
                                  change can affect it
   - `registry` and friends     — server side of `:view` subscriptions; pure,
                                  every call returns `[registry messages]`;
                                  `handle` applies a client message
   - `Replica`                  — mergeable entity state; LWW default in
                                  `sg.flybot.lasagna.sync.lww`
   - `client` / `receive`       — client side of `:view` subscriptions; pure.
                                  `sg.flybot.lasagna.sync.connection` wraps it
                                  in an async, callback API

   ## Example

   ```clojure
   (def db (atom {:posts [{:id 1 :title \"Hello\"}]}))

   ;; server
   (let [[reg msgs] (subscribe (registry) :s1 {:pattern '{:posts ?posts}
                                               :data    #(deref db)})]
     ;; send msgs to the client, keep reg
     )

   ;; the user changes the data, then tells sync
   (swap! db update :posts conj {:id 2 :title \"World\"})
   (notify reg)   ;=> [reg' [{:type :push :sub :s1 :base 1 :version 2 :delta ...}]]

   ;; client
   (reduce receive (client) msgs)
   ```

   Messages are data, and sending them is the caller's job."
  (:require [sg.flybot.lasagna.sync.evaluation :as evaluation]
            [sg.flybot.lasagna.sync.path :as path]
            [sg.flybot.lasagna.sync.value :as value]
            [sg.flybot.lasagna.sync.visibility :as visibility]
            [sg.flybot.lasagna.sync.message :as message]
            [sg.flybot.lasagna.sync.subscription :as subscription]
            [sg.flybot.lasagna.sync.client-view :as client-view]
            sg.flybot.lasagna.sync.delivery
            sg.flybot.lasagna.sync.proposal
            sg.flybot.lasagna.sync.replication
            sg.flybot.lasagna.sync.result
            sg.flybot.lasagna.sync.resumption))

(declare notify*)

;;=============================================================================
;; View deltas
;;=============================================================================

(defprotocol ViewDelta
  "Turns one pattern result into another. Deltas must be plain data so they
   can be sent over the wire."
  (-diff [d old new]
    "Return a delta that turns `old` into `new`.")
  (-patch [d old delta]
    "Apply `delta` to `old`, the exact value it was computed from.")
  (-combine [d delta1 delta2]
    "Return one delta equivalent to applying `delta1` then `delta2`."))

(def replace-delta
  "Default `ViewDelta`: a delta is `{:replace new-value}`. No dependencies,
   always correct, and larger than an edit script for small changes."
  (reify ViewDelta
    (-diff [_ _ new] {:replace new})
    (-patch [_ _ delta] (:replace delta))
    (-combine [_ _ delta2] delta2)))

(defn patch
  "Apply `delta` to `old` with `ViewDelta` `d`. A nil delta changes nothing."
  [d old delta]
  (if (nil? delta)
    old
    (-patch d old delta)))

(defn combine
  "One delta equivalent to applying `delta1` then `delta2`. Nil deltas are
   skipped."
  [d delta1 delta2]
  (cond
    (nil? delta1) delta2
    (nil? delta2) delta1
    :else (-combine d delta1 delta2)))

^:rct/test
(comment
  (diff replace-delta {:a 1} {:a 1}) ;=> nil
  (diff replace-delta {:a 1} {:a 2}) ;=> {:replace {:a 2}}
  (patch replace-delta {:a 1} {:replace {:a 2}}) ;=> {:a 2}
  (patch replace-delta {:a 1} nil) ;=> {:a 1}
  (combine replace-delta {:replace 1} {:replace 2}) ;=> {:replace 2}
  (combine replace-delta nil {:replace 2}) ;=> {:replace 2}
  )

;;=============================================================================
;; Replicas
;;=============================================================================
(defprotocol Replica
  "Entity state that merges. The entity model, the merge rules and the
   shape of state and deltas belong to the implementation; sync only moves
   deltas around. State and deltas must be plain data. The default is
   `sg.flybot.lasagna.sync.lww/replica`."
  (empty-state [r]
    "Initial state.")
  (merge-delta [r state delta]
    "State after merging `delta`. Must be idempotent, commutative and
     associative, so duplicates and reordering are harmless.")
  (local-delta [r state after]
               [r state after paths]
    "Delta for a local edit: the user turned `(as-data r state)` into
     `after`, however they liked. With `paths`, `after` is known to differ
     only at those paths, so only they need comparing; an implementation
     may ignore the hint and compare everything.

     `state` may hold earlier changes that are still pending. The delta
     must hold this edit alone and nothing of theirs: one of them may be
     refused, and this one may be merged into a state rebuilt from the
     source.")
  (as-data [r state]
    "Data that patterns run against. Plain data, or a map whose parts are
     computed when read.")
  (delta-paths [r delta]
    "Paths in `as-data` that `delta` touches. Empty for a delta that
     changes nothing.")
  (slice [r state paths]
    "A delta holding the part of `state` that overlaps `paths` (see
     `overlap?`), e.g. a subscriber's read-set.")
  (restrict [r delta shown seen]
    "What of `delta` one subscriber may receive. `shown` is a fn of
     `[path not-found]` giving the plain value the subscriber's own tree
     shows there (see `shown-by`); whatever the tree hides never reaches
     the subscriber. `seen` is what this implementation returned for the
     same subscriber last time (nil at first), e.g. the entities it was
     sent, so that it can hold back removals of what the subscriber never
     received. Returns `[delta seen]`.")
  (validate [r delta]
    "Check a delta a client sent: its shape, and that it only addresses
     what a client may change. Returns `{:error {:type :message}}`, or
     `{:actor a}` with the actor it comes from."))

;;=============================================================================
;; History and storage
;;=============================================================================

(defprotocol History
  "Recent pushes of one subscription, so that a client reconnecting with
   the version it holds can catch up without a snapshot. Values are
   immutable: `record` returns a new history."
  (record [h push]
    "History after recording `push`, a `:push` message with `:base` and
     `:version`.")
  (since [h version]
    "The pushes after `version`, oldest first, forming an unbroken chain;
     nil when the history does not reach back that far."))

(defn- kept-pushes
  "The last `limit` of `pushes` (a vector) followed by `push`. Once it trims,
   the answer is a vector of its own: a `subvec`, or `vec` of one, would keep
   every trimmed push reachable."
  {:examples {[[] 1 2] [1]
              [[1] 2 2] [1 2]
              [[1 2] 3 2] [2 3]
              [[1 2 3 4] 5 2] [4 5]
              [[] 1 0] []}}
  [pushes push limit]
  (let [pushes (conj pushes push)
        excess (- (count pushes) limit)]
    (if (pos? excess) (into [] (subvec pushes excess)) pushes)))

(defrecord MemoryHistory [limit pushes]
  History
    (record [h push] (assoc h :pushes (kept-pushes pushes push limit)))
    (since [_ version]
      (let [tail (vec (drop-while #(not= version (:base %)) pushes))]
        (when (and (seq tail)
                   (every?
                     true?
                     (map #(= (:version %1) (:base %2)) tail (rest tail))))
          tail))))

(defn memory-history
  "An in-memory `History` keeping the last `:limit` pushes (default 100) and
   nothing else: a push that `record` trims is no longer held, so memory is
   bounded by the limit however many pushes are recorded."
  ([] (memory-history {}))
  ([{:keys [limit] :or {limit 100}}] (->MemoryHistory limit [])))

^:rct/test
(comment
  (def h (reduce record (memory-history {:limit 3})
                 (for [v (range 1 6)] {:type :push :base v :version (inc v)})))
  (map :version (since h 3)) ;=> [4 5 6]
  (map :version (since h 5)) ;=> [6]
  ;; too old: trimmed away
  (since h 1) ;=> nil
  ;; a gap (a snapshot in between) breaks the chain
  (since (record h {:type :push :base 9 :version 10}) 4) ;=> nil
  )

^:rct/test
(comment
  (= (let [held (fn [h]
                  (let [o (java.io.ByteArrayOutputStream.)]
                    (with-open [s (java.io.ObjectOutputStream. o)]
                      (.writeObject s h))
                    (vec (sort (distinct
                                 (map (fn [m] (Long/parseLong (second m)))
                                   (re-seq #"mark-([0-9]+);"
                                           (.toString o "ISO-8859-1"))))))))
           h (reduce (fn [h v]
                       (record h
                               {:type :push
                                :base v
                                :version (inc v)
                                :delta (str "mark-" v ";")}))
               (memory-history)
               (range 350))]
       {:listed (count (:pushes h)) :still-held-in-memory (count (held h))})
     {:listed 100 :still-held-in-memory 100})
  ;=> true
  (= (let [held (fn [h]
                  (let [o (java.io.ByteArrayOutputStream.)]
                    (with-open [s (java.io.ObjectOutputStream. o)]
                      (.writeObject s h))
                    (vec (sort (distinct
                                 (map (fn [m] (Long/parseLong (second m)))
                                   (re-seq #"mark-([0-9]+);"
                                           (.toString o "ISO-8859-1"))))))))
           h (reduce (fn [h v]
                       (record h
                               {:type :push
                                :base v
                                :version (inc v)
                                :delta (str "mark-" v ";")}))
               (memory-history {:limit 1})
               (range 1 7))]
       {:listed (mapv :base (:pushes h)) :still-held-in-memory (held h)})
     {:listed [6] :still-held-in-memory [6]})
  ;=> true
  (= (let [held (fn [h]
                  (let [o (java.io.ByteArrayOutputStream.)]
                    (with-open [s (java.io.ObjectOutputStream. o)]
                      (.writeObject s h))
                    (vec (sort (distinct
                                 (map (fn [m] (Long/parseLong (second m)))
                                   (re-seq #"mark-([0-9]+);"
                                           (.toString o "ISO-8859-1"))))))))
           h (reduce (fn [h v]
                       (record h
                               {:type :push
                                :base v
                                :version (inc v)
                                :delta (str "mark-" v ";")}))
               (memory-history {:limit 3})
               (range 1 7))]
       {:listed (mapv :base (:pushes h)) :still-held-in-memory (held h)})
     {:listed [4 5 6] :still-held-in-memory [4 5 6]})
  ;=> true
)

(defprotocol Store
  "Async key-value storage for a client's subscriptions, so they survive a
   restart. Every operation calls `cb` once with `{:result ...}` or
   `{:error ...}`. Values are plain data. Implementations are in
   `sg.flybot.lasagna.sync.store`."
  (load-item [s k cb]
    "`{:result value}`, or `{:result nil}` when there is none.")
  (save-item [s k v cb]
    "Store `v` under `k`; `{:result k}`.")
  (remove-item [s k cb]
    "Remove `k`; `{:result k}`.")
  (item-keys [s cb]
    "`{:result #{keys}}`."))

;;=============================================================================
;; Server: subscription registry
;;=============================================================================
(defn registry
  "An empty subscription registry. A plain value; every operation returns
   `[registry messages]` and sending the messages is the caller's job.

   Options (apply to every subscription):
   - `:delta`   — `ViewDelta` implementation (default `replace-delta`)
   - `:history` — an empty `History`, e.g. `(memory-history)`, copied for
                  each subscription; lets a reconnecting client catch up
                  (default none: reconnecting means a snapshot)
   - the options of `run`. A `:schema` trims what a `:view` subscription is
     sent. A `:replica` one is sent what its own tree shows, so leave hidden
     fields out of that tree.

   For `:replica` subscriptions:
   - `:replica` — the server's `Replica`, e.g. `(lww/replica {:actor
                  \"server\" :collections ...})`. It holds the canonical
                  state that every subscriber's replica merges with.
   - `:source`  — the canonical data tree that scopes are relative to,
                  without role restrictions (or a no-arg fn returning it),
                  e.g. `{:posts posts}` for role trees `{:member {:posts
                  member-posts}}`. Sync reads it to learn about changes;
                  it never writes to it. A path it cannot be read at, e.g.
                  because its database failed or a collection refuses the
                  query, is left as it is in the canonical state and read
                  again at the next `notify`, `commit`, subscribe or
                  resync, or `(notify reg {:changes []})` (see `unread?`).
                  The paths other subscriptions read that overlap it are
                  then read too, each on its own, to tell an outage from a
                  query that is refused. Until it can be read, the
                  subscriptions that read that very path, or need it for
                  what they read, get `:unavailable` instead of snapshots,
                  and their changes are answered `:unavailable`. Others go
                  on: a query that is refused does not stop those that read
                  the whole collection or another entity of it.
                  A path no subscription reads any more is dropped.
                  Sync cannot tell a failure that passes from one that
                  does not: a path that always fails keeps its readers
                  unavailable, and is reported each time it is read
                  (`:on-unavailable`) (see #52).
   - `:check`   — optional fn of an incoming delta, returning nil or an
                  error `{:type :message}`, e.g. a clock-drift check
   - `:handlers` — `sync.edn` handlers for values EDN has no syntax for,
                  the same as the transport's; resume digests use them

   - `:on-unavailable` — fn of `[exception context]`, called when a data
                  tree throws while sync reads it, or a pattern while it
                  runs, e.g. to log it: the client is not told what was
                  thrown (default: a warning on stderr). `context` is `{:sub id}`, the subscription being
                  served (its tree, or the source read for it), or
                  `{:source paths}`. May be called more than once for one
                  failure, e.g. when the registry is updated in a `swap!`
                  that retries."
  ([] (registry {}))
  ([opts]
   (let [opts (merge {:delta replace-delta
                      :on-unavailable evaluation/report-unavailable}
                     opts)]
     (cond-> {::opts opts ::subs {}}
       (:replica opts) (assoc ::canonical (empty-state (:replica opts)))))))

(defprotocol SourceReplica
  "What a `Replica` may also implement, to tell what the server only reads
   from its source from an edit. The default `Replica` does; for one that
   does not, what is read is a `local-delta`."
  (source-delta [r state after paths known?]
    "Delta for what the source has: it turned `(as-data r state)` into
     `after`, which differs only at `paths`. `known?`, a fn of a path in
     `as-data`, is true where the source was read before into `state`, also
     by a query that found nothing or something else then, and above a part
     that was read before and is another now. What differs there was changed
     since, and is an edit made now, as for `local-delta`. A value found
     anywhere else is only read, e.g. on the first read after a start: it
     must lose to any edit a client made of it, whenever that was. Where
     `state` itself shows that the source changed, e.g. it holds another
     value there, that is an edit too.")
  (narrowed [r state paths]
    "A delta with what `state` has at or below `paths`, stored at or below
     them: as `slice`, but of a value stored whole above a path only its
     part there, under the stamp of the whole. So a state that holds only
     `paths` can start from one that holds more: what was only read still
     loses to any edit there, and what was changed is as late as it was."))

(defn- replica-fns
  "What `sync.canonical` and `sync.delivery` need of `replica`, as the
   functions they are given. `:edit` is for what was changed, `:read` for
   what the source has, `:narrowed` for what a state of its own starts from
   (see `SourceReplica`; nil for a replica that is none)."
  [replica]
  (let [source? (satisfies? SourceReplica replica)]
    {:initial (fn [] (empty-state replica))
     :merged (fn [state delta] (merge-delta replica state delta))
     :edit (fn
             ([state after] (local-delta replica state after))
             ([state after paths] (local-delta replica state after paths)))
     :read (if source?
             (fn [state after paths known?]
               (source-delta replica state after paths known?))
             (fn [state after paths _] (local-delta replica state after paths)))
     :narrowed (if source?
                 (fn [state paths] (narrowed replica state paths))
                 (fn [_ _] nil))
     :data (fn [state] (as-data replica state))
     :touched (fn [delta] (delta-paths replica delta))
     :part (fn [state paths] (slice replica state paths))
     :restricted (fn [delta shown seen] (restrict replica delta shown seen))}))

^:rct/test
(comment
  (= (let [t (atom 1000)
           rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {} :now (fn [] @t)}))
           plain (fn [d] (evaluation/plain identity d))
           src (fn [] {:settings {:ui {:theme :light :size 1} :lang :en}})
           start (fn []
                   (subscribe
                     (registry {:replica (rep "server") :source src})
                     :s
                     {:pattern '{:settings ?s} :mode :replica :data src}))
           [_ m1] (start)
           c0 (reduce receive (client {:replica (rep "c")}) m1)
           _ (reset! t 2000)
           [c1 msg] (change
                      c0
                      :s
                      :ch1
                      (assoc-in (replica-data c0 :s) [:settings :ui] :off))
           _ (reset! t 3000)
           [r2 m2] (start)
           c2 (reduce receive c1 m2)
           {:keys [proposal error]} (propose r2 :s msg)]
       {:client-shows (plain (replica-data c2 :s))
        :alters-something (boolean (seq (:paths proposal)))
        :server-would-hold (plain (:after proposal))
        :error error})
     {:client-shows {:settings {:ui :off :lang :en}}
      :alters-something true
      :server-would-hold {:settings {:ui :off :lang :en}}
      :error nil})
  ;=> true
  (= (let [t (atom 1000)
           rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {[:posts] :post/id} :now (fn [] @t)}))
           posts (fn [d] (vec (:posts (evaluation/plain identity d))))
           db (atom [{:post/id 1 :title :old}])
           src (fn [] {:posts @db})
           [r1 m1] (subscribe
                     (registry {:replica (rep "server") :source src})
                     :s
                     {:pattern '{:posts ?all} :mode :replica :data src})
           c0 (reduce receive (client {:replica (rep "c")}) m1)
           _ (reset! t 2000)
           [c1 msg] (change c0
                            :s
                            :ch1
                            (assoc-in (replica-data c0 :s)
                              [:posts {:post/id 1} :note]
                              :mine))
           _ (reset! t 3000)
           _ (reset! db [{:post/id 1 :title :old :note :theirs}])
           [r2 m2] (notify r1)
           c2 (reduce receive c1 m2)
           {:keys [proposal]} (propose r2 :s msg)]
       {:client-shows (posts (replica-data c2 :s))
        :altered-paths (vec (:paths proposal))
        :server-would-hold (posts (:after proposal))})
     {:client-shows [{:post/id 1 :title :old :note :theirs}]
      :altered-paths []
      :server-would-hold [{:post/id 1 :title :old :note :theirs}]})
  ;=> true
  (= (let [t (atom 1000)
           rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :types '{[:posts ?_ :tags] :set}
                    :now (fn [] @t)}))
           posts (fn [d] (vec (:posts (evaluation/plain identity d))))
           src (fn [] {:posts [{:post/id 1 :tags #{:a :b}}]})
           start (fn []
                   (subscribe
                     (registry {:replica (rep "server") :source src})
                     :s
                     {:pattern '{:posts ?all} :mode :replica :data src}))
           [_ m1] (start)
           c0 (reduce receive (client {:replica (rep "c")}) m1)
           _ (reset! t 2000)
           [c1 msg] (change c0
                            :s
                            :ch1
                            (update-in (replica-data c0 :s)
                                       [:posts {:post/id 1} :tags]
                                       disj
                                       :a))
           _ (reset! t 3000)
           [r2 m2] (start)
           c2 (reduce receive c1 m2)
           {:keys [proposal error]} (propose r2 :s msg)]
       {:client-shows (posts (replica-data c2 :s))
        :altered-paths (vec (:paths proposal))
        :server-would-hold (posts (:after proposal))
        :error error})
     {:client-shows [{:post/id 1 :tags #{:b}}]
      :altered-paths [[:posts {:post/id 1} :tags]]
      :server-would-hold [{:post/id 1 :tags #{:b}}]
      :error nil})
  ;=> true
)

(defn- replica-snapshot
  "`sync.delivery/snapshot` for the registry's replica."
  [reg id]
  (sg.flybot.lasagna.sync.delivery/snapshot
    (replica-fns (:replica (:sg.flybot.lasagna.sync/opts reg)))
    reg
    id))

(def reads
  "`sg.flybot.lasagna.sync.path/reads`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.path/reads)

(defn- read-paths
  "`sync.replication/read-paths` for the registry's replica."
  [reg paths origin]
  (sg.flybot.lasagna.sync.replication/read-paths
    (replica-fns (:replica (:sg.flybot.lasagna.sync/opts reg)))
    reg
    paths
    origin))

(defn- read-source
  "`sync.replication/read-source` for the registry's replica."
  ([reg paths origin] (read-source reg paths origin (constantly false)))
  ([reg paths origin due?]
   (sg.flybot.lasagna.sync.replication/read-source
     (replica-fns (:replica (:sg.flybot.lasagna.sync/opts reg)))
     reg
     paths
     origin
     due?)))

(defn- catch-up
  "`sync.replication/catch-up` for the registry's replica."
  [[reg msgs]]
  (sg.flybot.lasagna.sync.replication/catch-up
    (replica-fns (:replica (:sg.flybot.lasagna.sync/opts reg)))
    [reg msgs]))

(defn- subscribe-replica
  "`sync.replication/subscribed` for the registry's replica."
  [reg id sub-opts]
  (sg.flybot.lasagna.sync.replication/subscribed
    (replica-fns (:replica (:sg.flybot.lasagna.sync/opts reg)))
    reg
    id
    sub-opts))

(defn- snapshot-digest
  "`sync.delivery/snapshot-digest` for the registry's replica."
  [reg sub]
  (sg.flybot.lasagna.sync.delivery/snapshot-digest
    (replica-fns (:replica (:sg.flybot.lasagna.sync/opts reg)))
    reg
    sub))

(defn- recorded
  "`sync.resumption/recorded` with the registry's `History`."
  [[reg msgs]]
  (sg.flybot.lasagna.sync.resumption/recorded record [reg msgs]))

(defn- resume
  "`sync.resumption/resume` with the registry's `History` and replica."
  [reg id asked]
  (sg.flybot.lasagna.sync.resumption/resume since
                                            (partial snapshot-digest reg)
                                            reg
                                            id
                                            asked))

(defn commit
  "Apply an accepted proposal, after your accept function persisted it.
   Merges its delta into the current canonical state (merging is
   commutative, so changes committed in between are kept), re-reads the
   source at its paths and where `:replica` subscriptions read, to pick up
   anything your storage changed, brings every `:replica` subscriber to what
   its own tree now shows (see `notify`), and acks the change. Returns
   `[registry messages]`."
  [reg proposal]
  (recorded (sg.flybot.lasagna.sync.replication/committed
              (replica-fns (:replica (:sg.flybot.lasagna.sync/opts reg)))
              reg
              proposal)))

(defn reject
  "Refuse a proposal. Returns `[registry messages]` with a `:reject` for the
   client that made it."
  [reg {:keys [sub change-id]} err]
  (if (and (= :unavailable (:type err)) (not (get-in reg [::subs sub :retry?])))
    ;; see `unavailable-msgs`: such a client keeps the change pending
    [reg []]
    [reg [{:type :reject :sub sub :change-id change-id :error err}]]))

;;=============================================================================
;; Client
;;=============================================================================

(defn client
  "An empty client: the views of its subscriptions. A plain value, updated
   with `receive` and, for `:replica` subscriptions, `change`.

   Options:
   - `:delta`   — `ViewDelta` implementation, the same as the server's
                  (default `replace-delta`)
   - `:replica` — this client's `Replica`, for `:replica` subscriptions,
                  with its own `:actor` and the server's layout options
   - `:handlers` — `sync.edn` handlers, the same as the registry's"
  ([]
   (client {}))
  ([{:keys [delta replica handlers] :or {delta replace-delta}}]
   {::delta    delta
    ::handlers handlers
    ::replica  replica
    ::views   {}}))

(defn- replica-state
  "Confirmed state with the pending changes merged on top."
  [c id]
  (sg.flybot.lasagna.sync.client-view/merged-state
    (partial merge-delta (:sg.flybot.lasagna.sync/replica c))
    (sg.flybot.lasagna.sync.client-view/view c id)))

(defn replica-data
  "Data of `:replica` subscription `id`, pending local changes included:
   what the subscription's pattern runs against on the client."
  [c id]
  (as-data (::replica c) (replica-state c id)))

(defprotocol Clocked
  "What a `Replica` may also implement, when it stamps local edits by a clock
   that is part of its state. A client holds one state for each subscription
   but has one replica, so one actor: without knowing which stamps were used
   on the others, two edits could carry the same one. A replica without it is
   used as it is."
  (used [r known delta]
    "What is known of the stamps this replica's actor has used, with those in
     `delta` added to `known`, which is nil at first. Plain data.")
  (avoiding [r state known]
    "`state` with the same data, on which the next `local-delta` carries no
     stamp that `known` (see `used`) says is used. Its time is no later for
     it, so a stamp made while the wall clock was ahead does not hold up those
     made once it is right again."))

(defn- with-used
  "Client `c` knowing also of the stamps used in `deltas`, whichever
   subscription they are of. `using` is a fn of `[known delta]`, see `used`."
  {:examples {[conj {:sg.flybot.lasagna.sync/used [:d1]} [:d2 :d3]]
                {:sg.flybot.lasagna.sync/used [:d1 :d2 :d3]}
              [conj {} [:d1]] {:sg.flybot.lasagna.sync/used [:d1]}
              [conj {:sg.flybot.lasagna.sync/views {}} []]
                {:sg.flybot.lasagna.sync/views {}}}}
  [using c deltas]
  (if (empty? deltas)
    c
    (assoc c
      :sg.flybot.lasagna.sync/used
        (reduce using (:sg.flybot.lasagna.sync/used c) deltas))))

(defn- remember
  "`with-used` for the client's replica, where that is `Clocked`; else `c` as
   it is."
  {:examples {[{:sg.flybot.lasagna.sync/views {}} [{:a 1}]]
                {:sg.flybot.lasagna.sync/views {}}}}
  [c deltas]
  (let [r (:sg.flybot.lasagna.sync/replica c)]
    (if (satisfies? Clocked r) (with-used (partial used r) c deltas) c)))

(defn- edited-state
  "The state that a local edit of subscription `id` is made on: what it shows,
   `avoiding` the stamps the client knows to be used."
  {:examples {[{:sg.flybot.lasagna.sync/views {:s {:state 1 :pending {}}}} :s] 1
              [{:sg.flybot.lasagna.sync/views {}} :s] nil}}
  [c id]
  (let [state (replica-state c id)
        known (:sg.flybot.lasagna.sync/used c)]
    (if (and (some? state) (some? known))
      (avoiding (:sg.flybot.lasagna.sync/replica c) state known)
      state)))

(defn change
  "A local edit of `:replica` subscription `id`: the user turned
   `(replica-data c id)` into `after`. Returns `[client message]`; the
   message, `{:type :change :sub :change-id :delta}`, goes to the server,
   and the change stays pending until the server acks or rejects it.
   Message is nil when the edit changes nothing.

   With a `Clocked` replica, such as the default one, no two changes of a
   client carry the same stamp, whichever subscriptions they are made
   through, also after one was rejected and even when the clock stands
   still: each counts, and merging them gives the same result in whatever
   order they arrive.

   `paths`, optional, are where `after` differs, e.g.
   `[[:posts {:post/id 1}]]`: only they are compared, which matters for
   large replicas."
  ([c id change-id after] (change c id change-id after nil))
  ([c id change-id after paths]
   (let [r (:sg.flybot.lasagna.sync/replica c)
         d (if paths
             (local-delta r (edited-state c id) after paths)
             (local-delta r (edited-state c id) after))]
     (if (empty? (delta-paths r d))
       [c nil]
       (sg.flybot.lasagna.sync.client-view/with-pending (remember c [d])
                                                        id
                                                        change-id
                                                        d)))))

(defn- received-deltas
  "The replica deltas that server message `msg` brings to view `v`: none for a
   `:view` one, whose deltas are of its result."
  {:examples {[{:mode :replica} {:type :push :delta {:a 1}}] [{:a 1}]
              [{:mode :replica} {:type :ack :change-id 1}] []
              [{:result 1} {:type :push :delta {:replace 2}}] []
              [nil {:type :push :delta {:a 1}}] []}}
  [v msg]
  (if (and (= :replica (:mode v)) (some? (:delta msg))) [(:delta msg)] []))

(defn receive
  "Apply a server message to the client. Returns the client.

   A push applies only to the exact version it was computed from; otherwise
   the view is marked stale and keeps its last result. An `:ack` or
   `:reject` ends a pending change; a rejected change is dropped, which
   rolls it back, and no later pending change carries it. An acked one
   still shows under the pending changes made on top of it, until the
   server says what is there now."
  [c msg]
  (let [r (:sg.flybot.lasagna.sync/replica c)
        c (sg.flybot.lasagna.sync.client-view/received
            {:initial (fn [delta] (merge-delta r (empty-state r) delta))
             :merged (fn [state delta] (merge-delta r state delta))
             :touched (fn [delta] (delta-paths r delta))
             :patched (fn [old delta]
                        (patch (:sg.flybot.lasagna.sync/delta c) old delta))
             :digested (fn [state]
                         (sg.flybot.lasagna.sync.value/digest
                           (as-data r state)
                           (:sg.flybot.lasagna.sync/handlers c)))}
            c
            msg)]
    (remember c
              (received-deltas
                (sg.flybot.lasagna.sync.client-view/view c (:sub msg))
                msg))))

^:rct/test
(comment
  (def db (atom {:posts [{:id 1 :title "Hello"}]}))
  (def pattern '{:posts ?posts})
  ;; subscribe -> snapshot
  (def step1 (subscribe (registry) :s1 {:pattern pattern :data #(deref db)}))
  (second step1)
  ;=> [{:type :snapshot :sub :s1 :version 1 :result '{posts [{:id 1 :title "Hello"}]}}]
  ;; nothing changed -> no messages
  (second (notify (first step1))) ;=> []
  ;; the user changes the data, then notifies
  (swap! db update :posts conj {:id 2 :title "World"})
  (def step2 (notify (first step1) {:origin :c1}))
  (-> step2
      second
      first
      (select-keys [:type :base :version :origin]))
  ;=> {:type :push :base 1 :version 2 :origin :c1}
  ;; client applies snapshot then push
  (def c (reduce receive (client) (concat (second step1) (second step2))))
  (client-view/view c :s1)
  ;=> {:version 2 :result '{posts [{:id 1 :title "Hello"} {:id 2 :title "World"}]}}
  ;; a push for the wrong base marks the view stale, keeping its result
  (def c2
    (receive c {:type :push :sub :s1 :base 5 :version 6 :delta {:replace {}}}))
  (client-view/stale c2) ;=> #{:s1}
  (:result (client-view/view c2 :s1)) ;=> (:result (view c :s1))
  ;; resync sends a fresh snapshot that clears it
  (def step3 (resync (first step2) :s1))
  (-> step3
      second
      first
      (select-keys [:type :version])) ;=> {:type :snapshot :version 3}
  (client-view/stale (reduce receive c2 (second step3))) ;=> #{}
  ;; invalid pattern -> error, not registered
  (let [[reg msgs]
          (subscribe (registry) :bad {:pattern '{:a (? :nope)} :data {}})]
    [(subscription/subscriptions reg)
     (-> msgs
         first
         :error
         :type)])
  ;=> [#{} :invalid-pattern]
  ;; a match error is reported once, then the result arrives as a snapshot
  (def flag (atom {:a {:b 1}}))
  (def e1
    (subscribe (registry) :s2 {:pattern '{:a {:b ?b}} :data #(deref flag)}))
  (reset! flag {:a 1})
  (def e2 (notify (first e1)))
  (-> e2
      second
      first
      ((juxt :type (comp :type :error)))) ;=> [:error :match-failure]
  (second (notify (first e2))) ;=> []
  (reset! flag {:a {:b 2}})
  (-> (notify (first e2))
      second
      first
      (select-keys [:type :base :version]))
  ;=> {:type :push :base 1 :version 2}
  (second (resync (registry) :nope))
  ;=>> [{:type :error :sub :nope :error {:type :unknown-subscription}}]
  (subscription/subscriptions (subscription/unsubscribe (first step1) :s1)) ;=> #{}
  ;; handle: the same operations as client messages
  (let [[reg msgs] (handle (registry)
                           {:type :subscribe :sub :h :pattern '{:a ?a}}
                           {:data {:a 1}})]
    [(map :type msgs)
     (subscription/subscriptions (first (handle reg
                                                {:type :unsubscribe :sub :h})))
     (-> (handle reg {:type :bogus :sub :h})
         second
         first
         :error
         :type)])
  ;=> [[:snapshot] #{} :unknown-message]
  ;; :changes skips subscriptions they cannot affect
  (def src (atom {:posts {1 {:title "a"} 2 {:title "b"}}}))
  (def runs (atom 0))
  (def data #(do (swap! runs inc) @src))
  (def r0
    (-> (registry)
        (subscribe :p1 {:pattern '{:posts {1 ?p}} :data data})
        first
        (subscribe :p2 {:pattern '{:posts {2 ?p}} :data data})
        first))
  (reset! runs 0)
  (swap! src assoc-in [:posts 2 :title] "B")
  (let [[_ msgs] (notify r0 {:changes [[:posts 2]]})] [@runs (map :sub msgs)])
  ;=> [1 [:p2]]
  ;; with a history, a reconnecting client catches up without a snapshot
  (def feed (atom {:n 0}))
  (def h0
    (first (subscribe (registry {:history (memory-history)})
                      :f
                      {:pattern '{:n ?n} :data #(deref feed)})))
  (def h1
    (reduce (fn [reg i] (swap! feed assoc :n i) (first (notify reg)))
      h0
      [1 2 3]))
  (map :type
    (second
      (subscribe h1 :f {:pattern '{:n ?n} :data #(deref feed) :version 2})))
  ;=> [:push :push :resumed]
  (map (juxt :base :version)
    (butlast
      (second
        (subscribe h1 :f {:pattern '{:n ?n} :data #(deref feed) :version 2}))))
  ;=> [[2 3] [3 4]]
  ;; already up to date
  (second (subscribe h1 :f {:pattern '{:n ?n} :data #(deref feed) :version 4}))
  ;=> [{:type :resumed :sub :f :version 4}]
  ;; an unknown version, or a different pattern, gets a snapshot
  (map :type
    (second
      (subscribe h1 :f {:pattern '{:n ?n} :data #(deref feed) :version 99}))) ;=> [:snapshot]
  (map :type
    (second
      (subscribe h1 :f {:pattern '{:n ?m} :data #(deref feed) :version 4}))) ;=> [:snapshot]
  ;; without a history, only an up-to-date client resumes
  (def nh
    (reduce (fn [reg i] (swap! feed assoc :n i) (first (notify reg)))
      (first (subscribe (registry) :f {:pattern '{:n ?n} :data #(deref feed)}))
      [4 5]))
  (map :type
    (second
      (subscribe nh :f {:pattern '{:n ?n} :data #(deref feed) :version 2}))) ;=> [:snapshot]
  ;; detached subscriptions live until they expire
  (def d0 (subscription/detach h1 :f 1000))
  (subscription/subscriptions (subscription/expire d0 5000 10000)) ;=> #{:f}
  (subscription/subscriptions (subscription/expire d0 20000 10000)) ;=> #{}
  ;; resuming clears the detachment
  (:detached-at
    (get-in
      (first
        (subscribe d0 :f {:pattern '{:n ?n} :data #(deref feed) :version 4}))
      [::subs :f]))
  ;=> nil
)

^:rct/test
(comment
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :types '{[:posts ?_ :likes] :counter}
                    :now (constantly 1000)}))
           path [:posts {:post/id 1} :likes]
           start (fn [n]
                   (let [t {:posts [{:post/id 1 :likes n}]}]
                     (subscribe
                       (registry {:replica (rep "server") :source t})
                       :s
                       {:pattern '{:posts ?all} :mode :replica :data t})))
           [_ ms] (start 0)
           c (reduce receive (client {:replica (rep "c")}) ms)
           [c _] (change c :s 1 (update-in (replica-data c :s) path + 5))
           [c m2] (change c :s 2 (update-in (replica-data c :s) path + 1))
           c (receive c {:type :ack :sub :s :change-id 1})
           [reg2 ms2] (start 5)
           c2 (reduce receive c ms2)
           {p :proposal e :error} (propose reg2 :s m2)]
       {:client-before-restart (get-path (replica-data c :s) path nil)
        :server-before-change (get-path (:before p) path nil)
        :shown-to-accept (get-path (:after p) path nil)
        :error (:type e)
        :client-after-snapshot (get-path (replica-data c2 :s) path nil)})
     {:client-before-restart 6
      :server-before-change 5
      :shown-to-accept 6
      :error nil
      :client-after-snapshot 6})
  ;=> true
  (= (let [likes [:posts {:post/id 1} :likes]
           rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :types '{[:posts ?_ :likes] :counter}
                    :now (constantly 1000)}))
           at (fn [t] (get-path t likes nil))
           db (atom {:posts [{:post/id 1 :likes 10}]})
           data (fn [] @db)
           [reg ms] (subscribe
                      (registry {:replica (rep "server") :source data})
                      :s
                      {:pattern '{:posts ?all} :mode :replica :data data})
           c (reduce receive (client {:replica (rep "c")}) ms)
           ed (fn [c id n]
                (change c :s id (update-in (replica-data c :s) likes + n)))
           [c m1] (ed c 1 5)
           [c m2] (ed c 2 -5)
           step (fn [[reg c shown] m ok]
                  (let [p (:proposal (propose reg :s m))
                        v (at (:after p))
                        _ (when ok (swap! db assoc-in [:posts 0 :likes] v))
                        [reg out]
                          (if ok
                            (commit reg p)
                            (reject reg p {:type :refused :message "no"}))]
                    [reg (reduce receive c out) (conj shown v)]))
           [_ c shown] (-> [reg c []]
                           (step m1 false)
                           (step m2 true))]
       {:shown-to-accept shown
        :stored (at @db)
        :client-holds (at (replica-data c :s))})
     {:shown-to-accept [15 5] :stored 5 :client-holds 5})
  ;=> true
  (= (let [likes [:posts {:post/id 1} :likes]
           rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :types '{[:posts ?_ :likes] :counter}
                    :now (constantly 1000)}))
           at (fn [t] (get-path t likes nil))
           db (atom {:posts [{:post/id 1 :title "T"}]})
           data (fn [] @db)
           [reg ms] (subscribe
                      (registry {:replica (rep "server") :source data})
                      :s
                      {:pattern '{:posts ?all} :mode :replica :data data})
           c (reduce receive (client {:replica (rep "c")}) ms)
           ed (fn [c id n]
                (change c
                        :s
                        id
                        (update-in (replica-data c :s) likes (fnil + 0) n)))
           [c m1] (ed c 1 5)
           [c m2] (ed c 2 1)
           step (fn [[reg c shown] m ok]
                  (let [p (:proposal (propose reg :s m))
                        v (at (:after p))
                        _ (when ok (swap! db assoc-in [:posts 0 :likes] v))
                        [reg out]
                          (if ok
                            (commit reg p)
                            (reject reg p {:type :refused :message "no"}))]
                    [reg (reduce receive c out) (conj shown v)]))
           [_ c shown] (-> [reg c []]
                           (step m1 false)
                           (step m2 true))]
       {:shown-to-accept shown
        :stored (at @db)
        :client-holds (at (replica-data c :s))})
     {:shown-to-accept [5 1] :stored 1 :client-holds 1})
  ;=> true
)

(def run
  "`sg.flybot.lasagna.sync.evaluation/run`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.evaluation/run)

(defn diff
  "Delta turning `old` into `new` with `ViewDelta` `d`, or nil when they are
   equal."
  [d old new]
  (when-not (value/same-value? old new) (-diff d old new)))

(defn- difference
  "`diff` with the registry's `ViewDelta`: what `sync.result` is given, once
   the registry is filled in."
  {:examples
     {[{:sg.flybot.lasagna.sync/opts {:delta replace-delta}} {:a 1} {:a 2}]
        {:replace {:a 2}}
      [{:sg.flybot.lasagna.sync/opts {:delta replace-delta}} {:a 1} {:a 1}] nil
      [{:sg.flybot.lasagna.sync/opts {:delta replace-delta}} {:a 1} nil]
        {:replace nil}}}
  [reg old new]
  (diff (:delta (:sg.flybot.lasagna.sync/opts reg)) old new))

(defn- resubscribed
  "`sync.resumption/resubscribed` with the registry's `ViewDelta` and
   `History`."
  {:examples {[{:sg.flybot.lasagna.sync/subs
                  {:s {:mode :replica :version 1 :data {:a 1} :detached-at 5}}}
               :s {:data {:a 2} :retry true}
               [{:type :resumed :sub :s :version 1 :digest "d"}]]
                [{:sg.flybot.lasagna.sync/subs
                    {:s {:mode :replica :version 1 :data {:a 2} :retry? true}}}
                 [{:type :resumed :sub :s :version 1 :digest "d"}]]
              [{:sg.flybot.lasagna.sync/subs
                  {:s {:mode :replica :version 1 :data {:a 1} :retry? true}}} :s
               {:data {:a 1}} [{:type :resumed :sub :s :version 1 :digest "d"}]]
                [{:sg.flybot.lasagna.sync/subs
                    {:s {:mode :replica :version 1 :data {:a 1} :retry? false}}}
                 [{:type :resumed :sub :s :version 1 :digest "d"}]]}}
  [reg id sub-opts msgs]
  (sg.flybot.lasagna.sync.resumption/resubscribed (partial difference reg)
                                                  record
                                                  reg
                                                  id
                                                  sub-opts
                                                  msgs))

(defn subscribe
  "Add subscription `id` and evaluate it once. Returns `[registry messages]`,
   normally one `:snapshot`, or an `:error` when the pattern is invalid (the
   subscription is then not added) or does not match yet.

   Subscription:
   - `:pattern` — the pattern
   - `:data`    — the subscriber's own data tree, or a no-arg function
                  returning it (e.g. rebuilding a role tree from a session).
                  Structural authorization applies exactly as for a pull.
   - `:mode`    — `:view` (default) or `:replica`
   - `:scope`   — `:replica` only: the path in `:data` the subscription
                  works in, e.g. `[:member]`. The pattern and all replica
                  paths are relative to it, so every role shares the
                  canonical layout of the registry's `:source`.

   - `:version` — the version the client already holds, when it is
                  reconnecting. If the subscription still exists with the
                  same pattern, mode and scope, and its history reaches
                  back, the client gets the pushes it missed and a
                  `:resumed` message instead of a snapshot.
   - `:retry`   — true when the client sends again a subscription or
                  change answered `:unavailable`, as `sync.connection`
                  does. A `:replica` subscription whose tree cannot be
                  built is otherwise told nothing, and caught up with a
                  snapshot once it can be (see #51).

   A `:view` subscription is sent results and `ViewDelta`s. A `:replica`
   subscription is sent the canonical replica state under its read-set,
   then replica deltas, each cut down to what its own scoped tree shows;
   the client runs the pattern locally. Whatever others subscribe to, and in
   whatever order, it is only sent what its tree shows at or below its
   read-set: one that asks for one item of a list, by position or by query,
   gets that item's data alone, and one that asks for the whole list gets
   all of it, as one value when the list has no declared identity.

   An existing subscription with the same id is otherwise replaced."
  [reg id {:keys [pattern mode] :as sub-opts}]
  (if-let [resumed (resume reg id sub-opts)]
    (resubscribed reg id sub-opts resumed)
    (let [opts (:sg.flybot.lasagna.sync/opts reg)
          {:keys [matcher] :as compiled}
            (sg.flybot.lasagna.sync.evaluation/compile* pattern opts)
          ;; a :replica pattern runs on the client; an invalid one fails the
          ;; same way on any data, so try it once on none
          checked (when (and matcher (= :replica mode))
                    (sg.flybot.lasagna.sync.evaluation/evaluate
                      matcher
                      {}
                      (assoc opts :sg.flybot.lasagna.sync/context {:sub id})))
          reg (update reg :sg.flybot.lasagna.sync/subs dissoc id)]
      (cond
        (not matcher)
          [reg
           [(sg.flybot.lasagna.sync.message/error-msg id (:error compiled))]]
        (= :invalid-pattern (:type (:error checked)))
          [reg [(sg.flybot.lasagna.sync.message/error-msg id (:error checked))]]
        (= :replica mode) (recorded (subscribe-replica reg id sub-opts))
        :else (sg.flybot.lasagna.sync.result/subscribed (partial difference reg)
                                                        reg
                                                        id
                                                        sub-opts
                                                        matcher)))))

(defn- resync*
  [reg id opts]
  (let [reg (if (contains? opts :data)
              (cond-> reg
                (get-in reg [:sg.flybot.lasagna.sync/subs id])
                  (assoc-in [:sg.flybot.lasagna.sync/subs id :data]
                    (:data opts)))
              reg)
        sub (get-in reg [:sg.flybot.lasagna.sync/subs id])]
    (cond (nil? sub) [reg
                      [(sg.flybot.lasagna.sync.message/error-msg
                         id
                         (:error (sg.flybot.lasagna.sync.evaluation/error
                                   :unknown-subscription
                                   (str "No subscription " (pr-str id)))))]]
          (sg.flybot.lasagna.sync.subscription/replica? sub)
            (let [r (sg.flybot.lasagna.sync.evaluation/attempt
                      (:sg.flybot.lasagna.sync/opts reg)
                      {:sub id}
                      #(replica-snapshot
                         (update-in reg
                                    [:sg.flybot.lasagna.sync/subs id :version]
                                    inc)
                         id))]
              (if (sg.flybot.lasagna.sync.evaluation/unavailable? r)
                [(assoc-in reg [:sg.flybot.lasagna.sync/subs id :missed?] true)
                 (sg.flybot.lasagna.sync.message/unavailable-msgs sub
                                                                  id
                                                                  (second r))]
                (let [[reg snap] r]
                  [(update-in reg
                              [:sg.flybot.lasagna.sync/subs id]
                              dissoc
                              :missed?) [snap]])))
          :else (let [[reg msg] (sg.flybot.lasagna.sync.result/followed
                                  (partial difference reg)
                                  reg
                                  id
                                  {:snapshot? true})]
                  [reg [msg]]))))

(defn ^:no-doc notify*
  [reg changes origin]
  (let [[reg msgs] (sg.flybot.lasagna.sync.result/notified (partial difference
                                                                    reg)
                                                           reg
                                                           changes
                                                           origin)
        ;; replica subscriptions: re-read the source under their read-sets,
        ;; and look at their trees, which may show more or less than before
        ;; though nothing under their read-sets changed
        due? (fn [sub]
               (sg.flybot.lasagna.sync.path/affected?
                 (map (partial into (:scope sub)) (:reads sub))
                 changes))
        replica-paths
          (into #{}
                (comp (filter sg.flybot.lasagna.sync.subscription/replica?)
                      (filter due?)
                      (mapcat :reads))
                (vals (:sg.flybot.lasagna.sync/subs reg)))
        [reg more] (read-source reg replica-paths origin due?)]
    [reg (into msgs more)]))

(declare resync*)

(defn notify
  "Tell sync that data may have changed. Re-runs the subscriptions and returns
   `[registry messages]`: a `:push` for each changed result, plus `:snapshot`
   or `:error` messages where those apply.

   A `:replica` subscription's client is brought to exactly what its own
   scoped tree now shows under its read-set: an entity or field the change
   makes visible is sent whole, one it hides is removed if it had been sent,
   and nothing is said of what the subscriber never received. That holds too
   when the change itself is outside the read-set, e.g. a membership that
   decides which cards the tree shows. Only where the source cannot be read
   does the client keep what it holds, until it can.

   So too for a query, e.g. `{{:slug \"x\"} ?p}`: when it no longer finds the
   entity the client was sent, that entity is removed, and if it now finds
   another, that one is sent whole. The client never keeps, or is sent, data
   of an entity its queries do not find, whatever others subscribe to.

   Options:
   - `:changes` — paths that changed, as for `affected?`, in the
                  subscribers' trees (with `?_` for a role, say). Only
                  subscriptions whose read-set they can affect are re-run;
                  for `:replica` subscriptions, the source is re-read under
                  their read-sets. Name what became visible or hidden too.
                  Omitted or nil means unknown: everything
                  is re-run. `[]` re-runs nothing, but reads the source
                  again where it could not be read before (see
                  `registry`'s `:source`), e.g. from a periodic task.
   - `:origin`  — id of the change that caused this, copied into every push
                  so the client that made it can recognise its own change."
  ([reg] (notify reg {}))
  ([reg {:keys [changes origin]}]
   (recorded (catch-up (notify* reg changes origin)))))

^:rct/test
(comment
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           db (atom
                [{:post/id 1 :title "T" :meta {:lang "en"} :published false}])
           [reg _] (subscribe (registry {:replica (rep "server")
                                         :source (fn [] {:posts @db})})
                              :s
                              {:pattern '{:posts ?all}
                               :mode :replica
                               :data (fn [] {:posts (filterv :published @db)})})
           _ (swap! db assoc-in [0 :published] true)
           [_ m1] (notify reg)]
       (mapv (fn [m] [(:type m)
                      (vec (sort-by pr-str
                                    (delta-paths (rep "x") (:delta m))))])
         m1))
     [[:push
       [[:posts {:post/id 1} :meta :lang] [:posts {:post/id 1} :post/id]
        [:posts {:post/id 1} :published] [:posts {:post/id 1} :title]]]])
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           db (atom [{:post/id 1 :title "T" :open false}])
           tree (fn []
                  {:posts (mapv #(if (:open %) % (assoc % :title "***")) @db)})
           [reg m0] (subscribe
                      (registry {:replica (rep "server")
                                 :source (fn [] {:posts @db})})
                      :s
                      {:pattern '{:posts ?all} :mode :replica :data tree})
           _ (swap! db assoc-in [0 :open] true)
           [_ m1] (notify reg)
           c (reduce receive (client {:replica (rep "c")}) (concat m0 m1))]
       (vec (:posts (evaluation/plain identity (replica-data c :s)))))
     [{:post/id 1 :title "T" :open true}])
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           db (atom [{:post/id 1 :title "T"}])
           [reg m0] (subscribe (registry {:replica (rep "server")
                                          :source (fn [] {:posts @db})})
                               :s
                               {:pattern '{:posts ?all}
                                :mode :replica
                                :scope [:member]
                                :data (fn [] {:member {:posts @db}})})
           _ (swap! db assoc-in [0 :title] "T2")
           [_ m1] (notify reg {:changes [[:member :posts {:post/id 1}]]})
           c (reduce receive (client {:replica (rep "c")}) (concat m0 m1))]
       (mapv :title (:posts (evaluation/plain identity (replica-data c :s)))))
     ["T2"])
  ;=> true
)

^:rct/test
(comment
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           broken (reify
                    clojure.lang.ILookup
                      (valAt [_ _] (throw (ex-info "database down" {})))
                      (valAt [_ _ _] (throw (ex-info "database down" {}))))
           [_ m] (subscribe (registry {:replica (rep "server")
                                       :source (fn [] broken)
                                       :on-unavailable (fn [_ _] nil)})
                            :s
                            {:pattern '{:posts {{:slug "x"} ?p}}
                             :data (fn [] {:posts [{:post/id 1 :slug "x"}]})
                             :mode :replica
                             :retry true})]
       (mapv :type m))
     [:error])
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           pat '{:posts {{:slug "x"} ?p {:slug "z"} ?q}}
           db (atom {:posts [{:post/id 1 :slug "x" :title "A"}]})
           [reg m0] (subscribe (registry {:replica (rep "server")
                                          :source (fn [] @db)})
                               :s
                               {:pattern pat :data (fn [] @db) :mode :replica})
           _ (reset! db {:posts [{:post/id 1 :slug "z" :title "A"}]})
           [_ m1] (notify reg)
           c (reduce receive (client {:replica (rep "me")}) (concat m0 m1))]
       (evaluation/plain identity (:result (run pat (replica-data c :s)))))
     '{p nil q {:post/id 1 :slug "z" :title "A"}})
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           db (atom {:posts [{:post/id 1 :slug "x" :title "A"}]})
           [reg m0] (subscribe (registry {:replica (rep "server")
                                          :source (fn [] @db)})
                               :s
                               {:pattern '{:posts {{:slug "x"} ?p}}
                                :data (fn [] {:member @db})
                                :scope [:member]
                                :mode :replica})
           _ (reset! db {:posts [{:post/id 1 :title "A"}]})
           [_ m1] (notify reg {:changes [[:member :posts {:post/id 1}]]})
           c (reduce receive (client {:replica (rep "me")}) (concat m0 m1))]
       (vec (:posts (evaluation/plain identity (replica-data c :s)))))
     [])
  ;=> true
)

(defn read-unread
  "Read the registry's `:source` again where it could not be read before
   (see `unread?`), and push what changed. Returns `[registry messages]`.
   With `id`, only at the paths that subscription `id` itself reads, e.g.
   before a change of its: a path that always fails, such as a query of
   another subscription that the source refuses, is then not read again for
   everyone else's changes."
  ([reg] (notify reg {:changes []}))
  ([reg id]
   (let [paths (subscription/unread-reads (::unread reg)
                                          (get-in reg [::subs id :reads]))]
     (recorded (catch-up (read-paths reg paths nil))))))

^:rct/test
(comment
  (= (let [rep (fn [a t]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly t)}))
           coll (fn [ks xs]
                  (let [look (fn [q]
                               (cond (not (map? q)) nil
                                     (every? ks (keys q))
                                       (first
                                         (filter (fn [x]
                                                   (= q
                                                      (select-keys x (keys q))))
                                           xs))
                                     :else (throw (ex-info "no index" {}))))]
                    (reify
                      clojure.lang.ILookup
                        (valAt [_ q] (look q))
                        (valAt [_ q nf] (let [v (look q)] (if (nil? v) nf v)))
                      clojure.lang.Seqable
                        (seq [_] (seq xs))
                      clojure.lang.Counted
                        (count [_] (count xs)))))
           tree {:posts (coll #{:post/id} [{:post/id 1 :slug "a" :title "A"}])
                 :users {:u1 "Ann"}}
           [r _] (subscribe (registry {:replica (rep "server" 1000)
                                       :source tree
                                       :on-unavailable (fn [_ _] nil)})
                            :both
                            {:pattern '{:users ?u :posts {{:slug "a"} ?p}}
                             :mode :replica
                             :retry true
                             :data tree})]
       (unread? r :both))
     true)
  ;=> true
  (= (let [rep (fn [a t]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly t)}))
           coll (fn [ks xs]
                  (let [look (fn [q]
                               (cond (not (map? q)) nil
                                     (every? ks (keys q))
                                       (first
                                         (filter (fn [x]
                                                   (= q
                                                      (select-keys x (keys q))))
                                           xs))
                                     :else (throw (ex-info "no index" {}))))]
                    (reify
                      clojure.lang.ILookup
                        (valAt [_ q] (look q))
                        (valAt [_ q nf] (let [v (look q)] (if (nil? v) nf v)))
                      clojure.lang.Seqable
                        (seq [_] (seq xs))
                      clojure.lang.Counted
                        (count [_] (count xs)))))
           tree {:posts (coll #{:post/id} [{:post/id 1 :slug "a" :title "A"}])}
           say (fn [ms]
                 (vec (sort-by pr-str
                               (map (juxt :sub :type (comp :type :error)) ms))))
           sub (fn [reg id p]
                 (subscribe reg
                            id
                            {:pattern p :mode :replica :retry true :data tree}))
           [r1 _] (sub (registry {:replica (rep "server" 1000)
                                  :source tree
                                  :on-unavailable (fn [_ _] nil)})
                       :good
                       '{:posts ?all})
           [r2 _] (sub r1 :other '{:posts {{:post/id 1} ?p}})
           [r3 _] (sub r2 :evil '{:posts {{:slug "a"} ?p}})
           [_ m4] (resync-where r3 (constantly true))]
       (say m4))
     [[:evil :error :unavailable] [:good :snapshot nil] [:other :snapshot nil]])
  ;=> true
  (= (let [rep (fn [a t]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly t)}))
           coll (fn [ks xs]
                  (let [look (fn [q]
                               (cond (not (map? q)) nil
                                     (every? ks (keys q))
                                       (first
                                         (filter (fn [x]
                                                   (= q
                                                      (select-keys x (keys q))))
                                           xs))
                                     :else (throw (ex-info "no index" {}))))]
                    (reify
                      clojure.lang.ILookup
                        (valAt [_ q] (look q))
                        (valAt [_ q nf] (let [v (look q)] (if (nil? v) nf v)))
                      clojure.lang.Seqable
                        (seq [_] (seq xs))
                      clojure.lang.Counted
                        (count [_] (count xs)))))
           tree {:posts (coll #{:post/id} [{:post/id 1 :slug "a" :title "A"}])}
           say (fn [ms] (mapv (juxt :sub :type (comp :type :error)) ms))
           sub (fn [reg id p]
                 (subscribe reg
                            id
                            {:pattern p :mode :replica :retry true :data tree}))
           [r1 m1] (sub (registry {:replica (rep "server" 1000)
                                   :source tree
                                   :on-unavailable (fn [_ _] nil)})
                        :good
                        '{:posts ?all})
           [r2 m2] (sub r1 :evil '{:posts {{:slug "a"} ?p}})
           [r3 m3] (sub r2 :other '{:posts ?all})
           [_ m4] (resync r3 :good)]
       {:good-subscribes (say m1)
        :refused-query-subscribes (say m2)
        :other-subscribes (say m3)
        :good-resyncs (say m4)})
     {:good-subscribes [[:good :snapshot nil]]
      :refused-query-subscribes [[:evil :error :unavailable]]
      :other-subscribes [[:other :snapshot nil]]
      :good-resyncs [[:good :snapshot nil]]})
  ;=> true
)

(defn resync
  "Send subscription `id` a fresh snapshot, e.g. after the client reports a
   version mismatch. Returns `[registry messages]`.

   Options:
   - `:data` — a new data tree for the subscriber, e.g. after its role
               changed (not needed when `:data` is a function)"
  ([reg id]
   (resync reg id {}))
  ([reg id opts]
   (recorded
    (catch-up
     (let [[reg m0] (read-source reg nil nil)
           [reg m1] (resync* reg id opts)]
       [reg (into m0 m1)])))))

(defn resync-where
  "`resync` every subscription whose id satisfies `pred`, e.g. those of a
   session whose role changed. A `:replica` client replaces its state with
   the snapshot, so it drops whatever its tree no longer shows. Returns
   `[registry messages]`.

   Options: as for `resync`; `:data` may also be a fn of the subscription
   id returning its new tree."
  ([reg pred]
   (resync-where reg pred {}))
  ([reg pred {:keys [data] :as opts}]
   ;; the source is read once, not once per subscription
   (recorded
    (catch-up
     (reduce (fn [[reg msgs] id]
               (let [opts (if (fn? data) (assoc opts :data (data id)) opts)
                     [reg more] (resync* reg id opts)]
                 [reg (into msgs more)]))
             (read-source reg nil nil)
             (filter pred (keys (::subs reg))))))))

(defn propose
  "Prepare a change from a `:replica` client: `{:change-id :delta}` from
   subscription `id`. Merges it into a copy of the canonical state and
   returns `{:proposal p}` or `{:error e}`. Nothing changes yet: hand the
   proposal to your accept function, then `commit` or `reject` it.

   The proposal:
   - `:sub`, `:scope`, `:change-id`, `:delta`
   - `:actor`  — the replica actor the delta names. Unverified: any client
                 can claim any actor, so tie it to the session in your
                 accept function if it matters
   - `:tree`   — the subscriber's own data tree under its scope; persist
                 through it (e.g. its collections) so that your usual
                 authorization applies to the write
   - `:paths`  — canonical paths whose value the change actually alters
                 (an edit that lost to a later one alters nothing)
   - `:removed` — those of `:paths` the change removes. A path ending in a
                 query, e.g. `[:posts {:post/id 1}]`, deletes that entity:
                 delete it through `:tree`'s collection, so that your
                 authorization decides whether this subscriber may
   - `:before` / `:after` — canonical data before and after the change

   Refused before your accept function sees them:
   - `:invalid-delta` (or e.g. `:clock-drift`) — a delta the `Replica`'s
     `validate` refuses: malformed cells, `?_` segments, cells at or above
     a collection, and the like
   - `:forbidden` — a path not at or below the subscription's read-set, one
     that goes by index or element into a string, list or set the tree does
     not show exactly (see below), or one whose current value the
     subscriber's tree does not show exactly:
     a field its role hides or redacts, anything of an entity it does not
     see, a collection it filters. Deleting an entity it sees passes even
     when its role hides some fields.
     A path where the source has nothing is judged by the deepest part
     above it that the source has, however far below that the path goes.
     It is refused when the tree hides that part; when either of them has
     a plain value there (nil, a string, a number, ..) and the other not
     the same, e.g. a field that is masked or shown as nil; and when
     either has a list or set there that the other does not show exactly,
     unless the path goes on with a query. So a new attribute passes in a
     map shown as a map, even if other fields in it are masked or left
     out, and a new entity, e.g. `[:posts {:post/id 9}]`, in a collection
     the tree shows, even a filtered or opaque one, declared as a
     collection or not; nil counts as an empty collection there. Deciding
     about those, and anything finer such as ownership, is for your accept
     function.
     In both cases, for a write as for a removal, a path that goes by index
     or element into a string, list or set, at whatever depth above that
     value or part, is refused unless the tree shows that whole string,
     list or set exactly as the source has it, even when the addressed
     character, item or element is itself shown: `[:items 0 :title]` is
     refused when another item is masked or filtered out. Maps, other
     objects that answer lookups, and lists entered by a query, e.g.
     `[:items {:id 1} :title]`, are not judged this way: a shown field in
     them may be written though its siblings are masked, left out or
     unreadable, and those siblings are not read."
  [reg id {:keys [change-id delta]}]
  (let [{:keys [replica check]} (:sg.flybot.lasagna.sync/opts reg)
        sub (get-in reg [:sg.flybot.lasagna.sync/subs id])]
    (if-let [[type message] (sg.flybot.lasagna.sync.proposal/unfit sub id)]
      (sg.flybot.lasagna.sync.evaluation/error type message)
      (let [{verr :error actor :actor} (validate replica delta)]
        (if-let [err (or verr (when check (check delta)))]
          {:error err}
          (let [state (get-in reg
                              (sg.flybot.lasagna.sync.subscription/state-path
                                reg
                                sub))
                before (as-data replica state)
                after (as-data replica (merge-delta replica state delta))]
            (sg.flybot.lasagna.sync.proposal/proposed
              reg
              {:sub id
               :scope (:scope sub)
               :change-id change-id
               :delta delta
               :actor actor
               :paths (delta-paths replica delta)
               :before before
               :after after})))))))

^:rct/test
(comment
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {} :now (constantly 1000)}))
           data {:posts [{:id 1 :title :A} {:id 2 :title :B} {:id 3 :title :C}]}
           down (atom false)
           src (fn [] (if @down (throw (ex-info "database down" {})) data))
           [r0 _] (subscribe
                    (registry {:replica (rep "server")
                               :source src
                               :on-unavailable (fn [_ _] nil)})
                    :all
                    {:pattern '{:posts ?all} :mode :replica :data data})
           _ (reset! down true)
           [_ m1] (subscribe r0
                             :one
                             {:pattern '{:posts {1 ?p}}
                              :mode :replica
                              :data data
                              :retry true})]
       (mapv (juxt :type :sub) (filter #(= :one (:sub %)) m1)))
     [[:error :one]])
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {} :now (constantly 1000)}))
           src {:name :blog
                :posts [{:id 1 :title :A} {:id 2 :title :B} {:id 3 :title :C}]}
           sub (fn [reg id pat]
                 (subscribe reg id {:pattern pat :mode :replica :data src}))
           hold (fn [id msgs]
                  (evaluation/plain identity
                                    (replica-data
                                      (reduce receive
                                        (client {:replica (rep "c")})
                                        (filter #(= id (:sub %)) msgs))
                                      id)))
           [r0 m0] (sub (registry {:replica (rep "server") :source src})
                        :one
                        '{:name ?n :posts {1 ?p}})
           [_ m1] (sub r0 :all '{:posts ?all})
           ms (concat m0 m1)]
       {:only-own (every?
                    (fn [[p c]]
                      (or (:deleted c) (= [:name] p) (= [:posts 1] (take 2 p))))
                    (mapcat :delta (filter #(= :one (:sub %)) ms)))
        :one (hold :one ms)
        :all (hold :all ms)})
     {:only-own true
      :one {:name :blog :posts {1 {:id 2 :title :B}}}
      :all {:posts [{:id 1 :title :A} {:id 2 :title :B} {:id 3 :title :C}]}})
  ;=> true
  (= (let [rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a :collections {} :now (constantly 1000)}))
           db (atom {:board {:name :b
                             :cards [{:id 1 :title :A} {:id 2 :title :B}]}})
           src (fn [] @db)
           sub (fn [reg id pat]
                 (subscribe reg id {:pattern pat :mode :replica :data src}))
           only (fn [id read msgs]
                  (every? (fn [[p c]]
                            (or (:deleted c) (= read (take (count read) p))))
                          (mapcat :delta (filter #(= id (:sub %)) msgs))))
           hold (fn [id msgs]
                  (evaluation/plain identity
                                    (replica-data
                                      (reduce receive
                                        (client {:replica (rep "c")})
                                        (filter #(= id (:sub %)) msgs))
                                      id)))
           [r0 m0] (sub (registry {:replica (rep "server") :source src})
                        :one
                        '{:board {:cards {0 ?c}}})
           [_ m1] (sub r0 :all '{:board ?b})
           ms (concat m0 m1)]
       {:only-item (only :one [:board :cards 0] ms)
        :one (hold :one ms)
        :all (hold :all ms)})
     {:only-item true
      :one {:board {:cards {0 {:id 1 :title :A}}}}
      :all {:board {:name :b :cards [{:id 1 :title :A} {:id 2 :title :B}]}}})
  ;=> true
)

^:rct/test
(comment
  (= (let [lww (requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
           rep (fn [a t] (lww {:actor a :collections {} :now (constantly t)}))
           src {:pin "1234"}
           tree {:pin "***"}
           [reg m] (subscribe (registry {:replica (rep "server" 1000)
                                         :source src})
                              :s
                              {:pattern '{:pin ?p} :mode :replica :data tree})
           c (reduce receive (client {:replica (rep "c" 2000)}) m)
           [_ msg] (change c :s 1 (assoc (replica-data c :s) :pin {:x 1}))
           r (propose reg :s msg)]
       (or (:type (:error r)) :passes))
     :forbidden)
  ;=> true
  (= (let [lww (requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
           rep (fn [a t]
                 (lww {:actor a
                       :collections {[:posts] :post/id}
                       :now (constantly t)}))
           src {:posts [{:post/id 1 :title "T"}]}
           sub (fn [tree]
                 (subscribe
                   (registry {:replica (rep "server" 1000) :source src})
                   :s
                   {:pattern '{:posts ?all} :mode :replica :data tree}))
           [_ m] (sub src)
           c (reduce receive (client {:replica (rep "c" 2000)}) m)
           [_ msg] (change c
                           :s
                           1
                           (assoc-in (replica-data c :s)
                             [:posts {:post/id 9}]
                             {:post/id 9 :title "N"}))
           [reg _] (sub {:posts "***"})
           r (propose reg :s msg)]
       (or (:type (:error r)) :passes))
     :forbidden)
  ;=> true
  (= (let [lww (requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
           rep (fn [a t]
                 (lww {:actor a
                       :collections {[:posts] :post/id}
                       :now (constantly t)}))
           src {:posts [{:post/id 1 :title "T" :notes [{:id 1 :text "s"}]}]}
           tree {:posts [{:post/id 1 :title "T" :notes [{:id 1 :text "***"}]}]}
           [reg m] (subscribe
                     (registry {:replica (rep "server" 1000) :source src})
                     :s
                     {:pattern '{:posts ?all} :mode :replica :data tree})
           c (reduce receive (client {:replica (rep "c" 2000)}) m)
           [_ msg] (change c
                           :s
                           1
                           (assoc-in (replica-data c :s)
                             [:posts {:post/id 1} :notes]
                             {0 {:text {:x 1}}}))
           r (propose reg :s msg)]
       (or (:type (:error r)) :passes))
     :forbidden)
  ;=> true
)

^:rct/test
(comment
  (= (let [replica (requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
           server (replica {:actor "server" :now (fn [] 1000)})
           mine (replica {:actor "c1" :now (fn [] 2000)})
           [reg msgs] (subscribe
                        (registry {:replica server
                                   :source {:name "n" :tags ["a" "secret"]}})
                        :s1
                        {:pattern '{:name ?name :tags ?tags}
                         :mode :replica
                         :scope [:member]
                         :data {:member {:name "n" :tags ["a" "***"]}}})
           c (reduce receive (client {:replica mine}) msgs)
           [_ msg]
             (change c :s1 :c1 (assoc-in (replica-data c :s1) [:tags 0] "x"))
           answer (propose reg :s1 msg)]
       {:error (get-in answer [:error :type])
        :paths (get-in answer [:proposal :paths])
        :after (get-in answer [:proposal :after])})
     {:error :forbidden :paths nil :after nil})
  ;=> true
)

(defn handle
  "Apply a message from a client. Returns `[registry messages]`.

   Client messages:
   - `{:type :subscribe :sub id :pattern p :mode m? :scope s? :version v? :retry r?}` — needs
     `:data`, the subscriber's own data tree (or a no-arg fn returning it)
   - `{:type :unsubscribe :sub id}`
   - `{:type :resync :sub id}`

   A malformed message (see `refusal`) leaves the registry unchanged and is
   answered with a `:bad-message` error, whose `:sub` is nil when the
   message is not a map.

   A `:change` needs an accept step: use `propose` / `commit` / `reject`, or
   `sg.flybot.lasagna.sync.server`, which does that for you."
  ([reg msg] (handle reg msg {}))
  ([reg msg {:keys [data]}]
   (if-let [answer (message/refusal msg :error)]
     [reg [answer]]
     (let [{:keys [type sub pattern mode scope version retry]} msg]
       (case type
         :subscribe (subscribe reg
                               sub
                               {:pattern pattern
                                :data data
                                :mode mode
                                :scope scope
                                :version version
                                :retry retry})
         :unsubscribe [(subscription/unsubscribe reg sub) []]
         :resync (resync reg sub)
         [reg
          [(message/error-msg sub
                              (:error (sg.flybot.lasagna.sync.evaluation/error
                                        :unknown-message
                                        (str "Unknown message type "
                                             (pr-str type)))))]])))))

^:rct/test
(comment
  (= (message/message-problem '()) "a message is a map")
  ;=> true
  (= (message/message-problem '(1 2 3)) "a message is a map")
  ;=> true
  (= (message/message-problem (range 101)) "a message is a map")
  ;=> true
)

(def overlap?
  "`sg.flybot.lasagna.sync.path/overlap?`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.path/overlap?)

(def get-path
  "`sg.flybot.lasagna.sync.path/get-path`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.path/get-path)

(def affected?
  "`sg.flybot.lasagna.sync.path/affected?`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.path/affected?)

(def same-value?
  "`sg.flybot.lasagna.sync.value/same-value?`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.value/same-value?)

(def digest
  "`sg.flybot.lasagna.sync.value/digest`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.value/digest)

(def shown-by
  "`sg.flybot.lasagna.sync.visibility/shown-by`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.visibility/shown-by)

(def message-problem
  "`sg.flybot.lasagna.sync.message/message-problem`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.message/message-problem)

(def refusal
  "`sg.flybot.lasagna.sync.message/refusal`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.message/refusal)

(def subscriptions
  "`sg.flybot.lasagna.sync.subscription/subscriptions`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.subscription/subscriptions)

(def unread?
  "`sg.flybot.lasagna.sync.subscription/unread?`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.subscription/unread?)

(def unsubscribe
  "`sg.flybot.lasagna.sync.subscription/unsubscribe`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.subscription/unsubscribe)

(def detach
  "`sg.flybot.lasagna.sync.subscription/detach`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.subscription/detach)

(def expire
  "`sg.flybot.lasagna.sync.subscription/expire`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.subscription/expire)

(def view
  "`sg.flybot.lasagna.sync.client-view/view`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.client-view/view)

(defn- held-deltas
  "All that view `v` holds, as replica deltas: its confirmed state, which
   `whole` turns into one, its acked changes and its pending ones. Lazy:
   `whole` is only called when they are looked at."
  {:examples {[inc {:state 1 :acked {:c1 5} :pending {:c2 7}}] [2 5 7]
              [inc {:state 1 :pending {}}] [2]
              [inc {:version 1 :result {:a 1}}] []
              [inc nil] []}}
  [whole {:keys [state acked pending]}]
  (lazy-cat (when (some? state) [(whole state)]) (vals acked) (vals pending)))

(defn restore
  "Put back a view of subscription `id` saved earlier (see `view`), e.g.
   from a `Store` after a restart. Changes made from then on, through any
   subscription, carry no stamp that this client used in what the view
   holds, its pending changes included (see `change`)."
  [c id v]
  (remember (sg.flybot.lasagna.sync.client-view/restore c id v)
            (held-deltas
              (fn [state]
                (slice (:sg.flybot.lasagna.sync/replica c) state [[]]))
              v)))

^:rct/test
(comment
  (= (let [title [:posts {:post/id 1} :title]
           rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :now (constantly 1000)}))
           data {:posts [{:post/id 1 :title "old"}]}
           o {:pattern '{:posts ?all} :mode :replica :data data}
           [reg m0]
             (subscribe (registry {:replica (rep "server") :source data}) :a o)
           [_ m1] (subscribe reg :b o)
           c (reduce receive (client {:replica (rep "me")}) (concat m0 m1))
           [c x] (change
                   c
                   :a
                   1
                   (update (replica-data c :a) :posts assoc {:post/id 1} nil))
           [_ y] (change c :b 2 (assoc-in (replica-data c :b) title "new"))
           stamps (fn [m] (set (map (juxt :hlc :actor) (vals (:delta m)))))]
       {:some-each [(boolean (seq (stamps x))) (boolean (seq (stamps y)))]
        :shared (count (filter (stamps x) (stamps y)))})
     {:some-each [true true] :shared 0})
  ;=> true
  (= (let [likes [:posts {:post/id 1} :likes]
           rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :types '{[:posts ?_ :likes] :counter}
                    :now (constantly 1000)}))
           data {:posts [{:post/id 1 :likes 0}]}
           [_ m0] (subscribe
                    (registry {:replica (rep "server") :source data})
                    :a
                    {:pattern '{:posts ?all} :mode :replica :data data})
           c (reduce receive (client {:replica (rep "me")}) m0)
           [c x] (change c :a 1 (update-in (replica-data c :a) likes + 5))
           c (receive c
                      {:type :reject
                       :sub :a
                       :change-id 1
                       :error {:type :refused :message "no"}})
           [_ y] (change c :a 2 (update-in (replica-data c :a) likes + 3))
           tags (fn [m] (set (keys (get-in m [:delta likes :counter]))))]
       {:tags-each [(count (tags x)) (count (tags y))]
        :shared (count (filter (tags x) (tags y)))})
     {:tags-each [1 1] :shared 0})
  ;=> true
  (= (let [likes [:posts {:post/id 1} :likes]
           rep (fn [a]
                 ((requiring-resolve 'sg.flybot.lasagna.sync.lww/replica)
                   {:actor a
                    :collections {[:posts] :post/id}
                    :types '{[:posts ?_ :likes] :counter}
                    :now (constantly 1000)}))
           db (atom {:posts [{:post/id 1 :likes 0}]})
           data (fn [] @db)
           o {:pattern '{:posts ?all} :mode :replica :data data}
           [reg m0]
             (subscribe (registry {:replica (rep "server") :source data}) :a o)
           c (reduce receive (client {:replica (rep "me")}) m0)
           [c x] (change c :a 1 (update-in (replica-data c :a) likes inc))
           c (forget c :a)
           [reg m1] (subscribe reg :a o)
           c (reduce receive c m1)
           [c y] (change c :a 2 (update-in (replica-data c :a) likes inc))
           step (fn [[reg c] m]
                  (let [{p :proposal} (propose reg (:sub m) m)]
                    (doseq [q (:paths p)]
                      (swap! db assoc-in
                        [:posts 0 :likes]
                        (get-path (:after p) q nil)))
                    (let [[reg out] (commit reg p)]
                      [reg (reduce receive c out)])))
           [_ c] (reduce step [reg c] [x y])]
       {:stored (get-in @db [:posts 0 :likes])
        :shown (get-path (replica-data c :a) likes nil)})
     {:stored 2 :shown 2})
  ;=> true
)

(def forget
  "`sg.flybot.lasagna.sync.client-view/forget`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.client-view/forget)

(def stale
  "`sg.flybot.lasagna.sync.client-view/stale`, which answers for it; here for those who call it here."
  sg.flybot.lasagna.sync.client-view/stale)
