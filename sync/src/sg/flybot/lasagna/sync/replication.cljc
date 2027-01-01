(ns sg.flybot.lasagna.sync.replication
  "How the `:replica` subscriptions of a registry follow its source: in which order the source is read, the canonical states are brought up to date and what changed is pushed, when one is subscribed, when a change is committed, and when what could not be read before can be read again. It puts together `sync.canonical`, which keeps the canonical states, and `sync.delivery`, which says what a client is sent. It knows no `Replica`: it is given `fns`, the functions of one, as these two are, and a registry, and answers `[registry messages]`. Recording pushes in a history, and `:view` subscriptions, are for its callers."
  (:require sg.flybot.lasagna.sync.path
            sg.flybot.lasagna.sync.canonical
            sg.flybot.lasagna.sync.delivery
            sg.flybot.lasagna.sync.subscription
            sg.flybot.lasagna.sync.evaluation
            sg.flybot.lasagna.sync.message))

(defn still-unread
  "Those of the paths `unread` that are to be read again: the ones at hand,
   in the set `paths`, and the ones that are themselves among `reads`, the
   paths subscriptions read (see `sync.subscription/unread-reads`). The
   others no subscription reads any more: one that only overlaps what others
   read, e.g. a query the source refuses in a collection they read, is not
   kept for them."
  {:examples {[#{[:posts] [:users]} #{} #{[:posts]}] #{[:posts]}
              [#{[:posts] [:users]} #{[:users]} #{[:posts]}] #{[:posts]
                                                               [:users]}
              [nil #{[:posts]} #{[:posts]}] #{}}}
  [unread paths reads]
  (into (sg.flybot.lasagna.sync.subscription/unread-reads unread reads)
        (filter #(contains? paths %))
        unread))

(defn new-subscription
  "A `:replica` subscription as the registry holds it at first, from the
   registry's options, what was asked for, and the paths its pattern reads.
   Its versions are counted from `:start` of what was asked for, an integer
   (default 0): the first is the one after it. The caller chooses it so that
   they differ from those of other subscriptions."
  {:examples {[{} {:pattern '{:a ?a} :data {:a 1}} [[:a]]] {:mode :replica
                                                            :pattern '{:a ?a}
                                                            :data {:a 1}
                                                            :scope []
                                                            :reads [[:a]]
                                                            :version 1}
              [{:history :h}
               {:pattern '{:a ?a} :data {:m {:a 1}} :scope '(:m) :retry true}
               [[:a]]]
                {:mode :replica
                 :pattern '{:a ?a}
                 :data {:m {:a 1}}
                 :scope [:m]
                 :reads [[:a]]
                 :version 1
                 :retry? true
                 :history :h}}}
  [opts {:keys [pattern data scope retry start] :or {start 0}} reads]
  (cond-> {:mode :replica
           :pattern pattern
           :data data
           :scope (vec scope)
           :reads reads
           :version (inc start)}
    retry (assoc :retry? true)
    (:history opts) (assoc :history (:history opts))))

(defn failed-now
  "The paths a reading of the source at the set `paths` failed at, from what
   was unread `before` and is unread `after` it (sets, or nil): those of
   `paths` that are unread, and those that became unread around them. What was
   unread before and not read now says nothing new."
  {:examples {[nil #{[:posts]} #{[:posts]}] #{[:posts]}
              [#{[:posts]} #{[:posts]} #{[:posts]}] #{[:posts]}
              [#{[:users]} #{[:posts] [:users]} #{[:posts]}] #{[:posts]}
              [nil #{[:blog]} #{[:posts]}] #{[:blog]}
              [#{[:posts]} nil #{[:posts]}] #{}}}
  [before after paths]
  (into #{}
        (filter #(or (contains? paths %) (not (contains? before %))))
        after))

(defn in-doubt
  "Those of the paths `reads` that may fail as well, since the source could
   not be read at the paths `failed`, a set: the ones that overlap one of
   these and are not in the set `tried`. Only reading them tells a query that
   is refused, where they can be read, from an outage, where they cannot."
  {:examples {[#{[:posts {:slug "a"}]} #{[:posts] [:users] [:posts {:slug "a"}]}
               #{[:posts {:slug "a"}]}]
                #{[:posts]}
              [#{[:posts]} #{[:posts] [:posts {:post/id 1}]} #{[:posts]}]
                #{[:posts {:post/id 1}]}
              [#{[:blog :name]} #{[:blog :posts]} #{}] #{}
              [#{} #{[:posts]} #{}] #{}
              [#{[:posts]} #{} #{}] #{}}}
  [failed reads tried]
  (into #{}
        (filter #(and (not (contains? tried %))
                      (sg.flybot.lasagna.sync.path/affected? #{%} failed)))
        reads))

(defn held-back
  "Those of the set `paths` that are to be read after the others: the ones in
   `unread` (a set, or nil) that are below another of `paths`. Read together
   with that one they count as covered by it, and a query the source refuses
   would pass for read: only its own read may say so."
  {:examples {[#{[:posts] [:posts {:slug "a"}]} #{[:posts {:slug "a"}]}]
                #{[:posts {:slug "a"}]}
              [#{[:posts] [:posts {:slug "a"}]}
               #{[:posts] [:posts {:slug "a"}]}]
                #{[:posts {:slug "a"}]}
              [#{[:posts] [:posts {:slug "a"}]} nil] #{}
              [#{[:users] [:posts {:slug "a"}]} #{[:posts {:slug "a"}]}] #{}
              [#{} nil] #{}}}
  [paths unread]
  (into #{}
        (filter #(and (contains? unread %)
                      (sg.flybot.lasagna.sync.path/below? paths %)))
        paths))

(defn- read-with-doubted
  "Incorporate the source at `paths` and around what changed there, except at
   the paths `later`, in rounds. What was unread below another path is read
   in a round after it (see `held-back`). Where the source cannot be read,
   the paths of other `:replica` subscriptions that this puts in doubt (see
   `in-doubt`) are read next, until none is left: each is then unread only if
   it cannot be read itself. Returns `[registry deltas]`, as
   `sync.canonical/read-at` does."
  [fns reg paths later]
  (loop [reg reg
         deltas {}
         pending (set paths)
         tried (into (set paths) later)]
    (let [before (:sg.flybot.lasagna.sync/unread reg)
          held (held-back pending before)
          paths (reduce disj pending held)
          [reg d] (sg.flybot.lasagna.sync.canonical/read-at fns reg paths)
          [reg d] (sg.flybot.lasagna.sync.canonical/read-around fns reg d tried)
          deltas (sg.flybot.lasagna.sync.canonical/join-deltas fns deltas d)
          after (:sg.flybot.lasagna.sync/unread reg)
          pending (into held
                        (in-doubt
                          (failed-now before after paths)
                          (sg.flybot.lasagna.sync.subscription/replica-reads
                            reg)
                          (into tried after)))]
      (if (empty? pending)
        [reg deltas]
        (recur reg deltas pending (into tried pending))))))

(defn read-paths
  "Incorporate the source at `paths` (see `sync.canonical/read-at`), and
   around what changed there (see `sync.canonical/read-around`), except at
   the paths `later`, and push what changed, with `origin`, also to the
   subscriptions that satisfy `due?` (see `sync.delivery/push`; default
   those that read at `paths`). Where the source cannot be read, the paths
   others read that overlap it are read as well, to know whether they can go
   on (see `in-doubt`). Returns `[registry messages]`."
  {:examples {[{} {:sg.flybot.lasagna.sync/subs {}} [] :c1]
                [{:sg.flybot.lasagna.sync/subs {}} []]
              [{} {:sg.flybot.lasagna.sync/subs {}} nil nil nil #{[:posts]}]
                [{:sg.flybot.lasagna.sync/subs {}} []]}}
  ([fns reg paths origin]
   (read-paths fns
               reg
               paths
               origin
               #(sg.flybot.lasagna.sync.path/affected? (:reads %) paths)
               nil))
  ([fns reg paths origin due? later]
   (if (empty? paths)
     [reg []]
     (let [[reg d] (read-with-doubted fns reg paths later)]
       (sg.flybot.lasagna.sync.delivery/push fns reg d origin due?)))))

(defn- read-earlier
  "Read the source where it could not be read before, except at `paths`,
   and push what changed, without an origin: the change at hand did not
   cause it. An unread path no subscription reads any more is dropped.
   Returns `[registry messages]`."
  [fns reg paths]
  (let [paths (set paths)
        unread (still-unread (:sg.flybot.lasagna.sync/unread reg)
                             paths
                             (sg.flybot.lasagna.sync.subscription/replica-reads
                               reg))
        reg (if (seq unread)
              (assoc reg :sg.flybot.lasagna.sync/unread unread)
              (dissoc reg :sg.flybot.lasagna.sync/unread))
        earlier (remove paths unread)]
    (read-paths fns
                reg
                earlier
                nil
                #(sg.flybot.lasagna.sync.path/affected? (:reads %) earlier)
                paths)))

(defn read-source
  "Bring the canonical state up to date with the source at `paths`, and at
   those it could not be read at before (see `read-earlier`), and push what
   changed, also to the subscriptions that satisfy `due?` (see
   `sync.delivery/push`; default none). Returns `[registry messages]`.

   One path that cannot be read, e.g. its database failed or its collection
   refuses the query, is left as it is and unread, for the next time; until
   then a subscription that reads that very path gets `:unavailable` rather
   than a snapshot of a stale or partial state. The paths others read that
   overlap it are then read as well (see `read-paths`): those whose own paths
   can be read go on."
  {:examples {[{} {:sg.flybot.lasagna.sync/subs {}} [] nil]
                [{:sg.flybot.lasagna.sync/subs {}} []]
              [{}
               {:sg.flybot.lasagna.sync/subs {}
                :sg.flybot.lasagna.sync/unread #{[:posts]}} nil nil]
                [{:sg.flybot.lasagna.sync/subs {}} []]}}
  ([fns reg paths origin] (read-source fns reg paths origin (constantly false)))
  ([fns reg paths origin due?]
   (let [[reg m0] (read-earlier fns reg paths)
         [reg m1] (read-paths fns reg paths origin due? nil)]
     [reg (into m0 m1)])))

(defn catch-up
  "A snapshot for each `:replica` subscription that missed a push or its
   first snapshot and whose client does not retry (see
   `sync.message/unavailable-msgs`), once its tree builds again. A client
   that retries subscribes again by itself. Takes and returns
   `[registry messages]`."
  {:examples {[{} [{:sg.flybot.lasagna.sync/subs {}} []]]
                [{:sg.flybot.lasagna.sync/subs {}} []]
              [{}
               [{:sg.flybot.lasagna.sync/subs {:s {:missed? true :retry? true}}}
                [{:type :ack :sub :s :change-id 1}]]]
                [{:sg.flybot.lasagna.sync/subs {:s {:missed? true
                                                    :retry? true}}}
                 [{:type :ack :sub :s :change-id 1}]]}}
  [fns [reg msgs]]
  (reduce-kv
    (fn [[reg msgs] id sub]
      ;; a detached one is checked by its digest when it resumes
      (if (or (not (:missed? sub)) (:retry? sub) (:detached-at sub))
        [reg msgs]
        (let [r (sg.flybot.lasagna.sync.evaluation/attempt
                  (:sg.flybot.lasagna.sync/opts reg)
                  {:sub id}
                  #(sg.flybot.lasagna.sync.delivery/snapshot
                     fns
                     (update-in reg
                                [:sg.flybot.lasagna.sync/subs id :version]
                                inc)
                     id))]
          (if (sg.flybot.lasagna.sync.evaluation/unavailable? r)
            [reg msgs]
            (let [[reg snap] r]
              [(update-in reg [:sg.flybot.lasagna.sync/subs id] dissoc :missed?)
               (conj msgs snap)])))))
    [reg msgs]
    (:sg.flybot.lasagna.sync/subs reg)))

(defn- read-for
  "Make room in the canonical states for a new subscription reading the
   paths `reads`, and read the source there. Returns `[registry messages]`."
  [fns reg reads]
  (let [[reg m0]
          (read-source
            fns
            (sg.flybot.lasagna.sync.canonical/set-apart fns reg reads nil)
            reads
            nil)
        ;; what others read may only now be found to be a whole value
        ;; around these reads
        parted (sg.flybot.lasagna.sync.canonical/set-apart fns reg reads nil)
        [reg m1] (if (identical? parted reg)
                   [reg []]
                   (read-source fns parted reads nil))]
    [reg (into m0 m1)]))

(defn- not-yet-sent
  "The subscription `sub`, just added, whose first snapshot could not be
   sent: as if it missed a push, and holding the number before its first
   version, since it has given none yet. Whatever sends the snapshot later
   counts on by one, so the first version its client gets is still the first
   one of the subscription."
  {:examples {[{:version 7}] {:version 6 :missed? true}
              [{:version 0}] {:version -1 :missed? true}
              [{:mode :replica :version 1 :retry? true}]
                {:mode :replica :version 0 :retry? true :missed? true}}}
  [sub]
  (-> sub
      (update :version dec)
      (assoc :missed? true)))

(defn- first-snapshot
  "The snapshot for subscription `id`, just added. Where it cannot be made
   yet, the subscription stays without one (see `not-yet-sent`). Returns
   `[registry messages]`."
  [fns reg id]
  (let [r (sg.flybot.lasagna.sync.evaluation/attempt
            (:sg.flybot.lasagna.sync/opts reg)
            {:sub id}
            #(sg.flybot.lasagna.sync.delivery/snapshot fns reg id))]
    (if (sg.flybot.lasagna.sync.evaluation/unavailable? r)
      ;; subscribed, with no snapshot sent: as if it missed a push. The
      ;; changes its client resends are answered :unavailable, not
      ;; refused as unknown, and its next subscribe gets a snapshot
      [(update-in reg [:sg.flybot.lasagna.sync/subs id] not-yet-sent)
       (sg.flybot.lasagna.sync.message/unavailable-msgs
         (get-in reg [:sg.flybot.lasagna.sync/subs id])
         id
         (second r))]
      (let [[reg snap] r] [reg [snap]]))))

(defn subscribed
  "Add the `:replica` subscription `id`, with what was asked for:
   `{:pattern :data :scope :retry :start}`, where `:start` is the integer its
   versions are counted from, chosen by the caller so that they differ from
   those of other subscriptions (see `new-subscription`). Returns
   `[registry messages]`: what reading the source for it brings to others,
   then its snapshot, or an error when the registry has no replica or
   source."
  {:examples
     {[{} {:sg.flybot.lasagna.sync/opts {} :sg.flybot.lasagna.sync/subs {}} :s
       {:pattern '{:a ?a} :data {:a 1}}]
        [{:sg.flybot.lasagna.sync/opts {} :sg.flybot.lasagna.sync/subs {}}
         [{:type :error
           :sub :s
           :error
             {:type :no-replica
              :message
                "The registry needs :replica and :source for :replica subscriptions"}}]]}}
  [fns reg id {:keys [pattern] :as asked}]
  (let [opts (:sg.flybot.lasagna.sync/opts reg)]
    (if-not (and (:replica opts) (contains? opts :source))
      [reg
       [(sg.flybot.lasagna.sync.message/error-msg
          id
          (:error
            (sg.flybot.lasagna.sync.evaluation/error
              :no-replica
              "The registry needs :replica and :source for :replica subscriptions")))]]
      (let [reads (sg.flybot.lasagna.sync.path/reads pattern opts)
            [reg msgs] (read-for fns reg reads)
            [reg more] (first-snapshot fns
                                       (assoc-in reg
                                         [:sg.flybot.lasagna.sync/subs id]
                                         (new-subscription opts asked reads))
                                       id)]
        [reg (into msgs more)]))))

(defn committed
  "Merge an accepted proposal into the canonical states, read the source
   again at its paths and where `:replica` subscriptions read, push what
   changed to each of them, and ack the change. Returns
   `[registry messages]`."
  [fns reg {:keys [sub change-id delta paths]}]
  (let [;; what could not be read before is read last, without the origin
        earlier (reduce disj (set (:sg.flybot.lasagna.sync/unread reg)) paths)
        now (reduce disj
              (into (sg.flybot.lasagna.sync.subscription/replica-reads reg)
                    paths)
              earlier)
        [reg deltas]
          (sg.flybot.lasagna.sync.canonical/merge-change fns reg sub delta)
        ;; read before anything is pushed: a push shows entities whole, as
        ;; they are stored
        [reg stored] (sg.flybot.lasagna.sync.canonical/read-at fns reg now)
        [reg m1]
          (sg.flybot.lasagna.sync.delivery/push
            fns
            reg
            (sg.flybot.lasagna.sync.canonical/join-deltas fns deltas stored)
            change-id
            (constantly true))
        [reg m2] (read-earlier fns reg now)]
    (catch-up fns
              [reg
               (-> m1
                   (into m2)
                   (conj {:type :ack :sub sub :change-id change-id}))])))
