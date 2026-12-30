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
   in the set `paths`, and the ones that `reads`, the paths subscriptions
   read, still need. The others no subscription reads any more."
  {:examples {[#{[:posts] [:users]} #{} #{[:posts]}] #{[:posts]}
              [#{[:posts] [:users]} #{[:users]} #{[:posts]}] #{[:posts]
                                                               [:users]}
              [nil #{[:posts]} #{[:posts]}] #{}}}
  [unread paths reads]
  (into #{}
        (filter #(or (contains? paths %)
                     (sg.flybot.lasagna.sync.path/affected? reads [%])))
        unread))

(defn new-subscription
  "A `:replica` subscription as the registry holds it at first, from the
   registry's options, what was asked for, and the paths its pattern reads."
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
  [opts {:keys [pattern data scope retry]} reads]
  (cond-> {:mode :replica
           :pattern pattern
           :data data
           :scope (vec scope)
           :reads reads
           :version 1}
    retry (assoc :retry? true)
    (:history opts) (assoc :history (:history opts))))

(defn read-paths
  "Incorporate the source at `paths` (see `sync.canonical/read-at`), and
   around what changed there (see `sync.canonical/read-around`), except at
   the paths `later`, and push what changed, with `origin`, also to the
   subscriptions that satisfy `due?` (see `sync.delivery/push`; default
   those that read at `paths`). Returns `[registry messages]`."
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
     (let [[reg d] (sg.flybot.lasagna.sync.canonical/read-at fns reg paths)
           [reg d] (sg.flybot.lasagna.sync.canonical/read-around
                     fns
                     reg
                     d
                     (into (set paths) later))]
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

   Each path is read on its own. One that cannot be read, e.g. its database
   failed, is left as it is and unread, for the next time; until then a
   subscription reading there gets `:unavailable` rather than a snapshot of
   a stale or partial state."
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

(defn- first-snapshot
  "The snapshot for subscription `id`, just added. Returns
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
      [(assoc-in reg [:sg.flybot.lasagna.sync/subs id :missed?] true)
       (sg.flybot.lasagna.sync.message/unavailable-msgs
         (get-in reg [:sg.flybot.lasagna.sync/subs id])
         id
         (second r))]
      (let [[reg snap] r] [reg [snap]]))))

(defn subscribed
  "Add the `:replica` subscription `id`, with what was asked for:
   `{:pattern :data :scope :retry}`. Returns `[registry messages]`: what
   reading the source for it brings to others, then its snapshot, or an
   error when the registry has no replica or source."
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
