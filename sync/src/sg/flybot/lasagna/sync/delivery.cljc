(ns sg.flybot.lasagna.sync.delivery
  "What the client of a `:replica` subscription is sent, so that it holds exactly what its own tree shows under its read-set: a snapshot, or what brings it from what it holds to what the tree shows now, and what the registry then knows of it. It knows no `Replica`: it is given `fns`, the functions of one, `{:initial :merged :edit :data :touched :part :restricted}`, and a registry whose canonical states are already up to date, and answers registries and messages. It reads the subscriber's tree and the source, but never changes a canonical state. When something is to be sent, and bringing the canonical states up to date, is decided by its callers, see `sync.canonical` for the latter."
  (:require sg.flybot.lasagna.sync.entity
            sg.flybot.lasagna.sync.canonical
            sg.flybot.lasagna.sync.subscription
            sg.flybot.lasagna.sync.path
            sg.flybot.lasagna.sync.visibility
            sg.flybot.lasagna.sync.evaluation
            sg.flybot.lasagna.sync.value
            sg.flybot.lasagna.sync.message))

(defn- state-of
  "The replica state that holds `delta` alone."
  [fns delta]
  ((:merged fns) ((:initial fns)) delta))

(defn- shown-paths
  "The stored paths that read paths `paths` come to in a subscriber's own tree
   (`shown`, see `sync.visibility/shown-for`)."
  [fns shown paths]
  (sg.flybot.lasagna.sync.entity/shown-paths
    (partial sg.flybot.lasagna.sync.canonical/entity-key fns)
    shown
    paths))

(defn- visible-now
  "What `:replica` subscription `sub` may see now: its canonical state under
   its read-set, or under `paths` of it, cut down to what its own tree shows
   (`shown`), of a query just the entity it finds there (see `shown-paths`).
   `seen` is as for `restrict`, nil to start afresh. Returns `[delta seen]`,
   as `restrict` does."
  ([fns reg sub shown seen] (visible-now fns reg sub (:reads sub) shown seen))
  ([fns reg sub paths shown seen]
   ((:restricted fns)
     ((:part fns)
       (get-in reg (sg.flybot.lasagna.sync.subscription/state-path reg sub))
       (shown-paths fns shown paths))
     shown
     seen)))

(defn owned?
  "Whether what a client holds at `path` (`held-data` is all it holds) is
   within `own`, the paths its subscription reads now. A whole value of which
   only a part is read is not."
  {:examples {[[[:posts]] {:posts {1 "x"}} [:posts 1]] true
              [[[:name]] {:posts {1 "x"}} [:posts 1]] false
              [[[:posts 1 :title]] {:posts {1 "x"}} [:posts 1]] false
              [[[:posts 1 :title]] {:posts {1 {:title "A"}}} [:posts 1]] true
              [[] {:posts {1 "x"}} [:posts 1]] false}}
  [own held-data path]
  (boolean (some #(and (sg.flybot.lasagna.sync.path/overlap? % path)
                       (or (<= (count %) (count path))
                           (map? (sg.flybot.lasagna.sync.path/get-path held-data
                                                                       path
                                                                       nil))))
                 own)))

(defn- keep-untold
  "`target`, the data subscriber `sub` is to hold, with what `held`, the
   replica state it holds, has at the paths where the canonical state is
   behind: the tree shows what the source has there, and sync has not read it
   yet. The old value is not hidden, so it is not removed; the new one is
   pushed once sync reads it. A value the tree shows otherwise than the
   source, e.g. redacted, is hidden. So is what is outside `own`, what the
   subscription reads in its tree now (see `shown-paths` and `owned?`): an
   entity its query no longer finds is not kept, nor a whole value of which it
   now reads a part."
  [fns reg sub own held shown target]
  (let [{:keys [source] :as opts} (:sg.flybot.lasagna.sync/opts reg)
        absent :sg.flybot.lasagna.sync/absent
        canonical (sg.flybot.lasagna.sync.visibility/shown-by
                    ((:data fns)
                      (get-in reg
                              (sg.flybot.lasagna.sync.subscription/state-path
                                reg
                                sub))))
        current (delay (sg.flybot.lasagna.sync.visibility/tree-shown
                         opts
                         (sg.flybot.lasagna.sync.evaluation/from-tree
                           #(sg.flybot.lasagna.sync.evaluation/data-of
                              source))))
        held-data ((:data fns) held)
        untold?
          (fn [path]
            (let [v (shown path absent)]
              (and (owned? own held-data path)
                   (= absent
                      (sg.flybot.lasagna.sync.path/get-path target path absent))
                   (not= absent v)
                   (sg.flybot.lasagna.sync.value/same-value?
                     v
                     (@current path absent))
                   (not (sg.flybot.lasagna.sync.value/same-value?
                          v
                          (canonical path absent))))))]
    (reduce (fn [data path]
              (sg.flybot.lasagna.sync.path/assoc-path
                data
                path
                (sg.flybot.lasagna.sync.path/get-path held-data path nil)))
      target
      (filter untold? ((:touched fns) ((:edit fns) held target))))))

(defn- visible-part
  "What of `delta` the client of `sub` may be sent: what its tree shows
   (`shown`) at `own`, the stored paths its read-set comes to there. Returns
   `[delta seen]`, as `restrict` does."
  [fns sub own shown delta]
  ((:restricted fns)
    (if (= own (set (:reads sub))) delta ((:part fns) (state-of fns delta) own))
    shown
    (:seen sub)))

(defn- whole
  "All that the client of `sub` is to hold now, as `[delta seen]`: what is
   visible, and where the source could not be read, what it holds already with
   `cut` merged. `sent` is what `restrict` returned with `cut`."
  [fns reg sub shown cut sent]
  (let [unread (filterv #(sg.flybot.lasagna.sync.subscription/unread-at? reg %)
                 (:reads sub))
        kept ((:part fns) ((:merged fns) (:held sub) cut) unread)
        [visible seen] (visible-now
                         fns
                         reg
                         sub
                         (into #{} (remove (set unread)) (:reads sub))
                         shown
                         (when (seq unread) sent))]
    [(if (seq unread)
       (sg.flybot.lasagna.sync.canonical/joined fns [visible kept])
       visible) seen]))

(defn- without-unheld
  "`cut` without what it says of paths that neither the client of `sub` holds
   nor `target`, the data it is to hold, has: removals of what it never
   received."
  [fns sub target cut]
  (let [held-data ((:data fns) (:held sub))
        has? (fn [data path]
               (not= :sg.flybot.lasagna.sync/absent
                     (sg.flybot.lasagna.sync.path/get-path
                       data
                       path
                       :sg.flybot.lasagna.sync/absent)))
        paths ((:touched fns) cut)
        told (filterv #(or (has? held-data %) (has? target %)) paths)]
    (if (= (count told) (count paths))
      cut
      ((:part fns) (state-of fns cut) told))))

(defn- holds?
  "Whether replica state `state` is at `after`, whose plain data is
   `plain-after`. Both are compared: plain data does not say which entity it
   is when the id is not read, and a local edit may not see that a counter is
   gone."
  [fns after plain-after state]
  (and (empty? ((:touched fns) ((:edit fns) state after)))
       (sg.flybot.lasagna.sync.value/same-value?
         (sg.flybot.lasagna.sync.evaluation/plain identity ((:data fns) state))
         plain-after)))

(defn- closing-gap
  "What brings the client of `sub` to `after` where `cut` alone, which leaves
   it at `held`, does not: the cells of `full-state` it lacks are added, and
   what it may no longer hold is removed. Where that does not do either
   (`there?` tells of a state), it is `full`, all it is to hold, as a snapshot.
   Returns `{:delta :held}`, with `:snapshot? true` for a snapshot."
  [fns sub {:keys [cut held after there? full full-state]}]
  (let [gap ((:touched fns) ((:edit fns) held after))
        more ((:part fns) full-state gap)
        fix ((:edit fns) ((:merged fns) held more) after)
        d (sg.flybot.lasagna.sync.canonical/joined fns [cut more fix])
        held ((:merged fns) (:held sub) d)]
    (if (there? held)
      {:delta d :held held}
      {:delta full :held full-state :snapshot? true})))

(defn- update-for
  "What brings the client of `:replica` subscription `sub` to what its tree
   shows now, after `delta` was merged into its canonical state. Returns
   `{:delta :held :seen}`, `:held` being the replica state the client then
   has, and `:snapshot? true` when `:delta` is to replace what it holds.

   `delta` is cut down to what the tree shows and the read-set covers, of a
   query just the entity it finds in the tree (see `shown-paths`), without
   removals of what the client does not hold. When that leaves the
   client apart from its tree, because something became visible or hidden,
   or a query finds another entity or none, the canonical cells it lacks are
   added, and removals of what it may no longer hold. A cell that would lose
   to an earlier removal is stamped anew. Where the replica cannot bring a
   value back over a removal (a counter or set of an entity that was hidden),
   it is a snapshot.

   Where the source could not be read (see `sync.subscription/unread-at?`),
   the client keeps what it holds until it is."
  [fns reg sub delta]
  (let [shown (sg.flybot.lasagna.sync.visibility/shown-for
                (:sg.flybot.lasagna.sync/opts reg)
                sub)
        own (shown-paths fns shown (:reads sub))
        [cut sent] (visible-part fns sub own shown delta)
        [full seen] (whole fns reg sub shown cut sent)
        full-state (state-of fns full)
        target ((:data fns) full-state)
        cut (without-unheld fns sub target cut)
        held ((:merged fns) (:held sub) cut)
        after (keep-untold fns reg sub own held shown target)
        plain-after (sg.flybot.lasagna.sync.evaluation/plain identity after)
        there? (partial holds? fns after plain-after)]
    (assoc (if (there? held)
             {:delta cut :held held}
             (closing-gap fns
                          sub
                          {:cut cut
                           :held held
                           :after after
                           :there? there?
                           :full full
                           :full-state full-state}))
      :seen seen)))

(defn update-message
  "The message that tells the client of subscription `id`, at `version`, of
   `update` (see `update-for`): a `:push` with `origin`, the id of the change
   that caused it, if any, or a `:snapshot`, which names no origin."
  {:examples
     {[:s 1 {:delta {:a 1}} nil]
        {:type :push :sub :s :base 1 :version 2 :delta {:a 1}}
      [:s 1 {:delta {:a 1}} :c1]
        {:type :push :sub :s :base 1 :version 2 :delta {:a 1} :origin :c1}
      [:s 4 {:delta {:a 1} :snapshot? true} :c1]
        {:type :snapshot :sub :s :mode :replica :version 5 :delta {:a 1}}}}
  [id version {:keys [delta snapshot?]} origin]
  (if snapshot?
    {:type :snapshot :sub id :mode :replica :version (inc version) :delta delta}
    (cond->
      {:type :push :sub id :base version :version (inc version) :delta delta}
      (some? origin) (assoc :origin origin))))

(defn- delivered
  "The registry once the client of subscription `id` is sent `update` (see
   `update-for`), and the messages that do it: none for an update that changes
   nothing. Returns `[registry messages]`."
  [fns reg id sub {:keys [held seen snapshot? delta] :as update} origin]
  (let [reg (update-in reg
                       [:sg.flybot.lasagna.sync/subs id]
                       assoc
                       :held held
                       :seen seen)]
    (if (and (not snapshot?) (empty? ((:touched fns) delta)))
      [reg []]
      (let [msg (update-message id (:version sub) update origin)]
        [(assoc-in reg
           [:sg.flybot.lasagna.sync/subs id :version]
           (:version msg)) [msg]]))))

(defn- push-to
  "Bring the client of subscription `id` to what its tree shows now, `delta`
   having been merged into its canonical state, which it can affect when
   `hit?`. Returns `[registry messages]`."
  [fns reg id sub delta hit? origin]
  (let [r (sg.flybot.lasagna.sync.evaluation/attempt
            (:sg.flybot.lasagna.sync/opts reg)
            {:sub id}
            #(update-for fns reg sub delta))]
    (cond
      ;; no change to miss: looked at again after the next one
      (and (sg.flybot.lasagna.sync.evaluation/unavailable? r) (not hit?)) [reg
                                                                           []]
      ;; nothing pushed; the client is told, and subscribes again: a
      ;; subscription that missed a push is not resumed, so it gets a
      ;; snapshot once the tree is back
      (sg.flybot.lasagna.sync.evaluation/unavailable? r)
        [(assoc-in reg [:sg.flybot.lasagna.sync/subs id :missed?] true)
         (sg.flybot.lasagna.sync.message/unavailable-msgs sub id (second r))]
      :else (delivered fns reg id sub r origin))))

(defn push
  "Push `deltas`, already merged into the canonical states, `{state-path
   delta}` (see `sync.subscription/state-path`; empty for none), to every
   `:replica` subscription they can affect, each being told of its own
   state's. Those that satisfy `due?` are brought up to date even if they do
   not: what a tree shows can depend on data outside the subscription's
   read-set.

   Each push brings the client to exactly what its own scoped tree now shows
   under its read-set: what the change makes visible is sent whole, with the
   cells withheld earlier, what it hides is removed if it had been sent, and
   nothing is said of what the subscriber never received (see
   `update-for`). Returns `[registry messages]`."
  [fns reg deltas origin due?]
  (let [nothing (sg.flybot.lasagna.sync.canonical/joined fns [])
        paths
          (into {} (map (fn [[at delta]] [at ((:touched fns) delta)])) deltas)]
    (reduce-kv
      (fn [[reg msgs] id sub]
        (let [at (sg.flybot.lasagna.sync.subscription/state-path reg sub)
              hit? (sg.flybot.lasagna.sync.path/affected? (:reads sub)
                                                          (get paths at []))]
          (if (and (sg.flybot.lasagna.sync.subscription/replica? sub)
                   (not (:missed? sub))
                   (or hit? (due? sub)))
            (let [delta (if hit? (get deltas at) nothing)
                  [reg more] (push-to fns reg id sub delta hit? origin)]
              [reg (into msgs more)])
            [reg msgs])))
      [reg []]
      (:sg.flybot.lasagna.sync/subs reg))))

(defn snapshot
  "A snapshot of subscription `id`, which starts what it has been sent
   afresh: `:held` is the replica state its client then has, `:seen` what
   `restrict` returned with it. Throws where the source could not be read, see
   `sync.subscription/source-read!`. Returns `[registry message]`."
  [fns reg id]
  (let [sub (get-in reg [:sg.flybot.lasagna.sync/subs id])]
    (sg.flybot.lasagna.sync.subscription/source-read! reg sub)
    (let [[delta seen] (visible-now fns
                                    reg
                                    sub
                                    (sg.flybot.lasagna.sync.visibility/shown-for
                                      (:sg.flybot.lasagna.sync/opts reg)
                                      sub)
                                    nil)]
      [(update-in reg
                  [:sg.flybot.lasagna.sync/subs id]
                  assoc
                  :seen seen
                  :held (state-of fns delta))
       {:type :snapshot
        :sub id
        :mode :replica
        :version (:version sub)
        :delta delta}])))

(defn snapshot-digest
  "Digest of the data `:replica` subscription `sub` would get in a snapshot
   now. Throws where the source could not be read, as `snapshot` does."
  [fns reg sub]
  (sg.flybot.lasagna.sync.subscription/source-read! reg sub)
  (let [opts (:sg.flybot.lasagna.sync/opts reg)
        [delta _] (visible-now
                    fns
                    reg
                    sub
                    (sg.flybot.lasagna.sync.visibility/shown-for opts sub)
                    nil)]
    (sg.flybot.lasagna.sync.value/digest ((:data fns) (state-of fns delta))
                                         (:handlers opts))))
