(ns sg.flybot.lasagna.sync.canonical
  "The canonical states of a registry: how the shared one and those kept apart are brought up to date with the source, and how a client's change is merged into them.

It reads the source, and otherwise only computes: it is given a registry and answers the next one, with what changed as `{state-path delta}`. It sends nothing and looks at no subscriber's tree; what is pushed, and to whom, is decided by its callers.

It does not know `Replica`. What it needs of one is given as `fns`, a map of functions:
- `:initial` of `[]`, the empty state
- `:merged` of `[state delta]`, the state after merging
- `:edit` of `[state after]` or `[state after paths]`, the delta of a local edit
- `:data` of `[state]`, the data of a state
- `:touched` of `[delta]`, the paths a delta touches
- `:part` of `[state paths]`, a delta with what the state has at the paths"
  (:require sg.flybot.lasagna.sync.path
            sg.flybot.lasagna.sync.entity
            sg.flybot.lasagna.sync.evaluation
            sg.flybot.lasagna.sync.subscription))

(defn joined
  "One delta holding what `deltas`, merged in order, come to."
  {:examples
     {[{:initial (constantly {}) :merged merge :part (fn [state _] state)}
       [{:a 1} {:b 2} {:a 3}]]
        {:a 3 :b 2}
      [{:initial (constantly {}) :merged merge :part (fn [state _] state)} []]
        {}}}
  [{:keys [initial merged part]} deltas]
  (part (reduce merged (initial) deltas) [[]]))

(defn join-deltas
  "`{state-path delta}` maps `a` and `b` as one, `b` merged after `a`."
  {:examples
     {[{:initial (constantly {}) :merged merge :part (fn [state _] state)}
       {[:shared] {:x 1}} {[:shared] {:y 2} [:own] {:z 3}}]
        {[:shared] {:x 1 :y 2} [:own] {:z 3}}}}
  [fns a b]
  (merge-with #(joined fns [%1 %2]) a b))

(defn entity-key
  "The path segment `entity` is stored under, when it is put at query `q` of
   what is at `prefix`: its id, e.g. `{:post/id 1}`, in a declared
   collection, else `q` itself. Nil when the entity does not say its id."
  {:examples {[{:initial (constantly {})
                :data identity
                :edit (fn [_ after] after)
                :touched (constantly [[:posts {:post/id 1} :slug]])} [:posts]
               {:slug "x"} {:post/id 1 :slug "x"}]
                {:post/id 1}
              [{:initial (constantly {})
                :data identity
                :edit (fn [_ _] (throw (ex-info "no id" {})))
                :touched (constantly [])} [:posts] {:slug "x"} {:slug "x"}]
                nil}}
  [{:keys [initial data edit touched]} prefix q entity]
  (let [none (initial)]
    (try (some-> (touched (edit none
                                (sg.flybot.lasagna.sync.path/assoc-path
                                  (data none)
                                  (conj prefix q)
                                  entity)))
                 first
                 (nth (count prefix)))
         ;; the replica refuses an entity without an id
         (catch #?(:clj Exception
                   :cljs :default)
           _
           nil))))

(defn- source-reads
  "What source tree `src` has for read path `path`, and what became there of
   the entities it finds in `state`: `sync.entity/source-reads` for the
   replica of `fns`."
  [{:keys [data touched part] :as fns} realize state src path]
  (sg.flybot.lasagna.sync.entity/source-reads
    (partial entity-key fns)
    (fn [prefix q]
      (sg.flybot.lasagna.sync.entity/stored-keys
        (data state)
        (touched (part state [(conj prefix q)]))
        prefix
        q))
    realize
    src
    path))

(defn- inside-value?
  "Is `path` inside a value that `state` stores whole? Replica state holds
   either the whole value or what is below it, not both.
   `sync.entity/inside-value?` for the replica of `fns`."
  [{:keys [data touched part] :as fns} state path]
  (sg.flybot.lasagna.sync.entity/inside-value?
    (partial entity-key fns)
    (data state)
    (fn [] (touched (part state [(vec path)])))
    path))

(defn- read-each
  "Read source tree `src` at each of `paths` on its own. Returns `[found left
   failed]`: what was found and what became of the entities in `state` (see
   `source-reads`), and the paths that could not be read."
  [fns {:keys [realize] :or {realize identity} :as opts} state src paths]
  (let [found-at (fn [path]
                   (sg.flybot.lasagna.sync.evaluation/from-tree
                     #(source-reads fns realize state src path)))]
    (reduce (fn [[found left failed] path]
              (let [r (sg.flybot.lasagna.sync.evaluation/attempt
                        opts
                        {:source #{path}}
                        #(found-at path))]
                (if (sg.flybot.lasagna.sync.evaluation/unavailable? r)
                  [found left (conj failed path)]
                  [(into found (:found r)) (into left (:left r)) failed])))
      [[] [] #{}]
      paths)))

(defn- with-entries
  "`before` with each of `entries`, `[path value]`, put in its place, or
   removed where the value is absent."
  {:examples {[{:a 1 :b 2} [[[:a] 3]]] {:a 3 :b 2} [{:a 1} []] {:a 1}}}
  [before entries]
  (reduce (fn [data [p v]]
            (if (= :sg.flybot.lasagna.sync/absent v)
              (sg.flybot.lasagna.sync.path/remove-path
                data
                (sg.flybot.lasagna.sync.path/whole-around data p))
              (sg.flybot.lasagna.sync.path/assoc-path data p v)))
    before
    entries))

(defn- incorporate
  "Bring `state` up to date with the source at `paths`, each read on its own,
   entities under their id whatever query finds them (see `source-reads`).
   Where one path finds a value whole and another a part of it, it is stored
   whole; a part found alone takes the place of a whole value stored before.
   Returns `[state delta failed]`: delta nil when nothing changed, `failed`
   the paths the source could not be read at (see `evaluation/from-tree`),
   left as they are."
  [{:keys [merged edit data touched] :as fns} {:keys [source] :as opts} state
   paths]
  (let [src (sg.flybot.lasagna.sync.evaluation/attempt
              opts
              {:source (set paths)}
              #(sg.flybot.lasagna.sync.evaluation/from-tree
                 (fn [] (sg.flybot.lasagna.sync.evaluation/data-of source))))]
    (if (sg.flybot.lasagna.sync.evaluation/unavailable? src)
      [state nil (set paths)]
      (let [[found left failed] (read-each fns opts state src paths)
            outer (into #{} (map first) found)
            entries (into left
                          (remove #(sg.flybot.lasagna.sync.path/below? outer
                                                                       (first
                                                                         %)))
                          found)
            before (data state)
            after (with-entries before entries)
            delta (edit state
                        after
                        (map #(sg.flybot.lasagna.sync.path/whole-around before
                                                                        (first
                                                                          %))
                          entries))]
        (if (empty? (touched delta))
          [state nil failed]
          [(merged state delta) delta failed])))))

(defn set-apart
  "Give read-set `reads` a canonical state of its own when one of its paths is
   inside a value the shared state stores whole, for another subscription
   (see `inside-value?`). It starts from `held`, what a client with that
   read-set holds, or empty when nil, and is to be read from the source. No
   path of a read-set is below another, so a state of its own never holds a
   value whole above what it reads. Returns the registry, the same one when
   nothing is to be set apart."
  {:examples {[{} {:sg.flybot.lasagna.sync/apart {#{[:a]} {}}} #{[:a]} nil]
                {:sg.flybot.lasagna.sync/apart {#{[:a]} {}}}
              [{} {} #{} nil] {}}}
  [{:keys [initial] :as fns} reg reads held]
  (if (or (contains? (:sg.flybot.lasagna.sync/apart reg) reads)
          (not-any?
            #(inside-value? fns (:sg.flybot.lasagna.sync/canonical reg) %)
            reads))
    reg
    (assoc-in reg [:sg.flybot.lasagna.sync/apart reads] (or held (initial)))))

(defn- read-state
  "Incorporate the source at `paths` into the canonical state at `at` (see
   `subscription/state-path`). A path below another of them is covered by it,
   and read on its own only when that one cannot be read. Returns `[registry
   delta failed]`: delta nil when nothing changed, `failed` the paths the
   source could not be read at."
  [fns reg at paths]
  (let [opts (:sg.flybot.lasagna.sync/opts reg)]
    (loop [state (get-in reg at)
           delta nil
           unread #{}
           paths (set paths)]
      (if (empty? paths)
        [(assoc-in reg at state) delta unread]
        (let [outer (into #{}
                          (remove #(sg.flybot.lasagna.sync.path/below? paths %))
                          paths)
              [state d failed] (incorporate fns opts state outer)]
          (recur state
                 (if (and delta d) (joined fns [delta d]) (or d delta))
                 (into unread failed)
                 (into #{}
                       (filter #(sg.flybot.lasagna.sync.path/below? failed %))
                       paths)))))))

(defn- with-unread
  "The registry after the source was read at `paths`: of these, only `failed`
   are unread now. What was unread elsewhere stays so."
  {:examples {[{:sg.flybot.lasagna.sync/unread #{[:a]}} [[:a]] #{}] {}
              [{} [[:a] [:b]] #{[:b]}] {:sg.flybot.lasagna.sync/unread #{[:b]}}
              [{:sg.flybot.lasagna.sync/unread #{[:c]}} [[:a]] #{}]
                {:sg.flybot.lasagna.sync/unread #{[:c]}}}}
  [reg paths failed]
  (let [unread (into
                 (reduce disj (set (:sg.flybot.lasagna.sync/unread reg)) paths)
                 failed)]
    (if (seq unread)
      (assoc reg :sg.flybot.lasagna.sync/unread unread)
      (dissoc reg :sg.flybot.lasagna.sync/unread))))

(defn read-at
  "Incorporate the source at `paths` into the shared canonical state, except
   inside a value it stores whole, and into the states kept apart that read
   there. A subscription whose reads turn out to be inside such a value is
   set apart (see `set-apart`). The paths the source cannot be read at stay
   unread, the others are read. Returns `[registry deltas]`, deltas being
   `{state-path delta}` of the states that changed."
  [fns reg paths]
  (let [shared (:sg.flybot.lasagna.sync/canonical reg)
        [reg d failed] (read-state fns
                                   reg
                                   [:sg.flybot.lasagna.sync/canonical]
                                   (remove #(inside-value? fns shared %) paths))
        before (:sg.flybot.lasagna.sync/apart reg)
        reg (reduce #(set-apart fns %1 (:reads %2) (:held %2))
              reg
              (filter sg.flybot.lasagna.sync.subscription/replica?
                (vals (:sg.flybot.lasagna.sync/subs reg))))
        [reg deltas failed]
          (reduce (fn [[reg deltas failed] reads]
                    (let [at [:sg.flybot.lasagna.sync/apart reads]
                          [reg d more] (read-state fns
                                                   reg
                                                   at
                                                   (if (contains? before reads)
                                                     (filter reads paths)
                                                     reads))]
                      [reg (cond-> deltas d (assoc at d)) (into failed more)]))
            [reg (if d {[:sg.flybot.lasagna.sync/canonical] d} {}) failed]
            (keys (:sg.flybot.lasagna.sync/apart reg)))]
    [(with-unread reg paths failed) deltas]))

(defn read-around
  "Incorporate the source wherever the `:replica` subscriptions that `deltas`
   (see `read-at`) can affect read, except at the paths `done` and those that
   are unread. A push shows entities whole, as they are stored, so the
   canonical states may not be behind there. Returns `[registry deltas]`,
   with what changed there in the deltas."
  [{:keys [touched] :as fns} reg deltas done]
  (loop [reg reg
         deltas deltas
         done (into (set done) (:sg.flybot.lasagna.sync/unread reg))]
    (let [changed (into [] (mapcat touched) (vals deltas))
          more (into #{}
                     (comp (filter sg.flybot.lasagna.sync.subscription/replica?)
                           (filter #(sg.flybot.lasagna.sync.path/affected?
                                      (:reads %)
                                      changed))
                           (mapcat :reads)
                           (remove done))
                     (vals (:sg.flybot.lasagna.sync/subs reg)))]
      (if (empty? more)
        [reg deltas]
        (let [[reg ds] (read-at fns reg more)]
          (recur reg (join-deltas fns deltas ds) (into done more)))))))

(defn merge-change
  "Merge `delta`, a change from subscription `id`, into the canonical state of
   that subscription, and into each other one what of it fits there: what is
   not inside a value stored whole and, in a state kept apart, is at or below
   its reads. The rest reaches those from the source. Returns `[registry
   deltas]`, as `read-at` does."
  {:examples {[{:initial (constantly {})
                :merged merge
                :data identity
                :touched (constantly [])
                :part (fn [state _] state)}
               {:sg.flybot.lasagna.sync/canonical {}} :s {}]
                [{:sg.flybot.lasagna.sync/canonical {}} {}]}}
  [{:keys [initial merged touched part] :as fns} reg id delta]
  (let [own (some->> (get-in reg [:sg.flybot.lasagna.sync/subs id])
                     (sg.flybot.lasagna.sync.subscription/state-path reg))
        paths (touched delta)
        whole (merged (initial) delta)]
    (reduce (fn [[reg deltas] [k reads :as at]]
              (let [state (get-in reg at)
                    fits? (fn [path]
                            (and (or (= :sg.flybot.lasagna.sync/canonical k)
                                     (contains? reads path)
                                     (sg.flybot.lasagna.sync.path/below? reads
                                                                         path))
                                 (not (inside-value? fns state path))))
                    all? (or (= own at) (every? fits? paths))
                    fitting (if all? delta (part whole (filterv fits? paths)))
                    fitting-paths (touched fitting)]
                ;; a slice also holds what is above its paths, which may not fit
                (if (or (empty? fitting-paths)
                        (not (or all? (every? fits? fitting-paths))))
                  [reg deltas]
                  [(assoc-in reg at (merged state fitting))
                   (assoc deltas at fitting)])))
      [reg {}]
      (cons [:sg.flybot.lasagna.sync/canonical]
            (map #(vector :sg.flybot.lasagna.sync/apart %)
              (keys (:sg.flybot.lasagna.sync/apart reg)))))))
