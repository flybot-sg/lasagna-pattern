(ns sg.flybot.lasagna.sync.canonical
  "The canonical states of a registry: how the shared one and those kept apart are brought up to date with the source, and how a client's change is merged into them.

It reads the source, and otherwise only computes: it is given a registry and answers the next one, with what changed as `{state-path delta}`. It sends nothing and looks at no subscriber's tree; what is pushed, and to whom, is decided by its callers.

A path whose value the replica cannot hold, e.g. nil at a counter, is treated as one that the source cannot be read at: it is left as it is, reported and unread, and the other paths are read.

It does not know `Replica`. What it needs of one is given as `fns`, a map of functions:
- `:initial` of `[]`, the empty state
- `:merged` of `[state delta]`, the state after merging
- `:edit` of `[state after]` or `[state after paths]`, the delta of a local edit
- `:read` of `[state after paths known?]`, the delta of what the source has. Where that has a value that cannot be held, it throws as a tree that cannot be read does (see `evaluation/from-tree`)
- `:narrowed` of `[state paths]`, a delta with what a state of its own for the paths starts from, or nil
- `:data` of `[state]`, the data of a state
- `:touched` of `[delta]`, the paths a delta touches
- `:part` of `[state paths]`, a delta with what the state has at the paths"
  (:require sg.flybot.lasagna.sync.path
            sg.flybot.lasagna.sync.entity
            sg.flybot.lasagna.sync.evaluation
            sg.flybot.lasagna.sync.subscription
            sg.flybot.lasagna.sync.value))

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

(defn- key-by-edit
  "The path segment that an edit putting `entity` at query `q` of what is at
   `prefix` stores it under; nil when the replica refuses that edit, e.g. of
   an entity without an id."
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
         (catch #?(:clj Exception
                   :cljs :default)
           _
           nil))))

(defn entity-key
  "The path segment `entity` is stored under, when it is put at query `q` of
   what is at `prefix`: its id, e.g. `{:post/id 1}`, in a declared
   collection, else `q` itself. Nil when the entity does not say its id. One
   that the replica refuses whole, e.g. for a counter that is nil, still says
   it by the field that holds it."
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
                nil
              ;; a field that cannot be held does not hide the id
              [{:initial (constantly {})
                :data identity
                :edit (fn [_ after]
                        (let [e (get-in after [:posts {:slug "x"}])]
                          (if (and (:post/id e) (not (contains? e :likes)))
                            e
                            (throw (ex-info "refused" {})))))
                :touched (fn [e] [[:posts (select-keys e [:post/id])]])}
               [:posts] {:slug "x"} {:likes nil :slug "x" :post/id 1}]
                {:post/id 1}}}
  [fns prefix q entity]
  (or (key-by-edit fns prefix q entity)
      (when (map? entity)
        (some (fn [[k v]] (key-by-edit fns prefix q {k v})) entity))))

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
  "Read source tree `src` at each of `paths` on its own. Returns `[reads
   failed]`: for each path that could be read `{:path :found :left}`, what was
   found and what became of the entities in `state` (see `source-reads`), and
   the set of paths that could not be read. What `:realize` throws about the
   process itself, e.g. being out of memory, is no failure of the source and
   is thrown (see `evaluation/call-owned`)."
  [fns {:keys [realize] :or {realize identity} :as opts} state src paths]
  (let [realize-owned
          (fn [v] (sg.flybot.lasagna.sync.evaluation/call-owned realize [v]))
        found-at (fn [path]
                   (sg.flybot.lasagna.sync.evaluation/from-tree
                     #(source-reads fns realize-owned state src path)))]
    (reduce (fn [[reads failed] path]
              (let [r (sg.flybot.lasagna.sync.evaluation/attempt
                        opts
                        {:source #{path}}
                        #(found-at path))]
                (if (sg.flybot.lasagna.sync.evaluation/unavailable? r)
                  [reads (conj failed path)]
                  [(conj reads {:path path :found (:found r) :left (:left r)})
                   failed])))
      [[] #{}]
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

(defn- read-before?
  "Was the source read at path `path` before, `known` being the set of paths
   it was read at, as they are stored and as they were asked for? Reading a
   path reads all that is below it.
   With `before` and `after`, the data held and the data with what the source
   has now: was what differs at `path` changed since an earlier read, and not
   only found by a new one? So it is also
   - in an entity that a known query finds now: had it found it when it was
     read, the entity's own path would be known, and
   - above a known path, also one through a query, whose value is not the same
     in both."
  {:examples
     {[#{[:posts]} [:posts {:post/id 1} :title]] true
      [#{[:posts]} [:posts]] true
      [#{[]} [:posts]] true
      ;; one post was read, the others were not
      [#{[:settings] [:posts {:post/id 2}]} [:posts {:post/id 1} :title]] false
      [#{[:posts {:post/id 2}]} [:posts]] false
      ;; after a restart nothing was read yet
      [#{} [:posts]] false
      [#{} {} {:posts [1]} [:posts]] false
      [#{[:posts]} {} {:posts [1]} [:posts 0]] true
      ;; an item was read, then the whole list: the same, changed,
      ;; with a new field
      [#{[:posts 0]} {:posts {0 :a}} {:posts [:a :b]} [:posts]] false
      [#{[:posts 0]} {:posts {0 :a}} {:posts [:c :b]} [:posts]] true
      [#{[:posts 0]} {:posts {0 {:id 1}}} {:posts [{:id 1 :note :n}]} [:posts]]
        true
      [#{[:ui :theme]} {:ui {:theme :light}} {:ui :off} [:ui]] true
      ;; a change of one item says nothing of another
      [#{[:posts 0]} {:posts {0 :a}} {:posts {0 :c 1 :b}} [:posts 1]] false
      ;; a query was read and did not find this post, which it finds now
      [#{[:posts {:slug "x"}]} {:posts []} {:posts [{:post/id 1 :slug "x"}]}
       [:posts {:post/id 1} :title]]
        true
      [#{[:posts {:slug "x"} :tags 0]} {:posts []}
       {:posts [{:post/id 1 :slug "x" :tags [:a]}]} [:posts {:post/id 1} :tags]]
        true
      ;; another query, or another field, says nothing of it
      [#{[:posts {:slug "y"}]} {:posts []} {:posts [{:post/id 1 :slug "x"}]}
       [:posts {:post/id 1} :title]]
        false
      [#{[:posts {:slug "x"} :title]} {:posts []}
       {:posts [{:post/id 1 :slug "x"}]} [:posts {:post/id 1} :body]]
        false}}
  ([known path]
   (or (contains? known path) (sg.flybot.lasagna.sync.path/below? known path)))
  ([known before after path]
   (let [value-at #(sg.flybot.lasagna.sync.path/get-path
                     %1
                     %2
                     :sg.flybot.lasagna.sync/absent)
         ;; `overlap?` is cheap and rules out most
         finds? #(and (sg.flybot.lasagna.sync.path/overlap? % path)
                      (sg.flybot.lasagna.sync.path/covers? % path {} after))
         changed-below? #(and (< (count path) (count %))
                              (finds? (subvec % 0 (count path)))
                              (not (sg.flybot.lasagna.sync.value/same-value?
                                     (value-at before %)
                                     (value-at after %))))]
     (or (read-before? known path)
         (boolean (some #(or (finds? %) (changed-below? %)) known))))))

(defn- entries-of
  "The `[path value]` entries to store for `reads` (see `read-each`): what
   became of entities no longer found, then what was found. Where one read
   found a value whole and another a part of it, only the whole is stored."
  {:examples {[[]] []
              [[{:path [:a] :found [[[:a] 1]]}]] [[[:a] 1]]
              [[{:path [:a :b] :found [[[:a :b] 1]]}
                {:path [:a] :found [[[:a] {:b 1}]]}]]
                [[[:a] {:b 1}]]
              [[{:path [:p {:slug "x"}]
                 :found [[[:p {:id 2}] {:id 2}]]
                 :left [[[:p {:id 1}] :sg.flybot.lasagna.sync/absent]]}]]
                [[[:p {:id 1}] :sg.flybot.lasagna.sync/absent]
                 [[:p {:id 2}] {:id 2}]]}}
  [reads]
  (let [found (into [] (mapcat :found) reads)
        outer (into #{} (map first) found)]
    (into (into [] (mapcat :left) reads)
          (remove #(sg.flybot.lasagna.sync.path/below? outer (first %)))
          found)))

(defn- source-change
  "What `reads` (see `read-each`) change in `state`, as `{:delta :stored}`:
   the delta that `:read` in `fns` answers, and the paths things are stored
   under. `known` are the paths read before (see `read-before?`). Throws what
   `:read` throws, e.g. for a value that cannot be held."
  {:examples {[{:data identity
                :read (fn [_ after paths _]
                        (select-keys after (map first paths)))} {:a 1 :b 2} #{}
               [{:path [:a] :found [[[:a] 3]]}]]
                {:delta {:a 3} :stored [[:a]]}
              [{:data identity
                :read (fn [_ after paths _]
                        (select-keys after (map first paths)))} {:a 1} #{} []]
                {:delta {} :stored []}}}
  [{:keys [read data]} state known reads]
  (let [entries (entries-of reads)
        stored (mapv first entries)
        before (data state)
        after (with-entries before entries)]
    {:delta (read state
                  after
                  (map #(sg.flybot.lasagna.sync.path/whole-around before %)
                    stored)
                  (partial read-before? known before after))
     :stored stored}))

(defn- change-or-refusal
  "The `source-change` of `reads`, or `{:refusal e}` when `:read` in `fns`
   threw `e` for a value that cannot be held, tagged as a tree that cannot be
   read is (see `evaluation/from-tree`). Anything else it throws is thrown."
  {:examples
     {[{:data identity
        :read (fn [_ after paths _] (select-keys after (map first paths)))}
       {:a 1} #{} [{:path [:a] :found [[[:a] 3]]}]]
        {:delta {:a 3} :stored [[:a]]}
      [{:data identity
        :read (fn [_ _ _ _]
                (throw (ex-info "nil"
                                {:sg.flybot.lasagna.sync/unreadable true})))}
       {:a 1} #{} [{:path [:a] :found [[[:a] nil]]}]]
        (fn [r] (= "nil" (ex-message (:refusal r))))}}
  [fns state known reads]
  (try (source-change fns state known reads)
       (catch #?(:clj Exception
                 :cljs :default)
         e
         (if (:sg.flybot.lasagna.sync/unreadable (ex-data e))
           {:refusal e}
           (throw e)))))

(defn- held-change
  "What those of `reads` whose values the replica can hold change in `state`,
   and which others are refused: `{:change {:delta :stored} :refused [{:path
   :error}]}` (see `source-change`). All are tried together first, and each
   alone only where that is refused. Reads that are refused only together are
   all refused."
  {:examples
     {[{:data identity
        :read (fn [_ after paths _] (select-keys after (map first paths)))}
       {:a 1} #{} [{:path [:a] :found [[[:a] 3]]}]]
        {:change {:delta {:a 3} :stored [[:a]]} :refused []}
      ;; a value that cannot be held stops only its own path
      [{:data identity
        :read (fn [_ after paths _]
                (if (some nil? (vals after))
                  (throw (ex-info "nil"
                                  {:sg.flybot.lasagna.sync/unreadable true}))
                  (select-keys after (map first paths))))} {:a 1} #{}
       [{:path [:a] :found [[[:a] nil]]} {:path [:b] :found [[[:b] 2]]}]]
        (fn [r]
          (= {:change {:delta {:b 2} :stored [[:b]]} :refused [[:a]]}
             (update r :refused (partial mapv :path))))
      ;; refused only together
      [{:data identity
        :read (fn [_ after paths _]
                (if (< 1 (count paths))
                  (throw (ex-info "both"
                                  {:sg.flybot.lasagna.sync/unreadable true}))
                  (select-keys after (map first paths))))} {} #{}
       [{:path [:a] :found [[[:a] 1]]} {:path [:b] :found [[[:b] 2]]}]]
        (fn [r]
          (= {:change {:delta {} :stored []} :refused [[:a] [:b]]}
             (update r :refused (partial mapv :path))))}}
  [fns state known reads]
  (let [change (change-or-refusal fns state known reads)]
    (if-not (:refusal change)
      {:change change :refused []}
      (let [alone (into []
                        (keep (fn [{:keys [path] :as one}]
                                (when-let [e (:refusal (change-or-refusal
                                                         fns
                                                         state
                                                         known
                                                         [one]))]
                                  {:path path :error e})))
                        reads)
            refused (or (not-empty alone)
                        (mapv (fn [{:keys [path]}]
                                {:path path :error (:refusal change)})
                          reads))
            paths (into #{} (map :path) refused)]
        (update (held-change fns
                             state
                             known
                             (filterv #(not (contains? paths (:path %))) reads))
                :refused
                #(into refused %))))))

(defn- report-refused
  "Report each of `refused`, `{:path :error}` (see `held-change`), to the
   `:on-unavailable` fn of `opts`, as a path that cannot be read is (see
   `evaluation/attempt`). Returns nil."
  [opts refused]
  (doseq [{:keys [path error]} refused]
    (sg.flybot.lasagna.sync.evaluation/attempt opts
                                               {:source #{path}}
                                               #(throw error))))

(defn- incorporate
  "Bring `state` up to date with the source at `paths`, each read on its own,
   entities under their id whatever query finds them (see `source-reads`).
   Where one path finds a value whole and another a part of it, it is stored
   whole; a part found alone takes the place of a whole value stored before.
   What the source has is not by itself an edit: the delta is that of `:read`
   in `fns`, a fn of `[state after paths known?]`. `known?` answers whether
   what is at a stored path changed since an earlier read, `known` being the
   paths read before (see `read-before?`).
   Returns `[state delta failed seen]`: delta nil when nothing changed,
   `failed` the paths the source could not be read at (see
   `evaluation/from-tree`) or has a value at that cannot be held (see
   `held-change`), left as they are, `seen` the paths it was read at, also
   where it had nothing: the stored ones, and those of `paths` with the fields
   their queries look at."
  [{:keys [merged touched] :as fns} {:keys [source] :as opts} state known paths]
  (let [src (sg.flybot.lasagna.sync.evaluation/attempt
              opts
              {:source (set paths)}
              #(sg.flybot.lasagna.sync.evaluation/from-tree
                 (fn [] (sg.flybot.lasagna.sync.evaluation/data-of source))))]
    (if (sg.flybot.lasagna.sync.evaluation/unavailable? src)
      [state nil (set paths) []]
      (let [[reads unreadable] (read-each fns opts state src paths)
            {:keys [refused] {:keys [delta stored]} :change}
              (held-change fns state known reads)
            failed (into unreadable (map :path) refused)
            seen (into stored
                       (comp (remove failed)
                             (mapcat
                               sg.flybot.lasagna.sync.path/with-query-fields))
                       paths)]
        (report-refused opts refused)
        (if (empty? (touched delta))
          [state nil failed seen]
          [(merged state delta) delta failed seen])))))

(defn- with-known
  "The registry after the source was read at the paths `paths` into the
   canonical state at `at`: they are known there from now on, those things are
   stored under and the queries that were asked (see `read-before?`). Only the
   widest paths are kept; the same registry when all were known already."
  {:examples
     {[{} [:sg.flybot.lasagna.sync/canonical] [[:posts]]]
        {:sg.flybot.lasagna.sync/known {[:sg.flybot.lasagna.sync/canonical]
                                          #{[:posts]}}}
      ;; a read that failed
      [{} [:sg.flybot.lasagna.sync/canonical] []] {}
      ;; a query, whatever it found
      [{} [:sg.flybot.lasagna.sync/canonical] [[:posts {:slug "x"}]]]
        {:sg.flybot.lasagna.sync/known {[:sg.flybot.lasagna.sync/canonical]
                                          #{[:posts {:slug "x"}]}}}
      ;; what is covered already is not added
      [{:sg.flybot.lasagna.sync/known {[:sg.flybot.lasagna.sync/canonical]
                                         #{[:posts]}}}
       [:sg.flybot.lasagna.sync/canonical] [[:posts {:post/id 1}] [:settings]]]
        {:sg.flybot.lasagna.sync/known {[:sg.flybot.lasagna.sync/canonical]
                                          #{[:posts] [:settings]}}}
      ;; a wider path takes the place of what it covers
      [{:sg.flybot.lasagna.sync/known {[:sg.flybot.lasagna.sync/canonical]
                                         #{[:posts {:post/id 1}] [:settings]}}}
       [:sg.flybot.lasagna.sync/canonical] [[:posts] [:posts {:post/id 2}]]]
        {:sg.flybot.lasagna.sync/known {[:sg.flybot.lasagna.sync/canonical]
                                          #{[:posts] [:settings]}}}
      ;; a state kept apart is read on its own
      [{:sg.flybot.lasagna.sync/known {[:sg.flybot.lasagna.sync/canonical]
                                         #{[:posts]}}}
       [:sg.flybot.lasagna.sync/apart #{[:posts 0]}] [[:posts 0]]]
        {:sg.flybot.lasagna.sync/known
           {[:sg.flybot.lasagna.sync/canonical] #{[:posts]}
            [:sg.flybot.lasagna.sync/apart #{[:posts 0]}] #{[:posts 0]}}}}}
  [reg at paths]
  (let [known (get-in reg [:sg.flybot.lasagna.sync/known at] #{})
        new (remove #(read-before? known %) paths)]
    (if (seq new)
      (let [all (into known new)]
        (assoc-in reg
          [:sg.flybot.lasagna.sync/known at]
          (into #{} (remove #(sg.flybot.lasagna.sync.path/below? all %)) all)))
      reg)))

(defn- forget-dropped
  "The registry without what was known (see `with-known`) of canonical states
   that it no longer has, e.g. one kept apart that was dropped: a new one for
   the same read-set is read afresh."
  {:examples {[{:sg.flybot.lasagna.sync/canonical {}
                :sg.flybot.lasagna.sync/known
                  {[:sg.flybot.lasagna.sync/canonical] #{[:a]}
                   [:sg.flybot.lasagna.sync/apart #{[:a 0]}] #{[:a 0]}}}]
                {:sg.flybot.lasagna.sync/canonical {}
                 :sg.flybot.lasagna.sync/known
                   {[:sg.flybot.lasagna.sync/canonical] #{[:a]}}}
              [{:sg.flybot.lasagna.sync/known
                  {[:sg.flybot.lasagna.sync/apart #{[:a 0]}] #{[:a 0]}}}]
                {}
              [{}] {}}}
  [reg]
  (let [known (into {}
                    (filter (fn [[at _]] (some? (get-in reg at))))
                    (:sg.flybot.lasagna.sync/known reg))]
    (if (seq known)
      (assoc reg :sg.flybot.lasagna.sync/known known)
      (dissoc reg :sg.flybot.lasagna.sync/known))))

(defn set-apart
  "Give read-set `reads` a canonical state of its own when one of its paths is
   inside a value the shared state stores whole, for another subscription
   (see `inside-value?`). It starts from `held`, what a client with that
   read-set holds, or empty when nil, and from what the shared state has at
   `reads` and where their queries lead in it, each value as late as it is
   there: `:narrowed` in `fns`, a fn of `[state paths]`, answers that as a
   delta, or nil. Where the source was read into the shared state is known of
   the new one too (see `with-known`). It is still to be read from the source.
   `past`, by default `reg`, is the registry whose shared state is taken: the
   one before a read that made a value whole still tells its parts apart.
   No path of a read-set is below another, so a state of its own never holds a
   value whole above what it reads. Returns the registry, the same one when
   nothing is to be set apart."
  {:examples {[{} {:sg.flybot.lasagna.sync/apart {#{[:a]} {}}} #{[:a]} nil]
                {:sg.flybot.lasagna.sync/apart {#{[:a]} {}}}
              [{} {} #{} nil] {}}}
  ([fns reg reads held] (set-apart fns reg reads held reg))
  ([{:keys [initial merged narrowed data] :as fns} reg reads held past]
   (if (or (contains? (:sg.flybot.lasagna.sync/apart reg) reads)
           (not-any?
             #(inside-value? fns (:sg.flybot.lasagna.sync/canonical reg) %)
             reads))
     reg
     (let [at [:sg.flybot.lasagna.sync/apart reads]
           shared (:sg.flybot.lasagna.sync/canonical past)
           ;; an entity found by a query is stored under its id
           found #(map first
                    (:found (source-reads fns identity shared (data shared) %)))
           own (into reads (mapcat found) reads)
           state (or held (initial))
           delta (narrowed shared own)
           known (get-in past
                         [:sg.flybot.lasagna.sync/known
                          [:sg.flybot.lasagna.sync/canonical]]
                         #{})]
       (-> (forget-dropped reg)
           (assoc-in at (if delta (merged state delta) state))
           (with-known at
                       (into (filterv #(read-before? known %) own)
                             (filter #(sg.flybot.lasagna.sync.path/below? own
                                                                          %))
                             known)))))))

(defn- read-state
  "Incorporate the source at `paths` into the canonical state at `at` (see
   `subscription/state-path`). A path below another of them is covered by it,
   and read on its own only when that one cannot be read. Where it was read is
   known from the next call on (see `with-known`). Returns `[registry delta
   failed]`: delta nil when nothing changed, `failed` the paths the source
   could not be read at."
  [fns reg at paths]
  (let [opts (:sg.flybot.lasagna.sync/opts reg)
        known (get-in reg [:sg.flybot.lasagna.sync/known at] #{})]
    (loop [state (get-in reg at)
           delta nil
           unread #{}
           stored []
           paths (set paths)]
      (if (empty? paths)
        [(with-known (assoc-in reg at state) at stored) delta unread]
        (let [outer (into #{}
                          (remove #(sg.flybot.lasagna.sync.path/below? paths %))
                          paths)
              [state d failed more] (incorporate fns opts state known outer)]
          (recur state
                 (if (and delta d) (joined fns [delta d]) (or d delta))
                 (into unread failed)
                 (into stored more)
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
   set apart, from what the shared state had before this read (see
   `set-apart`). The paths the source cannot be read at stay unread, the
   others are read. Returns `[registry deltas]`, deltas being `{state-path
   delta}` of the states that changed."
  [fns reg paths]
  (let [past reg
        shared (:sg.flybot.lasagna.sync/canonical reg)
        [reg d failed] (read-state fns
                                   reg
                                   [:sg.flybot.lasagna.sync/canonical]
                                   (remove #(inside-value? fns shared %) paths))
        before (:sg.flybot.lasagna.sync/apart reg)
        reg (reduce #(set-apart fns %1 (:reads %2) (:held %2) past)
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
