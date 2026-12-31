(ns sg.flybot.lasagna.sync.lww
  "Default `Replica`: last-writer-wins per leaf, ordered by hybrid logical
   clock.

   Data is split into leaves: every non-map value, found by walking nested
   maps. An entity map therefore merges attribute by attribute, while a
   vector or set is one value. Each leaf holds a cell
   `{:value v :hlc ts :actor a}`; a removed leaf holds a tombstone
   `{:deleted true :hlc ts :actor a}`. Between two cells for the same path,
   the higher `[hlc actor]` wins. A tombstone also removes the cells below
   its path that are older than it, so removing a map removes all of it.

   State is `{:clock ts :cells trie :data plain-data}`: the cells as a trie
   keyed by path segment, and the data they make. A delta is a map
   `{path cell}`: a fragment of the state's cells, so merging is idempotent,
   commutative and associative. Both are plain data.

   ## Collections

   Declare the paths that hold collections of entities, with their id key:
   `{:collections {[:posts] :post/id}}`. Entities there are stored by id
   (`[:posts {:post/id 1} :title]`), so every entity merges attribute by
   attribute even when the whole collection is read. In `as-data` such a
   collection is an `EntityColl`, which, like a lasagna collection:

   - looks entities up by query: `(get posts {:post/id 1})`, or any query
     map, returning the first match;
   - iterates over its entities, ordered by `:sort` (default: the id);
   - takes edits: `(assoc posts {:post/id 1} entity)` puts an entity,
     `(conj posts entity)` adds one, `(assoc posts query nil)` removes the
     matching entities.

   ## Merge types

   Leaves are last-writer-wins unless declared otherwise with `:types`,
   by path, with `?_` for any one segment:
   `{:types {[:posts ?_ :likes] :counter, [:posts ?_ :tags] :set}}`.

   - `:counter` — a number; concurrent increments and decrements all count.
     Each actor's totals are kept, `{actor {:p ups :n downs}}`, merged by
     maximum.
   - `:set`     — a set; an element added by one replica and removed by
     another at the same time stays (add wins). Each add carries a unique
     tag, and a remove removes only the tags it has seen.

   Deleting the attribute itself is still last-writer-wins against them.

   Values are compared with `sync/same-value?`: byte arrays (`byte[]` on the
   JVM, `Int8Array`/`Uint8Array` in JavaScript), anywhere in a leaf, by
   their bytes, so reading the same bytes again is no edit. Not as ids or
   lookup values, which match by identity: use a string there.

   Limits:
   - Concurrent edits to the same last-writer-wins leaf keep one of them.
   - Collections that are not declared are one leaf.
   - Deleting an entity puts one tombstone on it, which removes every cell
     below it written earlier, including attributes the deleting replica
     never saw; a concurrent, later edit of one attribute brings back an
     entity with only that attribute. A `:counter` brought back this way
     keeps its count from before the delete: its totals are per actor,
     without timestamps, so a merge cannot tell old counts from new ones.
   - A collection's order is its sort key, not the source's order."
  (:require [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.hlc :as hlc]
            [sg.flybot.lasagna.sync.evaluation :as evaluation]
            [sg.flybot.lasagna.sync.path :as path]
            [sg.flybot.lasagna.sync.value :as value]
            [sg.flybot.lasagna.sync.visibility :as visibility]))

;;=============================================================================
;; Entity collections
;;=============================================================================

(defn- id-query? [id-key q]
  (and (map? q) (= 1 (count q)) (contains? q id-key)))

(defn- matches? [q entity]
  (every? (fn [[k v]] (= v (get entity k))) q))

(defn- lookup [id-key sort-fn entities q not-found]
  (cond
    (id-query? id-key q) (get entities q not-found)
    (map? q)             (or (first (filter #(matches? q %) (sort-by sort-fn (vals entities))))
                             not-found)
    :else                not-found))

(defn- put
  "Put `e` into `entities` (`{id-query entity}`) at query `q`: nil removes
   the entities matching `q`, a sequential puts each, a map is keyed by its
   id (or by `q` when it has none)."
  [id-key entities q e]
  (cond
    (nil? e)
    (if (id-query? id-key q)
      (dissoc entities q)
      (into {} (remove (fn [[_ v]] (matches? q v))) entities))

    (sequential? e)
    (reduce #(put id-key %1 nil %2) entities e)

    :else
    (let [id (get e id-key)]
      (cond
        (some? id)           (assoc entities {id-key id} e)
        (id-query? id-key q) (assoc entities q e)
        :else (throw (ex-info "Entity has no id" {:id-key id-key :entity e}))))))

#?(:clj
   (deftype EntityColl [id-key sort-fn entities]
     clojure.lang.ILookup
     (valAt [_ q] (lookup id-key sort-fn entities q nil))
     (valAt [_ q not-found] (lookup id-key sort-fn entities q not-found))

     clojure.lang.Associative
     (containsKey [_ q] (not (identical? ::none (lookup id-key sort-fn entities q ::none))))
     (entryAt [_ q]
       (let [v (lookup id-key sort-fn entities q ::none)]
         (when-not (identical? ::none v)
           (clojure.lang.MapEntry/create q v))))
     (assoc [_ q e] (EntityColl. id-key sort-fn (put id-key entities q e)))
     (count [_] (count entities))
     (cons [_ e] (EntityColl. id-key sort-fn (put id-key entities nil e)))
     (empty [_] (EntityColl. id-key sort-fn {}))
     (equiv [this o]
       (if (instance? EntityColl o)
         (= entities (.-entities ^EntityColl o))
         (and (sequential? o) (= (seq this) (seq o)))))
     (seq [_] (seq (sort-by sort-fn (vals entities))))

     clojure.lang.Counted
     clojure.lang.Sequential

     java.lang.Iterable
     (iterator [this] (clojure.lang.SeqIterator. (seq this)))

     clojure.lang.IHashEq
     (hasheq [this] (hash-ordered-coll this))

     Object
     (equals [this o] (.equiv this o))
     (hashCode [this] (hash-ordered-coll this))
     (toString [this] (pr-str (vec this))))

   :cljs
   (deftype EntityColl [id-key sort-fn entities]
     ILookup
     (-lookup [_ q] (lookup id-key sort-fn entities q nil))
     (-lookup [_ q not-found] (lookup id-key sort-fn entities q not-found))

     IAssociative
     (-contains-key? [_ q] (not (identical? ::none (lookup id-key sort-fn entities q ::none))))
     (-assoc [_ q e] (EntityColl. id-key sort-fn (put id-key entities q e)))

     ICollection
     (-conj [_ e] (EntityColl. id-key sort-fn (put id-key entities nil e)))

     IEmptyableCollection
     (-empty [_] (EntityColl. id-key sort-fn {}))

     ICounted
     (-count [_] (count entities))

     ISeqable
     (-seq [_] (seq (sort-by sort-fn (vals entities))))

     ISequential

     IEquiv
     (-equiv [this o]
       (if (instance? EntityColl o)
         (= entities (.-entities o))
         (and (sequential? o) (= (seq this) (seq o)))))

     IHash
     (-hash [this] (hash-ordered-coll this))

     IPrintWithWriter
     (-pr-writer [this writer opts] (-pr-writer (vec this) writer opts))))

#?(:clj
   (defmethod print-method EntityColl [c ^java.io.Writer w]
     (print-method (vec c) w)))

(defn entity-coll
  "An empty `EntityColl` keyed by `id-key`, iterating in `sort-fn` order
   (default `id-key`)."
  ([id-key]
   (entity-coll id-key id-key))
  ([id-key sort-fn]
   (->EntityColl id-key sort-fn {})))

;;=============================================================================
;; Layout
;;=============================================================================

(defn- assoc-in*
  "`assoc-in` that replaces a non-map value on the way with a map: a later
   write below a value overrides it."
  [m [k & ks] v]
  (let [m (if (map? m) m {})]
    (if ks
      (assoc m k (assoc-in* (get m k) ks v))
      (assoc m k v))))

(defn- entities-map
  "`{id-query entity}` from what a user or source put at a collection path."
  [id-key v]
  (cond
    (instance? EntityColl v) (.-entities ^EntityColl v)
    (map? v)                 (reduce-kv (fn [m q e] (put id-key m q e)) {} v)
    (nil? v)                 nil
    :else                    (put id-key {} nil (vec v))))

(defn- normalize-at
  "The value at `path` as stored: a declared collection becomes
   `{id-query entity}`."
  [collections path v]
  (if-let [id-key (get collections path)]
    (entities-map id-key v)
    v))

(defn- container?
  "Is `v` at `path` walked into rather than stored as one leaf? Non-empty
   maps are; so are the root and declared collections, even when empty."
  [collections path v]
  (and (map? v)
       (or (seq v) (empty? path) (contains? collections path))))

(defn- leaves-of
  "`[[path value] ...]` for the leaves of `v` at `path`."
  [collections path v]
  (let [v (normalize-at collections path v)]
    (if (container? collections path v)
      (mapcat (fn [[k child]] (leaves-of collections (conj path k) child)) v)
      [[path v]])))

(defn- diff-walk
  "`[[path value-or-::gone] ...]` for the leaves that differ between `before`
   (stored data) and `after`. Identical subtrees are skipped, so the cost
   follows what changed, not the size of the data."
  [collections path before after]
  (if (identical? before after)
    nil
    (let [after
            (if (= ::absent after) after (normalize-at collections path after))]
      (cond (identical? before after) nil
            ;; a removed entity is one tombstone, which also removes what this
            ;; replica was never sent of it
            (and (= ::absent after)
                 (not= ::absent before)
                 (seq path)
                 (contains? collections (pop path)))
              [[path ::gone]]
            (and (not= ::absent before)
                 (not= ::absent after)
                 (container? collections path before)
                 (container? collections path after))
              (let [[changes added]
                      (reduce-kv
                        (fn [acc k a]
                          (let [b (get before k ::absent)]
                            (if (identical? a b)
                              acc
                              [(into (acc 0)
                                     (diff-walk collections (conj path k) b a))
                               (cond-> (acc 1) (= ::absent b) inc)])))
                        [[] 0]
                        after)]
                ;; keys only in `before` exist only if the counts say so
                (if (> (count before) (- (count after) added))
                  (into
                    changes
                    (mapcat
                      (fn [[k b]]
                        (when-not (contains? after k)
                          (diff-walk collections (conj path k) b ::absent))))
                    before)
                  changes))
            :else (let [old (if (= ::absent before)
                              {}
                              (into {} (leaves-of collections path before)))
                        new (if (= ::absent after)
                              {}
                              (into {} (leaves-of collections path after)))]
                    (concat (for [[p v] new
                                  :when (not (value/same-value?
                                               v
                                               (get old p ::absent)))]
                              [p v])
                            (for [p (keys old)
                                  :when (not (contains? new p))]
                              [p ::gone])))))))

(defn- diff-at
  "`diff-walk` limited to the subtrees at `paths`, for an `after` that is
   known to differ from `before` only there. Each walk starts at the
   highest point on its path where `before` is not a map, since `after` may
   have replaced a value there with a map."
  [collections before after paths]
  (mapcat (fn [path]
            (let [start (loop [i 0]
                          (let [p (subvec path 0 i)]
                            (if (or (= i (count path))
                                    (not (container?
                                           collections
                                           p
                                           (path/get-path before p ::absent))))
                              p
                              (recur (inc i)))))]
              (diff-walk collections
                         start
                         (path/get-path before start ::absent)
                         (path/get-path after start ::absent))))
    (distinct (map vec paths))))

(defn- wrap-collections
  "Present the declared collections as `EntityColl`s, innermost first. A
   collection is present whenever its parent is."
  [collections sort-fns data]
  (reduce (fn [data [path id-key]]
            (let [parent (if (= 1 (count path)) data (get-in data (pop path)))]
              (if (map? parent)
                (assoc-in* data path (->EntityColl id-key
                                                   (get sort-fns path id-key)
                                                   (or (get-in data path) {})))
                data)))
          data
          (sort-by (comp - count key) collections)))

;;=============================================================================
;; Cells: a trie keyed by path segment
;;=============================================================================

(defn- type-at
  "The merge type declared for `path`, or nil for last-writer-wins."
  [types path]
  (some (fn [[pattern t]]
          (when (and (= (count pattern) (count path))
                     (every? true? (map #(or (= '?_ %1) (= %1 %2)) pattern path)))
            t))
        types))

(defn- entry-order
  "Where the `:counter` entry under key `k` comes in the sum: by the time of
   its change, then actor; a bare actor, which has no time, comes first."
  {:examples {[[[1000 1] "c"]] [[1000 1] "c"]
              [[[1000 0] :server]] [[1000 0] ":server"]
              ["c"] [[0 0] "c"]
              [7] [[0 0] "7"]}}
  [k]
  (if (and (vector? k) (hlc/timestamp? (first k)))
    [(first k) (str (second k))]
    [hlc/zero (str k)]))

(defn- counter-total
  "The number that the `entries` of a `:counter` make. They are summed in the
   order of their changes, not of the map: floating point then rounds the
   same in every replica, and a new change is added last, so that the total
   settles on the value it was made for."
  {:examples {[{}] 0
              [nil] 0
              [{[[1000 0] "c"] {:p 5 :n 0} [[1000 1] "c"] {:p 0 :n 2}}] 3
              [{"c" {:p 3 :n 1} [[1000 0] "c"] {:p 2 :n 0}}] 4
              [{[[3 0] "c"] {:p 0.3 :n 0}
                [[1 0] "c"] {:p 0.1 :n 0}
                [[2 0] "c"] {:p 0.2 :n 0}}]
                (+ 0.1 0.2 0.3)}}
  [entries]
  (reduce +
    0
    (map (fn [[_ {:keys [p n]}]] (- (or p 0) (or n 0)))
      (sort-by (comp entry-order key) entries))))

(defn- present?
  "Is an element with these `ops`, `{:add tags :rem tags}`, in its set? It is
   while an add is not removed. An add of time 0 was only read from the source:
   clients may have seen the element under another tag, from before a restart,
   so any removal at all removes it."
  {:examples {[{:add #{[[5 0] "a"]} :rem #{[[4 0] "b"]}}] true
              [{:add #{[[5 0] "a"]} :rem #{[[5 0] "a"]}}] false
              [{:add #{[[0 0] "s"]}}] true
              [{:add #{[[0 0] "s"]} :rem #{[[5 0] "s"]}}] false
              [{:add #{[[0 0] "s"] [[6 0] "c"]} :rem #{[[5 0] "s"]}}] true
              [{:rem #{[[5 0] "s"]}}] false}}
  [{:keys [add rem]}]
  (boolean (some (fn [[[t] :as tag]]
                   (if (zero? t) (empty? rem) (not (contains? rem tag))))
                 add)))

(defn- cell-value
  [cell]
  (cond (contains? cell :counter) (counter-total (:counter cell))
        (contains? cell :set)
          (set (for [[e ops] (:set cell) :when (present? ops)] e))
        :else (:value cell)))

(defn- cell-order
  "Total order of cells: by hlc, then actor, then shorter path first."
  [[path {:keys [hlc actor]}]]
  [hlc (str actor) (count path)])

(defn- wins?
  "Does cell `a` win over cell `b` for the same path?"
  [a b]
  (pos? (compare [(:hlc a) (str (:actor a))] [(:hlc b) (str (:actor b))])))

(defn- trie-cells
  "`[[path cell] ...]` for every cell in trie `node`, which sits at `path`."
  [node path]
  (when (map? node)
    (cond->> (mapcat (fn [[k child]]
                       (when-not (= ::cell k)
                         (trie-cells child (conj path k))))
                     node)
      (contains? node ::cell) (cons [path (::cell node)]))))

(defn- latest
  "The latest of `times`, timestamps or nil, or nil when there is none."
  {:examples {[[[1 0] nil [2 1] [2 0]]] [2 1] [[nil]] nil [[]] nil}}
  [times]
  (last (sort (remove nil? times))))

(defn- entries-after
  "Those of a counter's `entries` made after time `t`; all when it is nil. An
   entry under a bare actor has no time, so it counts as older than any."
  {:examples
     {[nil {"c" {:p 1 :n 0}}] {"c" {:p 1 :n 0}}
      [[5 0] {"c" {:p 1 :n 0} [[5 0] "c"] {:p 2 :n 0} [[5 1] "c"] {:p 3 :n 0}}]
        {[[5 1] "c"] {:p 3 :n 0}}}}
  [t entries]
  (if (nil? t)
    entries
    (into {}
          (filter (fn [[k _]] (pos? (compare (first (entry-order k)) t))))
          entries)))

(defn- merge-entry
  "One `:counter` entry from two under the same key: the larger ups and
   downs, and every time either was made `:after`."
  {:examples {[{:p 3 :n 1} {:p 2 :n 4}] {:p 3 :n 4}
              [{:p 1 :n 0 :after #{[4 0]}} {:p 1 :n 0}]
                {:p 1 :n 0 :after #{[4 0]}}
              [{:p 1} nil] {:p 1 :n 0}}}
  [a b]
  (let [after (into (or (:after a) #{}) (:after b))]
    (cond-> {:p (max (:p a 0) (:p b 0)) :n (max (:n a 0) (:n b 0))}
      (seq after) (assoc :after after))))

(defn- merge-counters
  "The `:counter` of cells `a` and `b` merged, with the later `:since`, up to
   which no entry of either counts any more."
  {:examples {[{:counter {[[1 0] "s"] {:p 5 :n 0}}}
               {:counter {[[2 0] "c"] {:p 1 :n 0}}}]
                {:counter {[[1 0] "s"] {:p 5 :n 0} [[2 0] "c"] {:p 1 :n 0}}}
              [{:counter {[[1 0] "s"] {:p 5 :n 0}}}
               {:counter {[[5 0] "c"] {:p 1 :n 0}} :since [4 0]}]
                {:counter {[[5 0] "c"] {:p 1 :n 0}} :since [4 0]}}}
  [a b]
  (let [since (latest [(:since a) (:since b)])]
    (cond-> {:counter (entries-after
                        since
                        (merge-with merge-entry (:counter a) (:counter b)))}
      since (assoc :since since))))

(defn- merge-cell
  "Merge two cells for the same path. Two counters or two sets merge their
   contents, stamped with the later of the two; anything else is
   last-writer-wins."
  [current cell]
  (let [later (if (or (nil? current) (wins? cell current)) cell current)]
    (cond (nil? current) cell
          (and (contains? current :counter) (contains? cell :counter))
            (merge (dissoc later :since) (merge-counters current cell))
          (and (contains? current :set) (contains? cell :set))
            (assoc later
              :set (merge-with (fn [a b]
                                 {:add (into (or (:add a) #{}) (:add b))
                                  :rem (into (or (:rem a) #{}) (:rem b))})
                               (:set current)
                               (:set cell)))
          :else later)))

(defn- merge-cells
  "Merge `delta` into `trie`. Returns `[trie changed-paths]`."
  [trie delta]
  (reduce-kv (fn [[trie changed] path cell]
               (let [path (vec path)
                     current (get-in trie (conj path ::cell))
                     merged (merge-cell current cell)]
                 (if (value/same-value? merged current)
                   [trie changed]
                   [(assoc-in trie (conj path ::cell) merged)
                    (conj changed path)])))
             [trie []]
             delta))

(defn- top-with-cell
  "The topmost path on `path`'s spine that holds a cell, or `path`: the
   subtree to rebuild when a cell at `path` changes, since a cell above can
   override what is below."
  [trie path]
  (loop [i 0]
    (if (> i (count path))
      path
      (let [p (subvec path 0 i)]
        (if (contains? (get-in trie p) ::cell)
          p
          (recur (inc i)))))))

(defn- dissoc-in*
  "`v` without what is at `rel`, and without the maps that leaves empty;
   `::none` when nothing is left."
  [v rel]
  (cond
    (empty? rel)                        ::none
    (not (map? v))                      v
    (not (contains? v (first rel)))     v
    :else
    (let [[k & more] rel
          child      (if more (dissoc-in* (get v k) more) ::none)
          v          (if (= ::none child) (dissoc v k) (assoc v k child))]
      (if (empty? v) ::none v))))

(defn- removed-at
  "When something above `path` was last removed: the time of the latest
   tombstone there in `trie`, or nil. One at `path` itself does not count."
  {:examples {[{:a {::cell {:deleted true :hlc [3 0]}}} [:a :b]] [3 0]
              [{:a {::cell {:deleted true :hlc [3 0]}}} [:a]] nil
              [{::cell {:deleted true :hlc [4 0]}
                :a {::cell {:deleted true :hlc [3 0]}}} [:a :b]]
                [4 0]
              [{:a {::cell {:value 1 :hlc [3 0]}}} [:a :b]] nil
              [{} []] nil}}
  [trie path]
  (latest (for [i (range (count path))
                :let [cell (get-in trie (conj (subvec path 0 i) ::cell))]
                :when (:deleted cell)]
            (:hlc cell))))

(defn- ends-known
  "The times up to which the entries of counter `cell` have ended: its
   `:since`, and those its entries were made `:after`, as far as something
   above it was `removed` that late. A removal that was refused is not in the
   state, so it ends nothing; nor does one that no entry was made after,
   since the edits after it had not seen it."
  {:examples {[[4 0] {:counter {[[5 0] "c"] {:p 1 :n 0 :after #{[4 0]}}}}]
                #{[4 0]}
              [nil {:counter {[[5 0] "c"] {:p 1 :n 0 :after #{[4 0]}}}}] #{}
              [[2 0] {:counter {[[5 0] "c"] {:p 1 :n 0 :after #{[2 0] [4 0]}}}}]
                #{[2 0]}
              [[4 0] {:counter {[[5 0] "c"] {:p 1 :n 0}}}] #{}
              [nil {:counter {[[5 0] "c"] {:p 1 :n 0}} :since [4 0]}] #{[4 0]}
              [[4 0] nil] #{}}}
  [removed {:keys [counter since]}]
  (cond-> (if removed
            (into #{}
                  (comp (mapcat :after)
                        (filter #(not (pos? (compare % removed)))))
                  (vals counter))
            #{})
    since (conj since)))

(defn- resolved
  "`cell` as it counts where something above it was last `removed` (see
   `removed-at`): of a counter, only the entries that have not ended, and
   `:since`, the time up to which they have. It says so without the
   tombstone, which not everyone is sent. Other cells are as they are."
  {:examples {[[4 0]
               {:counter {[[1 0] "s"] {:p 10 :n 0}
                          [[5 0] "c"] {:p 1 :n 0 :after #{[4 0]}}}}]
                {:counter {[[5 0] "c"] {:p 1 :n 0}} :since [4 0]}
              [nil
               {:counter {[[1 0] "s"] {:p 10 :n 0}
                          [[5 0] "c"] {:p 1 :n 0 :after #{[4 0]}}}}]
                {:counter {[[1 0] "s"] {:p 10 :n 0} [[5 0] "c"] {:p 1 :n 0}}}
              [[4 0]
               {:counter {[[1 0] "s"] {:p 5 :n 0} [[5 0] "c"] {:p 1 :n 0}}}]
                {:counter {[[1 0] "s"] {:p 5 :n 0} [[5 0] "c"] {:p 1 :n 0}}}
              [[4 0] {:value 1}] {:value 1}}}
  [removed cell]
  (if-not (contains? cell :counter)
    cell
    (let [ended (latest (ends-known removed cell))]
      (cond-> (assoc cell
                :counter (into {}
                               (map (fn [[k entry]] [k (dissoc entry :after)]))
                               (entries-after ended (:counter cell))))
        ended (assoc :since ended)))))

(defn- rebuild
  "The data of the subtree at `path`, from its cells applied in order: a
   value writes, a tombstone removes what is at and below its path. Returns
   `::none` when nothing is left. No tombstone may be above `path`, see
   `top-with-cell`: a counter below one may have entries that it ended."
  [trie path]
  (let [node (get-in trie path)]
    (->> (trie-cells node [])
         (sort-by cell-order)
         (reduce (fn [v [rel cell]]
                   (if (:deleted cell)
                     (dissoc-in* v rel)
                     (let [shown (cell-value (resolved (removed-at node rel)
                                                       cell))]
                       (if (empty? rel)
                         shown
                         (assoc-in* (if (= ::none v) {} v) rel shown)))))
           ::none))))

(defn- remove-at
  "Remove `path` from `data`, then any ancestors left empty, except the
   root and declared collections."
  [collections data path]
  (loop [data data path path]
    (if (empty? path)
      data
      (let [parent-path (pop path)
            parent      (if (empty? parent-path) data (get-in data parent-path))]
        (if-not (map? parent)
          data
          (let [parent (dissoc parent (peek path))
                data   (if (empty? parent-path) parent (assoc-in data parent-path parent))]
            (if (and (empty? parent) (seq parent-path) (not (contains? collections parent-path)))
              (recur data parent-path)
              data)))))))

(defn- materialize
  "Update stored `data` for cells changed at `paths`."
  [collections trie data paths]
  (reduce (fn [data top]
            (let [v (rebuild trie top)]
              (cond
                (= ::none v)  (if (empty? top) {} (remove-at collections data top))
                (empty? top)  v
                :else         (assoc-in* data top v))))
          data
          (distinct (map #(top-with-cell trie %) paths))))

(defn- slice-path
  "Cells of trie `node` (at `path`) overlapping `rest-path`: those on the
   way down and all those below its end."
  [node path rest-path]
  (if (empty? rest-path)
    (trie-cells node path)
    (let [[seg & more] rest-path
          own (when (contains? node ::cell) [[path (::cell node)]])
          children (cond (contains? node seg) [seg]
                         (map? seg) (filter #(and (map? %)
                                                  (path/overlap? [seg] [%]))
                                      (keys node))
                         :else [])]
      (concat own
              (mapcat #(slice-path (get node %) (conj path %) more)
                children)))))

;;=============================================================================
;; Replica
;;=============================================================================

(defn- live-cell [trie path]
  (let [cell (get-in trie (conj (vec path) ::cell))]
    (when-not (:deleted cell) cell)))

(defn- counter-cell
  "The cell for the change that made a counter `v`, by someone who saw what
   `counter-seen` answers: its own increment or decrement alone, in an entry
   under its own tag, or nil when nothing changed. What was seen may count
   changes that are still pending and may be refused, so nothing of them is
   in it."
  {:examples {[{:total nil :after #{}} "c" [1000 0] 5]
                {:counter {[[1000 0] "c"] {:p 5 :n 0}} :hlc [1000 0] :actor "c"}
              [{:total nil :after #{}} "c" [1000 0] 0]
                {:counter {[[1000 0] "c"] {:p 0 :n 0}} :hlc [1000 0] :actor "c"}
              [{:total 5 :after #{}} "c" [1000 1] 6]
                {:counter {[[1000 1] "c"] {:p 1 :n 0}} :hlc [1000 1] :actor "c"}
              [{:total 3 :after #{}} "c" [1000 1] -2]
                {:counter {[[1000 1] "c"] {:p 0 :n 5}} :hlc [1000 1] :actor "c"}
              [{:total nil :after #{[1000 1]}} "c" [1000 2] 1]
                {:counter {[[1000 2] "c"] {:p 1 :n 0 :after #{[1000 1]}}}
                 :hlc [1000 2]
                 :actor "c"}
              [{:total 5 :after #{}} "c" [1000 1] 5] nil}}
  [{:keys [total after]} actor ts v]
  (when-not (number? v)
    (throw (ex-info "A :counter must be a number" {:value v})))
  (let [d (- v (or total 0))]
    ;; a new counter needs a cell even at zero
    (when (or (nil? total) (not (zero? d)))
      {:counter {[ts actor] (cond-> (if (pos? d) {:p d :n 0} {:p 0 :n (- d)})
                              (seq after) (assoc :after after))}
       :hlc ts
       :actor actor})))

(defn- set-cell
  "Tags for the elements added to, and removed from, the set at `cur` when
   it became `v`."
  [cur actor ts v]
  (let [v      (set v)
        before (if (contains? cur :set) (cell-value cur) #{})
        tag    [ts actor]
        ops    (merge (into {} (for [e v :when (not (contains? before e))]
                                 [e {:add #{tag}}]))
                      (into {} (for [e before :when (not (contains? v e))]
                                 [e {:rem (set (get-in cur [:set e :add]))}])))]
    (when (seq ops)
      {:set ops :hlc ts :actor actor})))

(defn- counter-seen
  "What an edit of the counter at `path` is made on: the `:total` that the
   state's data shows there, nil when it shows none, and the times `:after`
   which it is made, up to which entries are not in that total. When none is
   shown, the last removal above it is one of them."
  {:examples {[{:cells {:a {:n {::cell {:counter {[[1 0] "s"] {:p 5 :n 0}}}}}}
                :data {:a {:n 5}}} [:a :n]]
                {:total 5 :after #{}}
              [{:cells {:a {::cell {:deleted true :hlc [4 0]}
                            :n {::cell {:counter {[[1 0] "s"] {:p 5 :n 0}}}}}}
                :data {}} [:a :n]]
                {:total nil :after #{[4 0]}}
              [{:cells {:a {::cell {:deleted true :hlc [4 0]}
                            :n {::cell {:counter
                                          {[[5 0] "c"]
                                             {:p 1 :n 0 :after #{[4 0]}}}}}}}
                :data {:a {:n 1}}} [:a :n]]
                {:total 1 :after #{[4 0]}}
              [{:cells {} :data {}} [:a :n]] {:total nil :after #{}}}}
  [{:keys [cells data]} path]
  (let [cell (live-cell cells path)
        shown (get-in data path)
        removed (removed-at cells path)
        known (ends-known removed cell)]
    (if (and (contains? cell :counter) (number? shown))
      {:total shown :after known}
      {:total nil :after (cond-> known removed (conj removed))})))

(defn- cells-for
  "The delta of `changes`, `[[path value-or-::gone] ...]`, made by `actor` on
   `state`. `stamp-of` is a fn of a path giving the stamp of its change."
  {:examples {[{} {:cells {} :data {}} {[:a] [1 0] [:b] [2 0]} "a"
               [[[:a] 1] [[:b] ::gone]]]
                {[:a] {:value 1 :hlc [1 0] :actor "a"}
                 [:b] {:deleted true :hlc [2 0] :actor "a"}}}}
  [types state stamp-of actor changes]
  (into {}
        (keep
          (fn [[path v]]
            (let [ts (stamp-of path)]
              (when-let [cell (cond (= ::gone v)
                                      {:deleted true :hlc ts :actor actor}
                                    :else (case (type-at types path)
                                            :counter (counter-cell
                                                       (counter-seen state path)
                                                       actor
                                                       ts
                                                       v)
                                            :set (set-cell (live-cell (:cells
                                                                        state)
                                                                      path)
                                                           actor
                                                           ts
                                                           v)
                                            {:value v :hlc ts :actor actor}))]
                [path cell]))))
        changes))

;;=============================================================================
;; Checking client deltas
;;=============================================================================

(defn- entity-of
  "The path of the entity of a declared collection that `path` is in (the
   innermost), or nil."
  [collections path]
  (let [path (vec path)]
    (some->> (keys collections)
             (filter #(and (< (count %) (count path)) (= % (subvec path 0 (count %)))))
             seq
             (apply max-key count)
             count
             inc
             (subvec path 0))))

(defn- var-segment? [x]
  (and (symbol? x) (= \? (first (name x)))))

(defn- hlc?
  "Is `h` a timestamp a client may send? The clock decides, see
   `sg.flybot.lasagna.sync.hlc/timestamp?`."
  [h]
  (sg.flybot.lasagna.sync.hlc/timestamp? h))

^:rct/test
(comment
  (= (hlc? [1000 9223372036854775807]) false)
  ;=> true
  (= (validate-delta {}
                     {}
                     60000
                     (constantly 1700000000000)
                     {[:title] {:value "a" :hlc [1700000000000 0] :actor "x"}})
     {:actor "x"})
  ;=> true
  (= (let [v (validate-delta {}
                             {}
                             60000
                             (constantly 1000)
                             {[:title] {:value "a"
                                        :hlc [1000 9223372036854775806]
                                        :actor "x"}})]
       (boolean
         (and ((fn [v]
                 (and (= :invalid-delta (get-in v [:error :type]))
                      (string? (get-in v [:error :message]))
                      (pos? (count (get-in v [:error :message])))))
                v)
              ((fn [v]
                 (and (map? v) (some? (:error v)) (not (contains? v :actor))))
                v)
              ((fn [v] (some? (:error v))) v))))
     true)
  ;=> true
)

(defn- tag? [t]
  (and (vector? t) (= 2 (count t)) (hlc? (first t))))

(defn- path-problem
  "Why a client may not send a cell at `path`, or nil. `::cell`, the trie's
   own marker, is refused as a segment at any position, in a declared
   collection or not: a path holding it would write into the cell above it.
   An ordinary field named `cell` is fine."
  [collections path]
  (cond (not (vector? path)) "a path is a vector"
        (empty? path) "no cell at the root"
        (some var-segment? path) "no ?_ or other variable segment in a change"
        (some #(and (<= (count path) (count %))
                    (= path (subvec % 0 (count path))))
              (keys collections))
          "no cell at or above a collection"
        :else (or (some (fn [[c id-key]]
                          (when (and (< (count c) (count path))
                                     (= c (subvec path 0 (count c))))
                            (let [seg (nth path (count c))]
                              (when-not (and (map? seg)
                                             (= [id-key] (keys seg))
                                             (not (var-segment? (get seg
                                                                     id-key))))
                                (str "an entity of " (pr-str c)
                                     " is addressed by " (pr-str {id-key
                                                                    '<id>}))))))
                        collections)
                  (when (some #(= ::cell %) path)
                    "no internal ::cell marker in a path"))))

^:rct/test
(comment
  (= (let [v (path-problem {} [:sg.flybot.lasagna.sync.lww/cell :deleted])]
       (boolean (and ((fn [v] (and (string? v) (pos? (count v)))) v))))
     true)
  ;=> true
  (= (let [v (path-problem {[:posts] :post/id}
                           [:posts {:post/id 1} :title
                            :sg.flybot.lasagna.sync.lww/cell])]
       (boolean (and ((fn [v] (and (string? v) (pos? (count v)))) v))))
     true)
  ;=> true
  (= (let [v (path-problem {[:posts] :post/id}
                           [:settings :theme :colour
                            :sg.flybot.lasagna.sync.lww/cell :value])]
       (boolean (and ((fn [v] (and (string? v) (pos? (count v)))) v))))
     true)
  ;=> true
)

(defn- own-entry?
  "May `actor` send a `:counter` entry under key `k`: a tag of its own, or its
   bare id, as in changes saved before there were tags?"
  {:examples {["c" [[1000 0] "c"]] true
              ["c" "c"] true
              ["c" [[1000 0] "d"]] false
              ["c" "d"] false
              ["c" [[1000] "c"]] false
              ["c" nil] false}}
  [actor k]
  (or (= actor k) (and (tag? k) (= actor (second k)))))

(defn- after-valid?
  "May an entry under key `k` be made `after` these times: a set of
   timestamps, all earlier than its own tag?"
  {:examples {[[[1000 5] "c"] #{[1000 4] [900 0]}] true
              [[[1000 5] "c"] #{[1000 5]}] false
              [[[1000 5] "c"] #{3}] false
              [[[1000 5] "c"] [1000 4]] false
              ["c" #{[1000 4]}] false}}
  [k after]
  (and (tag? k)
       (set? after)
       (every? #(and (hlc? %) (neg? (compare % (first k)))) after)))

(defn- counter-problem
  "Why `actor` may not send counter `cell`, or nil: a change has one entry,
   its own, of ups and downs that are not negative, and `:after` only what is
   earlier. `:since` is the server's to say: it ends the entries of others."
  {:examples
     {["c" {:counter {[[1000 0] "c"] {:p 5 :n 0}}}] nil
      ["c" {:counter {"c" {:p 5 :n 2}}}] nil
      ["c" {:counter {[[1000 5] "c"] {:p 1 :n 0 :after #{[1000 4]}}}}] nil
      ["c" {:counter {[[1000 5] "c"] {:p 1 :n 0 :after #{[1000 6]}}}}]
        "a :counter cell holds one entry, of this actor, {[hlc actor] {:p n :n n}}"
      ["c" {:counter {[[1000 0] "d"] {:p 5 :n 0}}}]
        "a :counter cell holds one entry, of this actor, {[hlc actor] {:p n :n n}}"
      ["c" {:counter {[[1000 0] "c"] {:p -5 :n 0}}}]
        "a :counter cell holds one entry, of this actor, {[hlc actor] {:p n :n n}}"
      ["c" {:counter {[[1000 0] "c"] {:p 5 :n 0} [[1000 1] "c"] {:p 1 :n 0}}}]
        "a :counter cell holds one entry, of this actor, {[hlc actor] {:p n :n n}}"
      ["c" {:counter {}}]
        "a :counter cell holds one entry, of this actor, {[hlc actor] {:p n :n n}}"
      ["c" {:counter {[[1000 0] "c"] {:p 5 :n 0}} :since [900 0]}]
        "a client's :counter cell has no :since"}}
  [actor {entries :counter :as cell}]
  (cond
    (contains? cell :since) "a client's :counter cell has no :since"
    (not (and (map? entries)
              (= 1 (count entries))
              (let [[k entry] (first entries)]
                (and (own-entry? actor k)
                     (every? #(and (number? %) (not (neg? %)))
                             (vals (select-keys entry [:p :n])))
                     (every? #{:p :n :after} (keys entry))
                     (or (not (contains? entry :after))
                         (after-valid? k (:after entry)))))))
      "a :counter cell holds one entry, of this actor, {[hlc actor] {:p n :n n}}"
    :else nil))

(defn- cell-problem
  "Why `cell` is not one a client may send at `path` (`entity?` when it is
   an entity's own path), or nil."
  [types path entity? cell]
  (let [kinds (filter #(contains? cell %) [:value :deleted :counter :set])
        actor (:actor cell)
        t (type-at types path)]
    (cond (not (map? cell)) "a cell is a map"
          (not= 1 (count kinds))
            "a cell has one of :value, :deleted, :counter, :set"
          (not (hlc? (:hlc cell))) ":hlc is [wall-ms counter]"
          (not (or (string? actor) (keyword? actor) (uuid? actor) (int? actor)))
            ":actor is a string, keyword, uuid or int"
          (and (contains? cell :deleted) (not= true (:deleted cell)))
            ":deleted is true"
          ;; local edits split maps into leaves; a map value would replace
          ;; every attribute under it at once, seen or not
          (and (map? (:value cell)) (seq (:value cell)))
            "a :value is a leaf, not a map of attributes"
          (and entity? (not (:deleted cell)))
            "an entity takes attribute cells, or a tombstone to delete it"
          (and t (not (contains? cell t)) (not (:deleted cell)))
            (str "a " t " path takes a " t " cell")
          (and (not t) (or (contains? cell :counter) (contains? cell :set)))
            "only declared paths take :counter or :set cells"
          (contains? cell :counter) (counter-problem actor cell)
          (contains? cell :set)
            (let [s (:set cell)]
              (when-not (and (map? s)
                             (every?
                               (fn [{:keys [add rem] :as ops}]
                                 (and (map? ops)
                                      (every? #{:add :rem} (keys ops))
                                      (or (nil? add)
                                          (and (set? add)
                                               (every? #(and (tag? %)
                                                             (= actor
                                                                (second %)))
                                                       add)))
                                      (or (nil? rem)
                                          (and (set? rem) (every? tag? rem)))))
                               (vals s)))
                "a :set cell adds only this actor's tags"))
          :else nil)))

(defn- validate-delta [collections types max-drift now delta]
  (let [bad (fn [msg] {:error {:type :invalid-delta :message msg}})]
    (if-not (map? delta)
      (bad "a delta is a map of path to cell")
      (let [problem (some (fn [[path cell]]
                            (when-let [p (or (path-problem collections path)
                                             (cell-problem types path (= (vec path) (entity-of collections path)) cell))]
                              (str (pr-str path) ": " p)))
                          delta)
            actors  (set (map :actor (vals delta)))]
        (cond
          problem              (bad problem)
          (< 1 (count actors)) (bad "a change comes from one actor")
          (and max-drift (some #(hlc/too-far? (:hlc %) (now) max-drift) (vals delta)))
          {:error {:type :clock-drift :message "Change stamped too far in the future"}}
          :else {:actor (first actors)})))))

(defn- shows-value?
  "Is `v`, what a subscriber's tree shows at the path of `cell`, equal to the
   cell's value: a counter's total, a set's elements? `v` is read as a local
   edit reads it: for a set, any collection, or nil, is the set of its
   elements. A total is made of ups and downs, so with floating point it may
   differ from the number the source has by rounding. A counter with an entry
   made `:after` a removal says too little by itself, whatever its total:
   who was not sent the removal would add it to what that ended."
  [cell v]
  (let [real (cell-value cell)]
    (cond (some :after (vals (:counter cell))) false
          (and (contains? cell :counter) (number? v))
            (let [totals (mapcat vals (vals (:counter cell)))]
              (or (== real v)
                  (and (boolean (some float? (cons v totals)))
                       (let [d (- real v)]
                         (<= (max d (- d)) (* 1e-14 (reduce + totals)))))))
          (and (contains? cell :set) (or (nil? v) (seqable? v)))
            (value/same-value? real (set v))
          :else (value/same-value? real v))))

(defn- merged-state
  "`state` after merging `delta` when the wall clock reads `now-ms`: its
   cells, the data they make, and a clock past every timestamp seen."
  {:examples {[{} 5 {:clock [0 0] :cells {} :data {}}
               {[:a] {:value 1 :hlc [3 0] :actor "x"}}]
                {:clock [5 0]
                 :cells {:a {::cell {:value 1 :hlc [3 0] :actor "x"}}}
                 :data {:a 1}}
              [{} 5 {:clock [7 0] :cells {} :data {}} {}]
                {:clock [7 1] :cells {} :data {}}}}
  [collections now-ms state delta]
  (let [newest (reduce hlc/later (:clock state) (map :hlc (vals delta)))
        [cells changed] (merge-cells (:cells state) delta)]
    {:clock (hlc/observe (:clock state) newest now-ms)
     :cells cells
     :data (materialize collections cells (:data state) changed)}))

(defn- sliced
  "The delta of those of `cells`, a trie, that overlap `paths`, each as it
   counts there (see `resolved`).
   With `collections` and `types`, only what is at or below `paths`, for a
   state that holds nothing else: of a value stored whole above a path, the
   part there, stamped as the whole is. Where that has nothing, or what was
   above is removed, a tombstone at the path says so, unless it was only read,
   at time 0. Cells below count where they are later than what is above."
  {:examples
     {[{:a {::cell {:deleted true :hlc [4 0]}
            :n {::cell {:counter {[[1 0] "s"] {:p 9 :n 0}
                                  [[5 0] "c"] {:p 1 :n 0 :after #{[4 0]}}}}}}}
       [[:a :n]]]
        {[:a] {:deleted true :hlc [4 0]}
         [:a :n] {:counter {[[5 0] "c"] {:p 1 :n 0}} :since [4 0]}}
      [{:a {::cell {:value 1}} :b {::cell {:value 2}}} [[:b]]] {[:b] {:value 2}}
      ;; parts of a list stored whole, the last not in it
      [{} {} {:l {::cell {:value [1 {:t 2}] :hlc [3 0] :actor "s"}}}
       [[:l 0] [:l 1] [:l 7]]]
        {[:l 0] {:value 1 :hlc [3 0] :actor "s"}
         [:l 1 :t] {:value 2 :hlc [3 0] :actor "s"}
         [:l 7] {:deleted true :hlc [3 0] :actor "s"}}
      [{} {} {:l {::cell {:value [1] :hlc [0 0] :actor "s"}}} [[:l 0] [:l 7]]]
        {[:l 0] {:value 1 :hlc [0 0] :actor "s"}}
      [{} {}
       {:a {::cell {:deleted true :hlc [3 0] :actor "s"}
            :b {::cell {:value 1 :hlc [2 0] :actor "s"}}}} [[:a :b]]]
        {[:a :b] {:deleted true :hlc [3 0] :actor "s"}}}}
  ([cells paths]
   (into {}
         (comp (mapcat #(slice-path cells [] (vec %)))
               (map (fn [[path cell]] [path
                                       (resolved (removed-at cells path)
                                                 cell)])))
         paths))
  ([collections types cells paths]
   (into {}
         (mapcat
           (fn [path]
             (let [path (vec path)
                   above (for [i (range (count path))
                               :let [at (subvec path 0 i)
                                     cell (get-in cells (conj at ::cell))]
                               :when cell]
                           [at cell])
                   t (latest (map (comp :hlc second) above))
                   newest (filter #(= t (:hlc (second %))) above)
                   ;; parts gone because of a whole value have its stamp
                   [at cell] (or (first (filter #(contains? (second %) :value)
                                          newest))
                                 (last newest))
                   part (if (contains? cell :value)
                          (path/get-path (:value cell)
                                         (subvec path (count at))
                                         ::absent)
                          ::absent)]
               (concat (cond (nil? cell) nil
                             (not= ::absent part)
                               (cells-for types
                                          {:cells {} :data {}}
                                          (constantly t)
                                          (:actor cell)
                                          (leaves-of collections path part))
                             (not= hlc/zero t) {path {:deleted true
                                                      :hlc t
                                                      :actor (:actor cell)}})
                       (for [[p c] (trie-cells (get-in cells path) path)
                             :when (or (nil? cell)
                                       (pos? (compare (:hlc c) t))
                                       (and (= t (:hlc c)) (not (:deleted c))))]
                         [p (resolved (removed-at cells p) c)])))))
         paths)))

(defn- may-receive?
  "May a subscriber receive `cell` at `path`? A value, when its tree shows an
   equal one; `shown` is a fn of `[path not-found]` answering what it shows.
   A removal, when the tree shows nothing there and, in a declared
   collection, the entity is one of `seen`, those the subscriber was sent."
  {:examples
     {[{[:posts] :id} (constantly 1) #{} [:posts {:id 1} :n] {:value 1}] true
      [{[:posts] :id} (constantly 2) #{} [:posts {:id 1} :n] {:value 1}] false
      [{[:posts] :id} (fn [_ none] none) #{[:posts {:id 1}]} [:posts {:id 1} :n]
       {:deleted true}]
        true
      [{[:posts] :id} (fn [_ none] none) #{} [:posts {:id 1} :n]
       {:deleted true}]
        false
      [{} (fn [_ none] none) #{} [:a] {:deleted true}] true
      [{} (constantly 1) #{} [:a] {:deleted true}] false}}
  [collections shown seen path cell]
  (let [v (shown path ::absent)]
    (if (:deleted cell)
      ;; a removal: of something the tree no longer shows, in an entity the
      ;; subscriber was sent
      (and (= ::absent v)
           (if-let [e (entity-of collections path)]
             (contains? seen e)
             true))
      (shows-value? cell v))))

(defn- seen-after
  "The paths of the entities a subscriber holds after it is sent `delta`,
   when it held `seen` before: one it is sent something of is added, one
   that is removed itself is forgotten."
  {:examples
     {[{[:posts] :id} #{} {[:posts {:id 1} :n] {:value 1} [:a] {:value 2}}]
        #{[:posts {:id 1}]}
      [{[:posts] :id} #{[:posts {:id 1}]} {[:posts {:id 1}] {:deleted true}}]
        #{}
      [{[:posts] :id} #{[:posts {:id 1}]} {[:posts {:id 1} :n] {:deleted true}}]
        #{[:posts {:id 1}]}}}
  [collections seen delta]
  (reduce-kv (fn [seen path cell]
               (if-let [e (entity-of collections path)]
                 (cond (and (:deleted cell) (= e (vec path))) (disj seen e)
                       (:deleted cell) seen
                       :else (conj seen e))
                 seen))
             seen
             delta))

(defn- restricted
  "What of `delta` a subscriber may receive (see `may-receive?`), and the
   entities it holds after that: `[delta seen]`. `seen` is nil at first."
  {:examples {[{[:posts] :id}
               {[:posts {:id 1} :n] {:value 1} [:posts {:id 2} :n] {:value 2}}
               (constantly 1) nil]
                [{[:posts {:id 1} :n] {:value 1}} #{[:posts {:id 1}]}]
              [{[:posts] :id} {[:posts {:id 1}] {:deleted true}}
               (fn [_ none] none) nil]
                [{} #{}]
              [{} {} (constantly 1) #{}] [{} #{}]}}
  [collections delta shown seen]
  (let [seen (or seen #{})
        kept (into {}
                   (filter (fn [[path cell]]
                             (may-receive? collections shown seen path cell)))
                   delta)]
    [kept (seen-after collections seen kept)]))

(defn- own-stamps
  "The timestamps in `cell` that `actor` gave out: the cell's own, and those of
   the tags in a counter or a set, added or removed. Those of others are not
   among them, nor is a counter entry under a bare actor, which has no time."
  {:examples {["c" {:value 1 :hlc [1 0] :actor "c"}] #{[1 0]}
              ["c" {:deleted true :hlc [1 0] :actor "d"}] #{}
              ["c"
               {:counter {[[1 0] "c"] {:p 1 :n 0}
                          [[2 0] "d"] {:p 1 :n 0}
                          "c" {:p 1 :n 0}}
                :hlc [3 0]
                :actor "d"}]
                #{[1 0]}
              ["c"
               {:set {"z" {:add #{[[1 0] "c"]} :rem #{[[2 0] "c"] [[3 0] "d"]}}}
                :hlc [4 0]
                :actor "c"}]
                #{[1 0] [2 0] [4 0]}}}
  [actor cell]
  (into #{}
        (comp (filter #(and (tag? %) (= actor (second %)))) (map first))
        (concat [[(:hlc cell) (:actor cell)]]
                (keys (:counter cell))
                (mapcat (fn [ops] (mapcat val ops)) (vals (:set cell))))))

(defn- stamp-used
  "`known` with the own stamp `[t c]` added. Of the stamps used, `known` keeps
   that every one at `:floor` or later has a counter below `:counter`, and the
   `:latest` time of any. So the time of a stamp, however far ahead, pushes
   nothing. Only when `t` has no counter left does the floor move past it; the
   counter then starts again, unless a stamp later than `t` was used."
  {:examples {[{:floor 0 :counter 0 :latest 0} [1000 2]]
                {:floor 0 :counter 3 :latest 1000}
              [{:floor 0 :counter 3 :latest 1000} [10000000 0]]
                {:floor 0 :counter 3 :latest 10000000}
              [{:floor 0 :counter 5 :latest 1000} [1000 hlc/max-counter]]
                {:floor 1001 :counter 0 :latest 1000}
              [{:floor 0 :counter 5 :latest 9000} [1000 hlc/max-counter]]
                {:floor 1001 :counter 5 :latest 9000}
              [{:floor 1001 :counter 5 :latest 9000} [1000 8]]
                {:floor 1001 :counter 5 :latest 9000}}}
  [{:keys [floor counter latest] :as known} [t :as stamp]]
  (if (< t floor)
    known
    (let [[next-t next-c] (hlc/tick stamp 0)
          used-up? (< t next-t)]
      {:floor (if used-up? next-t floor)
       :counter (cond (not used-up?) (max counter next-c)
                      (< t latest) counter
                      :else 0)
       :latest (max latest t)})))

(defn- stamps-used
  "What is known of the stamps `actor` has used: `known`, nil at first, with
   its own stamps in `delta` added (see `stamp-used`)."
  {:examples {["c" nil {}] {:floor 0 :counter 0 :latest 0}
              ["c" nil
               {[:a] {:value 1 :hlc [1000 2] :actor "c"}
                [:b] {:value 1 :hlc [9000 7] :actor "d"}}]
                {:floor 0 :counter 3 :latest 1000}
              ["c" {:floor 0 :counter 3 :latest 1000}
               {[:a] {:value 1 :hlc [1000 3] :actor "c"}}]
                {:floor 0 :counter 4 :latest 1000}}}
  [actor known delta]
  (transduce (mapcat #(own-stamps actor %))
             (completing stamp-used)
             (or known {:floor 0 :counter 0 :latest 0})
             (vals delta)))

(defn- avoiding-stamps
  "`state` for one local edit that is to carry no stamp that `known` says is
   used (see `edit-stamp`). Merging into it answers a state without that."
  {:examples {[{:clock [1000 1] :cells {} :data {}}
               {:floor 0 :counter 3 :latest 1000}]
                {:clock [1000 1]
                 :cells {}
                 :data {}
                 ::used {:floor 0 :counter 3 :latest 1000}}}}
  [state known]
  (assoc state ::used known))

(defn- edit-stamp
  "The stamp of a local edit of `state` when the wall clock reads `now-ms`: the
   next of its clock. Where the state is `avoiding-stamps`, the counter goes
   past those used; the time stays, unless it has no counter left."
  {:examples
     {[{:clock [1000 1]} 1000] [1000 2]
      [{:clock [1000 1]} 2000] [2000 0]
      [{:clock [1000 1] ::used {:floor 0 :counter 7 :latest 1000}} 1000] [1000
                                                                          7]
      [{:clock [1000 9] ::used {:floor 0 :counter 7 :latest 1000}} 1000] [1000
                                                                          10]
      [{:clock [1000 1] ::used {:floor 0 :counter 1 :latest 10000000}} 1000]
        [1000 2]
      [{:clock [1000 1] ::used {:floor 1001 :counter 0 :latest 1000}} 1000]
        [1001 0]}}
  [state now-ms]
  (let [{:keys [floor counter] :or {floor 0 counter 0}} (::used state)
        [t c] (hlc/later (hlc/tick (:clock state) now-ms) [floor 0])]
    [t (max c counter)]))

(defn- whole-at
  "The path of the change that the one at `path` is part of. `changes` is
   `{path value-or-::gone}`: what is gone because a value above it is now
   stored whole goes with that value; any other stands for itself."
  {:examples {[{[:l] [1 2] [:l 0 :t] ::gone} [:l 0 :t]] [:l]
              [{[:l] nil [:l 0] ::gone} [:l 0]] [:l]
              [{[:l] ::gone [:l 0] 1} [:l 0]] [:l 0]
              [{[:l 0] ::gone} [:l 0]] [:l 0]}}
  [changes path]
  (or (some (fn [i]
              (let [above (subvec path 0 i)]
                (when (not= ::gone (get changes above ::gone)) above)))
            (range (count path)))
      path))

(defn- source-stamp
  "The stamp of the change at `path`, one of `changes`, `{path
   value-or-::gone}`, that the source shows against the trie `cells`. It is an
   edit made `now` where what is there was changed since an earlier read
   (`known?`), where a cell is held at or above it, or when what was held is
   gone. Else it is only read, and as early as can be: `hlc/zero`, or just
   after the latest cell below, over which a whole value must win."
  {:examples
     {[{} [3 0] #{} {[:a] 1} [:a]] [0 0]
      [{} [3 0] #{[:a]} {[:a] 1} [:a]] [3 0]
      [{:a {::cell {:deleted true :hlc [2 0]}}} [3 0] #{} {[:a :b] 1} [:a :b]]
        [3 0]
      [{:l {0 {::cell {:value 1 :hlc [2 0]}}}} [3 0] #{}
       {[:l] [1 2] [:l 0] ::gone} [:l]]
        [2 1]
      [{:l {0 {::cell {:value 1 :hlc [2 0]}}}} [3 0] #{}
       {[:l] [1 2] [:l 0] ::gone} [:l 0]]
        [2 1]
      [{:l {0 {::cell {:value 1 :hlc [0 0]}}}} [3 0] #{} {[:l] ::gone} [:l]]
        [3 0]}}
  [cells now known? changes path]
  (let [at (whole-at changes path)]
    (if (or (= ::gone (get changes at))
            (known? at)
            (contains? (get-in cells (top-with-cell cells at)) ::cell))
      now
      (if-let [below (latest (map (comp :hlc second)
                               (trie-cells (get-in cells at) at)))]
        ;; at wall time 0 the clock just counts on from it
        (hlc/tick below 0)
        hlc/zero))))

(defn- source-cells
  "The delta of `changes`, `[[path value-or-::gone] ...]`, that `actor` found
   in the source at `now`, each stamped as `source-stamp` says."
  {:examples {[{} {:cells {} :data {}} [3 0] "s" #{[:a]} [[[:a] 1] [[:b] 2]]]
                {[:a] {:value 1 :hlc [3 0] :actor "s"}
                 [:b] {:value 2 :hlc [0 0] :actor "s"}}
              [{[:n] :counter [:t] :set} {:cells {} :data {}} [3 0] "s" #{}
               [[[:n] 3] [[:t] #{:x}]]]
                {[:n] {:counter {[[0 0] "s"] {:p 3 :n 0}} :hlc [0 0] :actor "s"}
                 [:t] {:set {:x {:add #{[[0 0] "s"]}}} :hlc [0 0] :actor "s"}}}}
  [types state now actor known? changes]
  (let [changes (into {} changes)]
    (cells-for types
               state
               #(source-stamp (:cells state) now known? changes %)
               actor
               changes)))

(defn replica
  "An LWW `Replica` for one actor.

   State is `{:clock ts :cells trie :data plain-data}`: the cells as a trie
   keyed by path segment, and the data they make, kept up to date on every
   merge so that `as-data` and local edits cost what changed rather than
   the size of the state.

   Options:
   - `:actor`       — this replica's id, unique among replicas (required)
   - `:collections` — `{path id-key}` of collections of entities
   - `:sort`        — `{path key-fn}`: iteration order of a collection
                      (default its id key)
   - `:types`       — `{path-pattern type}` of merge types, `:counter` or
                      `:set`; `?_` in a pattern matches any one segment
   - `:now`         — no-arg fn returning wall time in ms (default
                      `hlc/now-ms`)
   - `:max-drift`   — ms a client's change may be stamped ahead of `:now`
                      (default 60000; nil to allow any)

   It is a `sync/SourceReplica` too: what is only read from the source, e.g.
   first after a restart, is stamped at time 0 and loses to any edit. A whole
   value read where parts of it are held, all unchanged, is stamped just after
   these. An element of a `:set` that was only read is removed by any removal
   of it, also one that names a tag from before the restart.

   Two different edits by one actor never carry the same `[hlc actor]` stamp,
   also when they are made on several states of this replica, e.g. one for
   each subscription, and the clock stands still: as long as each edit is
   made on a state `avoiding` what is `used` (see `sync/Clocked`). Merging
   then gives the same in whatever order edits arrive. The counter of the
   stamp tells them apart; the time is not moved ahead for it, so an edit
   refused for a clock that was ahead does not hold back later ones.

   Each change to a `:counter` has an entry of its own under a unique tag,
   `{[ts actor] {:p up :n down}}`, merged by maximum; the number is the sum
   of all entries. A change counts only its own increment or decrement: a
   refused one leaves nothing in later ones, also when those are sent again
   to a server that rebuilt the counter from its source. A counter keeps one
   entry per change, as a `:set` keeps its tags, until the state is rebuilt
   from the source.

   A counter written again, after its entity was deleted, by someone who saw
   the delete starts anew; one brought back by a concurrent edit that had
   not seen it keeps its count. An entry says which removals its author saw,
   `:after #{ts}`: entries up to the latest of them that is in the state no
   longer count, and a removal that was refused ends nothing. `slice` gives
   a counter without the entries that have ended, and `:since`, the time up
   to which they have, for those who are not sent the removal.

   Entries under a bare actor, `{actor {:p ups :n downs}}`, from before there
   were tags, still merge and count. They have no time, so they are older
   than any removal that ends entries.

   `validate` refuses client deltas that are malformed, use variable
   segments, have cells at or above a collection, address an entity other
   than by `{id-key v}`, mix actors, put another actor's entries in a
   `:counter` or `:set`, give a `:counter` a `:since`, or are stamped too far
   ahead.

   `restrict` keeps a cell only where the subscriber's tree shows an equal
   value: for a `:counter` its total, for a `:set` its elements. Elsewhere
   the cell is held back whole. It judges a cell by what the cell itself
   holds, so a fragment of a counter or set, as `local-delta` gives it, may
   be held back though the tree shows the full value, and one of a counter
   made `:after` a removal always is: sync then finds that the client lacks
   it, and sends the attribute's whole cell. Who calls `restrict` directly
   hands it whole cells, as `slice` gives them.

   `restrict` holds back a removal inside a declared collection unless the
   subscriber was sent that entity, so it never learns the ids of entities
   it cannot see; it keeps the set of entity paths sent as its `seen`.
   Declare `:collections` wherever entities may be hidden: outside them,
   removals are sent wherever the subscriber's tree shows nothing."
  [{:keys [actor collections sort types now max-drift]
    :or {now hlc/now-ms max-drift 60000}}]
  (assert (some? actor) "lww/replica needs an :actor")
  (reify
    sync/Replica
      (empty-state [_] {:clock hlc/zero :cells {} :data {}})
      (merge-delta [_ state delta] (merged-state collections (now) state delta))
      (local-delta [_ state after]
        (cells-for types
                   state
                   (constantly (edit-stamp state (now)))
                   actor
                   (diff-walk collections [] (:data state) after)))
      (local-delta [_ state after paths]
        (cells-for types
                   state
                   (constantly (edit-stamp state (now)))
                   actor
                   (diff-at collections (:data state) after paths)))
      (as-data [_ state] (wrap-collections collections sort (:data state)))
      (delta-paths [_ delta] (set (keys delta)))
      (slice [_ state paths] (sliced (:cells state) paths))
      (restrict [_ delta shown seen] (restricted collections delta shown seen))
      (validate [_ delta]
        (validate-delta collections types max-drift now delta))
    sync/SourceReplica
      (source-delta [_ state after paths known?]
        (source-cells types
                      state
                      (edit-stamp state (now))
                      actor
                      known?
                      (diff-at collections (:data state) after paths)))
      (narrowed [_ state paths] (sliced collections types (:cells state) paths))
    sync/Clocked
      (used [_ known delta] (stamps-used actor known delta))
      (avoiding [_ state known] (avoiding-stamps state known))))

^:rct/test
(comment
  (= (first (sync/restrict
              (replica {:actor :server
                        :collections {[:posts] :post/id}
                        :types '{[:posts ?_ :likes] :counter}})
              {[:posts {:post/id 1} :likes]
                 {:counter {:server {:p 5 :n 5}} :hlc [2 0] :actor :server}}
              (visibility/shown-by {:posts {{:post/id 1} {:likes 5}}})
              nil))
     {})
  ;=> true
  (= (first (sync/restrict
              (replica {:actor :server
                        :collections {[:posts] :post/id}
                        :types '{[:posts ?_ :likes] :counter}})
              {[:posts {:post/id 1} :likes]
                 {:counter {:server {:p 42 :n 0}} :hlc [1 0] :actor :server}}
              (visibility/shown-by {:posts {{:post/id 1} {:likes 0}}})
              nil))
     {})
  ;=> true
  (= (first (sync/restrict
              (replica {:actor :server
                        :collections {[:posts] :post/id}
                        :types '{[:posts ?_ :tags] :set}})
              {[:posts {:post/id 1} :tags]
                 {:set {:secret {:add #{[[2 0] :x]}}} :hlc [2 0] :actor :x}}
              (visibility/shown-by {:posts {{:post/id 1} {:tags #{:public}}}})
              nil))
     {})
  ;=> true
)

(defn drift-check
  "A registry `:check` refusing deltas stamped more than `max-drift` ms
   ahead of the server's clock, so a client with a fast clock cannot win
   every conflict.

   Options: `:max-drift` (ms, default 60000), `:now` (default `hlc/now-ms`)."
  ([]
   (drift-check {}))
  ([{:keys [max-drift now] :or {max-drift 60000 now hlc/now-ms}}]
   (fn [delta]
     (let [t (now)]
       (when (some #(hlc/too-far? (:hlc %) t max-drift) (vals delta))
         {:type :clock-drift :message "Change stamped too far in the future"})))))

^:rct/test
(comment
  (require '[sg.flybot.lasagna.sync :as sync])
  ((drift-check {:max-drift 100 :now (constantly 1000)})
    {[:a] {:value 1 :hlc [1050 0] :actor "x"}}) ;=> nil
  ((drift-check {:max-drift 100 :now (constantly 1000)})
    {[:a] {:value 1 :hlc [2000 0] :actor "x"}})
  ;=> {:type :clock-drift :message "Change stamped too far in the future"}
  (def clock (atom 1000))
  (defn r [actor] (replica {:actor actor :now #(deref clock)}))
  (def a (r "a"))
  (def b (r "b"))
  ;; a local edit becomes a delta of changed leaves
  (def d1
    (sync/local-delta a
                      (sync/empty-state a)
                      {:posts {{:id 1} {:title "Hi" :tags [:x]}}}))
  (sync/delta-paths a d1) ;=> #{[:posts {:id 1} :title] [:posts {:id 1} :tags]}
  (def sa (sync/merge-delta a (sync/empty-state a) d1))
  (sync/as-data a sa) ;=> {:posts {{:id 1} {:title "Hi" :tags [:x]}}}
  ;; b receives it
  (def sb (sync/merge-delta b (sync/empty-state b) d1))
  (= (sync/as-data a sa) (sync/as-data b sb)) ;=> true
  ;; concurrent edits to different attributes both survive
  (swap! clock inc)
  (def da
    (sync/local-delta
      a
      sa
      (assoc-in (sync/as-data a sa) [:posts {:id 1} :title] "A")))
  (def db
    (sync/local-delta
      b
      sb
      (assoc-in (sync/as-data b sb) [:posts {:id 1} :tags] [:y])))
  (def sa2
    (-> sa
        (#(sync/merge-delta a % da))
        (#(sync/merge-delta a % db))))
  (def sb2
    (-> sb
        (#(sync/merge-delta b % db))
        (#(sync/merge-delta b % da))))
  (sync/as-data a sa2) ;=> {:posts {{:id 1} {:title "A" :tags [:y]}}}
  (= (sync/as-data a sa2) (sync/as-data b sb2)) ;=> true
  ;; concurrent edits to the same attribute: the higher [hlc actor] wins, everywhere
  (swap! clock inc)
  (def da3
    (sync/local-delta
      a
      sa2
      (assoc-in (sync/as-data a sa2) [:posts {:id 1} :title] "from a")))
  (def db3
    (sync/local-delta
      b
      sb2
      (assoc-in (sync/as-data b sb2) [:posts {:id 1} :title] "from b")))
  (get-in (sync/as-data a (sync/merge-delta a (sync/merge-delta a sa2 da3) db3))
          [:posts {:id 1} :title])
  ;=> "from b"
  (get-in (sync/as-data b (sync/merge-delta b (sync/merge-delta b sb2 db3) da3))
          [:posts {:id 1} :title])
  ;=> "from b"
  ;; merging is idempotent (the clock still moves on)
  (= (:cells (sync/merge-delta a sa2 da))
     (:cells (sync/merge-delta a (sync/merge-delta a sa2 da) da))) ;=> true
  ;; deletes are tombstones
  (swap! clock inc)
  (def dd (sync/local-delta a sa2 {}))
  (every? :deleted (vals dd)) ;=> true
  (sync/as-data a (sync/merge-delta a sa2 dd)) ;=> {}
  ;; a later write below a value overrides it, in either merge order
  (def above {[:a] {:value 5 :hlc [1 0] :actor "a"}})
  (def below {[:a :b] {:value 1 :hlc [2 0] :actor "b"}})
  (sync/as-data a
                (-> (sync/empty-state a)
                    (#(sync/merge-delta a % above))
                    (#(sync/merge-delta a % below))))
  ;=> {:a {:b 1}}
  (sync/as-data a
                (-> (sync/empty-state a)
                    (#(sync/merge-delta a % below))
                    (#(sync/merge-delta a % above))))
  ;=> {:a {:b 1}}
  ;; and a later write above a value overrides what is below
  (sync/as-data
    a
    (-> (sync/empty-state a)
        (#(sync/merge-delta a % below))
        (#(sync/merge-delta a % {[:a] {:value 7 :hlc [3 0] :actor "a"}}))))
  ;=> {:a 7}
  ;; deleting it removes everything there written earlier
  (sync/as-data
    a
    (-> (sync/empty-state a)
        (#(sync/merge-delta a % below))
        (#(sync/merge-delta a % {[:a] {:value 7 :hlc [3 0] :actor "a"}}))
        (#(sync/merge-delta a % {[:a] {:deleted true :hlc [4 0] :actor "a"}}))))
  ;=> {}
  ;; a tombstone on a map removes the cells below it, in either merge
  ;; order, but not those written after it
  (def gone {[:a] {:deleted true :hlc [3 0] :actor "a"}})
  (def after-gone {[:a :c] {:value 2 :hlc [4 0] :actor "b"}})
  (sync/as-data a
                (-> (sync/empty-state a)
                    (#(sync/merge-delta a % below))
                    (#(sync/merge-delta a % gone)))) ;=> {}
  (sync/as-data a
                (-> (sync/empty-state a)
                    (#(sync/merge-delta a % gone))
                    (#(sync/merge-delta a % below)))) ;=> {}
  (sync/as-data a
                (-> (sync/empty-state a)
                    (#(sync/merge-delta a % below))
                    (#(sync/merge-delta a % after-gone))
                    (#(sync/merge-delta a % gone))))
  ;=> {:a {:c 2}}
  ;; removing the last attribute removes the emptied maps above it
  (def one
    (sync/merge-delta a
                      (sync/empty-state a)
                      {[:x :y :z] {:value 1 :hlc [1 0] :actor "a"}}))
  (sync/as-data
    a
    (sync/merge-delta a one {[:x :y :z] {:deleted true :hlc [2 0] :actor "a"}})) ;=> {}
  ;; the stored data always equals a rebuild from all cells
  (defn rebuilt [st] (let [v (rebuild (:cells st) [])] (if (= ::none v) {} v)))
  (every? #(= (:data %) (rebuilt %)) [sa sa2 sb2 one]) ;=> true
  ;; a local edit costs what changed: untouched subtrees are not walked
  (def big
    (sync/merge-delta a
                      (sync/empty-state a)
                      (sync/local-delta
                        a
                        (sync/empty-state a)
                        {:big (into {} (map (fn [i] [i {:v i}])) (range 1000))
                         :small {:v 0}})))
  (count (sync/local-delta a big (assoc-in (sync/as-data a big) [:small :v] 1))) ;=> 1
  ;; with a paths hint, only those subtrees are compared
  (def edited (assoc-in (sync/as-data a big) [:big 5 :v] -5))
  (= (keys (sync/local-delta a big edited))
     (keys (sync/local-delta a big edited [[:big 5]]))) ;=> true
  ;; a hint below a replaced value starts where the value was
  (def leafy
    (sync/merge-delta a
                      (sync/empty-state a)
                      {[:a] {:value 5 :hlc [1 0] :actor "a"}}))
  (set (keys (sync/local-delta a leafy {:a {:b 1}} [[:a :b]]))) ;=> #{[:a] [:a :b]}
  ;; the clock moves past every timestamp it has seen
  (:clock (sync/merge-delta a
                            (sync/empty-state a)
                            {[:x] {:value 1 :hlc [999999 0] :actor "z"}}))
  ;=> [999999 1]
  ;; slice: the part of the state under some paths
  (keys (sync/slice a sa2 [[:posts {:id 1} :title]])) ;=> [[:posts {:id 1} :title]]
  ;; restrict keeps a cell only where the subscriber's tree shows the same value
  (defn rt
    ([r d tree] (rt r d tree nil))
    ([r d tree seen]
     (first (sync/restrict r d (visibility/shown-by tree) seen))))
  (rt a da {:posts {{:id 1} {:title "A"}}}) ;=> da
  (rt a da {:posts {{:id 1} {:title "redacted"}}}) ;=> {}
  (rt a da {:posts {{:id 1} {:tags [:y]}}}) ;=> {}
  ;; and a tombstone only where the path is gone
  (def tomb {[:posts {:id 1} :title] {:deleted true :hlc [1 0] :actor "a"}})
  (rt a tomb {:posts {{:id 1} {}}}) ;=> tomb
  (rt a tomb {:posts {{:id 1} {:title "still here"}}}) ;=> {}
  ;; with declared collections, restrict remembers the entities it let
  ;; through, and passes a removal inside an entity only when it was sent
  (def ac
    (replica {:actor "a" :collections {[:posts] :id} :now #(deref clock)}))
  (second (sync/restrict ac
                         da
                         (visibility/shown-by {:posts {{:id 1} {:title "A"}}})
                         nil)) ;=> #{[:posts {:id 1}]}
  (rt ac tomb {:posts {{:id 1} {}}} #{[:posts {:id 1}]}) ;=> tomb
  (rt ac tomb {:posts {}} #{}) ;=> {}
  ;; removing the entity itself forgets it
  (second (sync/restrict ac
                         {[:posts {:id 1}]
                            {:deleted true :hlc [1 0] :actor "a"}}
                         (visibility/shown-by {:posts {}})
                         #{[:posts {:id 1}]}))
  ;=> #{}
  ;; validate: what a client may send
  (sync/validate ac da) ;=> {:actor "a"}
  (-> (sync/validate ac {[:posts] {:value [] :hlc [1 0] :actor "a"}})
      :error
      :message) ;=>> #"above a collection"
  (-> (sync/validate ac
                     {[:posts {:title "x"} :title]
                        {:value 1 :hlc [1 0] :actor "a"}})
      :error
      :message)
  ;=>> #"addressed by"
  (-> (sync/validate ac {['?_ :x] {:value 1 :hlc [1 0] :actor "a"}})
      :error
      :message) ;=>> #"variable"
  (-> (sync/validate ac {[:x] {:value 1 :hlc [1] :actor "a"}})
      :error
      :message) ;=>> #":hlc"
  (-> (sync/validate ac {[:x] {:value 1 :hlc [999999999 0] :actor "a"}})
      :error
      :type) ;=> :clock-drift
  ;;---------------------------------------------------------------------------
  ;; collections
  ;;---------------------------------------------------------------------------
  (def c
    (replica {:actor "c" :collections {[:posts] :post/id} :now #(deref clock)}))
  ;; a vector at a collection path is stored by id
  (def dc
    (sync/local-delta c
                      (sync/empty-state c)
                      {:posts [{:post/id 2 :title "two"}
                               {:post/id 1 :title "one"}]}))
  (sync/delta-paths c dc)
  ;=> #{[:posts {:post/id 1} :post/id] [:posts {:post/id 1} :title]
  ;     [:posts {:post/id 2} :post/id] [:posts {:post/id 2} :title]}
  (def sc (sync/merge-delta c (sync/empty-state c) dc))
  (def posts (:posts (sync/as-data c sc)))
  ;; it iterates in id order and looks up by query
  (vec posts) ;=> [{:post/id 1 :title "one"} {:post/id 2 :title "two"}]
  (get posts {:post/id 2}) ;=> {:post/id 2 :title "two"}
  (get posts {:title "one"}) ;=> {:post/id 1 :title "one"}
  (= [{:post/id 1 :title "one"} {:post/id 2 :title "two"}] posts) ;=> true
  ;; patterns read it both ways
  (:result (evaluation/run '{:posts ?all} (sync/as-data c sc)))
  ;=> '{all [{:post/id 1 :title "one"} {:post/id 2 :title "two"}]}
  (:result (evaluation/run '{:posts {{:post/id 2} {:title ?t}}}
                           (sync/as-data c sc)))
  ;=> '{t "two"}
  ;; edits: update one attribute, add, remove
  (swap! clock inc)
  (def edited
    (-> (sync/as-data c sc)
        (assoc-in [:posts {:post/id 1} :title] "ONE")
        (update :posts conj {:post/id 3 :title "three"})
        (update :posts assoc {:post/id 2} nil)))
  (def dc2 (sync/local-delta c sc edited))
  ;; a removed entity is one tombstone
  (sort-by str (map (juxt key (comp :deleted val)) dc2))
  ;=> [[[:posts {:post/id 1} :title] nil]
  ;    [[:posts {:post/id 2}] true]
  ;    [[:posts {:post/id 3} :post/id] nil]
  ;    [[:posts {:post/id 3} :title] nil]]
  (vec (:posts (sync/as-data c (sync/merge-delta c sc dc2))))
  ;=> [{:post/id 1 :title "ONE"} {:post/id 3 :title "three"}]
  ;; which removes attributes this replica never had, e.g. hidden ones
  (def with-secret
    (sync/merge-delta c
                      sc
                      {[:posts {:post/id 2} :secret]
                         {:value "s" :hlc [1 0] :actor "server"}}))
  (vec (:posts (sync/as-data c (sync/merge-delta c with-secret dc2))))
  ;=> [{:post/id 1 :title "ONE"} {:post/id 3 :title "three"}]
  ;; an entity takes attribute cells, or a tombstone, not a value
  (-> (sync/validate c {[:posts {:post/id 2}] {:value 1 :hlc [1 0] :actor "c"}})
      :error
      :message)
  ;=>> #"an entity takes"
  (sync/validate c
                 {[:posts {:post/id 2}] {:deleted true :hlc [1 0] :actor "c"}}) ;=> {:actor "c"}
  ;; an empty collection is still there
  (vec (:posts (sync/as-data c (sync/empty-state c)))) ;=> []
  ;;---------------------------------------------------------------------------
  ;; merge types
  ;;---------------------------------------------------------------------------
  (def typed
    {:collections {[:posts] :post/id}
     :types {'[:posts ?_ :likes] :counter '[:posts ?_ :tags] :set}})
  (def x
    (replica (assoc typed
               :actor "x"
               :now #(deref clock))))
  (def y
    (replica (assoc typed
               :actor "y"
               :now #(deref clock))))
  (def base
    (sync/merge-delta x
                      (sync/empty-state x)
                      (sync/local-delta
                        x
                        (sync/empty-state x)
                        {:posts [{:post/id 1 :likes 0 :tags #{:a}}]})))
  (defn edit
    [r st f]
    (sync/local-delta r
                      st
                      (update-in (sync/as-data r st) [:posts {:post/id 1}] f)))
  (defn both [r st & deltas] (reduce #(sync/merge-delta r %1 %2) st deltas))
  ;; counters: concurrent increments all count, in any order
  (swap! clock inc)
  (def lx (edit x base #(update % :likes + 2)))
  (def ly (edit y base #(update % :likes inc)))
  (get-in (sync/as-data x (both x base lx ly)) [:posts {:post/id 1} :likes]) ;=> 3
  (get-in (sync/as-data y (both y base ly lx)) [:posts {:post/id 1} :likes]) ;=> 3
  ;; decrements too, and merging twice changes nothing
  (def s3 (both x base lx ly))
  (def lx2 (edit x s3 #(update % :likes - 1)))
  (get-in (sync/as-data x (both x s3 lx2 lx2 ly)) [:posts {:post/id 1} :likes]) ;=> 2
  ;; sets: concurrent adds both stay
  (def tx (edit x base #(update % :tags conj :b)))
  (def ty (edit y base #(update % :tags conj :c)))
  (get-in (sync/as-data x (both x base tx ty)) [:posts {:post/id 1} :tags]) ;=> #{:a :b :c}
  ;; x adds :q and later removes it; y, not having seen x's add, adds :q
  ;; too. The remove only covers the add it saw, so :q stays (add wins).
  (def xq (edit x base #(update % :tags conj :q)))
  (def sx (both x base xq))
  (def rx (edit x sx #(update % :tags disj :q)))
  (def ay (edit y base #(update % :tags conj :q)))
  (get-in (sync/as-data x (both x sx rx ay)) [:posts {:post/id 1} :tags]) ;=> #{:a :q}
  (get-in (sync/as-data y (both y base ay rx xq)) [:posts {:post/id 1} :tags]) ;=> #{:a :q}
  ;; a remove that saw every add removes the element
  (get-in (sync/as-data x (both x sx rx)) [:posts {:post/id 1} :tags]) ;=> #{:a}
  ;; a source giving a vector for a set is the same set: no change
  (sync/local-delta
    x
    base
    (assoc-in (sync/as-data x base) [:posts {:post/id 1} :tags] [:a])) ;=> {}
  ;; restrict holds back a counter or set delta where the subscriber is shown another value, or none
  (count (first (sync/restrict x
                               lx
                               (visibility/shown-by {:posts {{:post/id 1}
                                                               {:likes 99}}})
                               nil))) ;=> 0
  (count (first (sync/restrict x
                               lx
                               (visibility/shown-by {:posts {{:post/id 1} {}}})
                               nil))) ;=> 0
  ;; a :counter path takes counter cells, with this actor's totals only
  (-> (sync/validate x
                     {[:posts {:post/id 1} :likes]
                        {:value 5 :hlc [1 0] :actor "x"}})
      :error
      :message)
  ;=>> #"takes a :counter"
  (-> (sync/validate x
                     {[:posts {:post/id 1} :likes]
                        {:counter {"y" {:p 9 :n 0}} :hlc [1 0] :actor "x"}})
      :error
      :type)
  ;=> :invalid-delta
  (:actor (sync/validate x lx)) ;=> "x"
  ;; a counter must be a number
  (edit x base #(assoc % :likes "many")) ;throws=>> #:error{:message "A :counter must be a number"}
)

(defn- heard-clock
  "`state` having heard of `other`, another state of the same replica: only its
   clock may change, to the later of the two, so that its next edit is stamped
   later than all that either has heard of."
  {:examples {[{:clock [1000 0] :cells {} :data {}}
               {:clock [1000 2] :cells {:a {::cell {:value 1}}} :data {:a 1}}]
                {:clock [1000 2] :cells {} :data {}}
              [{:clock [1000 3] :cells {} :data {:a 1}}
               {:clock [1000 2] :cells {} :data {}}]
                {:clock [1000 3] :cells {} :data {:a 1}}
              [{:clock [1000 1] :cells {} :data {}}
               {:clock [1000 1] :cells {} :data {}}]
                {:clock [1000 1] :cells {} :data {}}
              [{:clock [7 0] :cells {} :data {}}
               {:clock [0 0] :cells {} :data {}}]
                {:clock [7 0] :cells {} :data {}}}}
  [state other]
  (assoc state :clock (hlc/later (:clock state) (:clock other))))
