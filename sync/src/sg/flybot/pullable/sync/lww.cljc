(ns sg.flybot.pullable.sync.lww
  "Default `Replica`: last-writer-wins per leaf, ordered by hybrid logical
   clock.

   Data is split into leaves: every non-map value, found by walking nested
   maps. An entity map therefore merges attribute by attribute, while a
   vector or set is one value. Each leaf holds a cell
   `{:value v :hlc ts :actor a}`; a removed leaf holds a tombstone
   `{:deleted true :hlc ts :actor a}`. Between two cells for the same path,
   the higher `[hlc actor]` wins.

   State is `{:clock ts :cells {path cell}}`, and a delta is a map
   `{path cell}`: a fragment of state, so merging is idempotent, commutative
   and associative. Both are plain data.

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

   Limits:
   - Concurrent edits to the same leaf keep one of them.
   - Collections that are not declared are one leaf.
   - Deleting an entity tombstones its leaves; a concurrent, later edit of
     one attribute brings back an entity with only that attribute.
   - A collection's order is its sort key, not the source's order."
  (:require
   [sg.flybot.pullable.sync :as sync]
   [sg.flybot.pullable.sync.hlc :as hlc]))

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
    (let [after (if (= ::absent after) after (normalize-at collections path after))]
      (cond
        (identical? before after)
        nil

        (and (not= ::absent before) (not= ::absent after)
             (container? collections path before) (container? collections path after))
        (let [[changes added]
              (reduce-kv (fn [acc k a]
                           (let [b (get before k ::absent)]
                             (if (identical? a b)
                               acc
                               [(into (acc 0) (diff-walk collections (conj path k) b a))
                                (cond-> (acc 1) (= ::absent b) inc)])))
                         [[] 0]
                         after)]
          ;; keys only in `before` exist only if the counts say so
          (if (> (count before) (- (count after) added))
            (into changes (mapcat (fn [[k b]]
                                    (when-not (contains? after k)
                                      (diff-walk collections (conj path k) b ::absent))))
                  before)
            changes))

        :else
        (let [old (if (= ::absent before) {} (into {} (leaves-of collections path before)))
              new (if (= ::absent after) {} (into {} (leaves-of collections path after)))]
          (concat (for [[p v] new :when (not= v (get old p ::absent))] [p v])
                  (for [p (keys old) :when (not (contains? new p))] [p ::gone])))))))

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
                                    (not (container? collections p (sync/get-path before p ::absent))))
                              p
                              (recur (inc i)))))]
              (diff-walk collections start
                         (sync/get-path before start ::absent)
                         (sync/get-path after start ::absent))))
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

(defn- merge-cells
  "Merge `delta` into `trie`. Returns `[trie changed-paths]`."
  [trie delta]
  (reduce-kv (fn [[trie changed] path cell]
               (let [path    (vec path)
                     current (get-in trie (conj path ::cell))]
                 (if (or (nil? current) (wins? cell current))
                   [(assoc-in trie (conj path ::cell) cell) (conj changed path)]
                   [trie changed])))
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

(defn- rebuild
  "The data of the subtree at `path`, from its live cells applied in order,
   or `::none` when nothing is live."
  [trie path]
  (->> (trie-cells (get-in trie path) [])
       (remove (comp :deleted second))
       (sort-by cell-order)
       (reduce (fn [v [rel {:keys [value]}]]
                 (if (empty? rel) value (assoc-in* v rel value)))
               ::none)))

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
          own      (when (contains? node ::cell) [[path (::cell node)]])
          children (cond
                     (contains? node seg) [seg]
                     (map? seg)           (filter #(and (map? %) (sync/overlap? [seg] [%])) (keys node))
                     :else                [])]
      (concat own (mapcat #(slice-path (get node %) (conj path %) more) children)))))

;;=============================================================================
;; Replica
;;=============================================================================

(defn- cells-for [ts actor changes]
  (into {}
        (map (fn [[path v]]
               [path (if (= ::gone v)
                       {:deleted true :hlc ts :actor actor}
                       {:value v :hlc ts :actor actor})]))
        changes))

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
   - `:now`         — no-arg fn returning wall time in ms (default
                      `hlc/now-ms`)"
  [{:keys [actor collections sort now] :or {now hlc/now-ms}}]
  (assert (some? actor) "lww/replica needs an :actor")
  (reify sync/Replica
    (empty-state [_]
      {:clock hlc/zero :cells {} :data {}})

    (merge-delta [_ state delta]
      (let [latest          (reduce hlc/later (:clock state) (map :hlc (vals delta)))
            [cells changed] (merge-cells (:cells state) delta)]
        {:clock (hlc/observe (:clock state) latest (now))
         :cells cells
         :data  (materialize collections cells (:data state) changed)}))

    (local-delta [_ state after]
      (cells-for (hlc/tick (:clock state) (now)) actor
                 (diff-walk collections [] (:data state) after)))

    (local-delta [_ state after paths]
      (cells-for (hlc/tick (:clock state) (now)) actor
                 (diff-at collections (:data state) after paths)))

    (as-data [_ state]
      (wrap-collections collections sort (:data state)))

    (delta-paths [_ delta]
      (set (keys delta)))

    (slice [_ state paths]
      (into {} (mapcat #(slice-path (:cells state) [] (vec %))) paths))

    (restrict [_ delta tree]
      (into {} (filter (fn [[path cell]]
                         (let [v (sync/get-path tree path ::absent)]
                           (if (:deleted cell)
                             (= ::absent v)
                             (= (:value cell) v)))))
            delta))))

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
  (require '[sg.flybot.pullable.sync :as sync])

  ((drift-check {:max-drift 100 :now (constantly 1000)}) {[:a] {:value 1 :hlc [1050 0] :actor "x"}}) ;=> nil
  ((drift-check {:max-drift 100 :now (constantly 1000)}) {[:a] {:value 1 :hlc [2000 0] :actor "x"}})
  ;=> {:type :clock-drift :message "Change stamped too far in the future"}

  (def clock (atom 1000))
  (defn r [actor] (replica {:actor actor :now #(deref clock)}))
  (def a (r "a"))
  (def b (r "b"))

  ;; a local edit becomes a delta of changed leaves
  (def d1 (sync/local-delta a (sync/empty-state a) {:posts {{:id 1} {:title "Hi" :tags [:x]}}}))
  (sync/delta-paths a d1) ;=> #{[:posts {:id 1} :title] [:posts {:id 1} :tags]}
  (def sa (sync/merge-delta a (sync/empty-state a) d1))
  (sync/as-data a sa) ;=> {:posts {{:id 1} {:title "Hi" :tags [:x]}}}

  ;; b receives it
  (def sb (sync/merge-delta b (sync/empty-state b) d1))
  (= (sync/as-data a sa) (sync/as-data b sb)) ;=> true

  ;; concurrent edits to different attributes both survive
  (swap! clock inc)
  (def da (sync/local-delta a sa (assoc-in (sync/as-data a sa) [:posts {:id 1} :title] "A")))
  (def db (sync/local-delta b sb (assoc-in (sync/as-data b sb) [:posts {:id 1} :tags] [:y])))
  (def sa2 (-> sa (#(sync/merge-delta a % da)) (#(sync/merge-delta a % db))))
  (def sb2 (-> sb (#(sync/merge-delta b % db)) (#(sync/merge-delta b % da))))
  (sync/as-data a sa2) ;=> {:posts {{:id 1} {:title "A" :tags [:y]}}}
  (= (sync/as-data a sa2) (sync/as-data b sb2)) ;=> true

  ;; concurrent edits to the same attribute: the higher [hlc actor] wins, everywhere
  (swap! clock inc)
  (def da3 (sync/local-delta a sa2 (assoc-in (sync/as-data a sa2) [:posts {:id 1} :title] "from a")))
  (def db3 (sync/local-delta b sb2 (assoc-in (sync/as-data b sb2) [:posts {:id 1} :title] "from b")))
  (get-in (sync/as-data a (sync/merge-delta a (sync/merge-delta a sa2 da3) db3)) [:posts {:id 1} :title])
  ;=> "from b"
  (get-in (sync/as-data b (sync/merge-delta b (sync/merge-delta b sb2 db3) da3)) [:posts {:id 1} :title])
  ;=> "from b"

  ;; merging is idempotent (the clock still moves on)
  (= (:cells (sync/merge-delta a sa2 da)) (:cells (sync/merge-delta a (sync/merge-delta a sa2 da) da))) ;=> true

  ;; deletes are tombstones
  (swap! clock inc)
  (def dd (sync/local-delta a sa2 {}))
  (every? :deleted (vals dd)) ;=> true
  (sync/as-data a (sync/merge-delta a sa2 dd)) ;=> {}

  ;; a later write below a value overrides it, in either merge order
  (def above {[:a] {:value 5 :hlc [1 0] :actor "a"}})
  (def below {[:a :b] {:value 1 :hlc [2 0] :actor "b"}})
  (sync/as-data a (-> (sync/empty-state a) (#(sync/merge-delta a % above)) (#(sync/merge-delta a % below))))
  ;=> {:a {:b 1}}
  (sync/as-data a (-> (sync/empty-state a) (#(sync/merge-delta a % below)) (#(sync/merge-delta a % above))))
  ;=> {:a {:b 1}}
  ;; and a later write above a value overrides what is below
  (sync/as-data a (-> (sync/empty-state a)
                      (#(sync/merge-delta a % below))
                      (#(sync/merge-delta a % {[:a] {:value 7 :hlc [3 0] :actor "a"}}))))
  ;=> {:a 7}
  ;; deleting it shows what was below again
  (sync/as-data a (-> (sync/empty-state a)
                      (#(sync/merge-delta a % below))
                      (#(sync/merge-delta a % {[:a] {:value 7 :hlc [3 0] :actor "a"}}))
                      (#(sync/merge-delta a % {[:a] {:deleted true :hlc [4 0] :actor "a"}}))))
  ;=> {:a {:b 1}}

  ;; removing the last attribute removes the emptied maps above it
  (def one (sync/merge-delta a (sync/empty-state a) {[:x :y :z] {:value 1 :hlc [1 0] :actor "a"}}))
  (sync/as-data a (sync/merge-delta a one {[:x :y :z] {:deleted true :hlc [2 0] :actor "a"}})) ;=> {}

  ;; the stored data always equals a rebuild from all cells
  (defn rebuilt [st] (let [v (rebuild (:cells st) [])] (if (= ::none v) {} v)))
  (every? #(= (:data %) (rebuilt %)) [sa sa2 sb2 one]) ;=> true

  ;; a local edit costs what changed: untouched subtrees are not walked
  (def big (sync/merge-delta a (sync/empty-state a)
                             (sync/local-delta a (sync/empty-state a)
                                               {:big (into {} (map (fn [i] [i {:v i}])) (range 1000))
                                                :small {:v 0}})))
  (count (sync/local-delta a big (assoc-in (sync/as-data a big) [:small :v] 1))) ;=> 1

  ;; with a paths hint, only those subtrees are compared
  (def edited (assoc-in (sync/as-data a big) [:big 5 :v] -5))
  (= (keys (sync/local-delta a big edited)) (keys (sync/local-delta a big edited [[:big 5]]))) ;=> true
  ;; a hint below a replaced value starts where the value was
  (def leafy (sync/merge-delta a (sync/empty-state a) {[:a] {:value 5 :hlc [1 0] :actor "a"}}))
  (set (keys (sync/local-delta a leafy {:a {:b 1}} [[:a :b]]))) ;=> #{[:a] [:a :b]}

  ;; the clock moves past every timestamp it has seen
  (:clock (sync/merge-delta a (sync/empty-state a) {[:x] {:value 1 :hlc [999999 0] :actor "z"}}))
  ;=> [999999 1]

  ;; slice: the part of the state under some paths
  (keys (sync/slice a sa2 [[:posts {:id 1} :title]])) ;=> [[:posts {:id 1} :title]]

  ;; restrict keeps a cell only where the subscriber's tree shows the same value
  (sync/restrict a da {:posts {{:id 1} {:title "A"}}}) ;=> da
  (sync/restrict a da {:posts {{:id 1} {:title "redacted"}}}) ;=> {}
  (sync/restrict a da {:posts {{:id 1} {:tags [:y]}}}) ;=> {}
  ;; and a tombstone only where the path is gone
  (def tomb {[:posts {:id 1} :title] {:deleted true :hlc [1 0] :actor "a"}})
  (sync/restrict a tomb {:posts {{:id 1} {}}}) ;=> tomb
  (sync/restrict a tomb {:posts {{:id 1} {:title "still here"}}}) ;=> {}

  ;;---------------------------------------------------------------------------
  ;; collections
  ;;---------------------------------------------------------------------------
  (def c (replica {:actor "c" :collections {[:posts] :post/id} :now #(deref clock)}))

  ;; a vector at a collection path is stored by id
  (def dc (sync/local-delta c (sync/empty-state c)
                            {:posts [{:post/id 2 :title "two"} {:post/id 1 :title "one"}]}))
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
  (:result (sync/run '{:posts ?all} (sync/as-data c sc)))
  ;=> '{all [{:post/id 1 :title "one"} {:post/id 2 :title "two"}]}
  (:result (sync/run '{:posts {{:post/id 2} {:title ?t}}} (sync/as-data c sc)))
  ;=> '{t "two"}

  ;; edits: update one attribute, add, remove
  (swap! clock inc)
  (def edited (-> (sync/as-data c sc)
                  (assoc-in [:posts {:post/id 1} :title] "ONE")
                  (update :posts conj {:post/id 3 :title "three"})
                  (update :posts assoc {:post/id 2} nil)))
  (def dc2 (sync/local-delta c sc edited))
  (sort-by str (map (juxt key (comp :deleted val)) dc2))
  ;=> [[[:posts {:post/id 1} :title] nil]
  ;    [[:posts {:post/id 2} :post/id] true]
  ;    [[:posts {:post/id 2} :title] true]
  ;    [[:posts {:post/id 3} :post/id] nil]
  ;    [[:posts {:post/id 3} :title] nil]]
  (vec (:posts (sync/as-data c (sync/merge-delta c sc dc2))))
  ;=> [{:post/id 1 :title "ONE"} {:post/id 3 :title "three"}]

  ;; an empty collection is still there
  (vec (:posts (sync/as-data c (sync/empty-state c)))) ;=> []
  )
