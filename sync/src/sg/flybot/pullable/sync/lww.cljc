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

   Limits:
   - Concurrent edits to the same leaf keep one of them.
   - A collection read as a whole (a vector of entities) is one leaf, so
     concurrent edits to different entities in it conflict. Read entities
     by key to merge them attribute by attribute.
   - Deleting an entity tombstones its leaves; a concurrent, later edit of
     one attribute brings back an entity with only that attribute."
  (:require
   [sg.flybot.pullable.sync :as sync]
   [sg.flybot.pullable.sync.hlc :as hlc]))

(defn- leaves
  "`{path value}` for every non-map value, and for every empty map below the
   root, in `data`."
  ([data]
   (if (= {} data)
     {}
     (into {} (leaves data []))))
  ([data path]
   (if (and (map? data) (seq data))
     (mapcat (fn [[k v]] (leaves v (conj path k))) data)
     [[path data]])))

(defn- cell-order
  "Total order of cells: by hlc, then actor, then shorter path first."
  [[path {:keys [hlc actor]}]]
  [hlc (str actor) (count path)])

(defn- wins?
  "Does cell `a` win over cell `b` for the same path?"
  [a b]
  (pos? (compare [(:hlc a) (str (:actor a))] [(:hlc b) (str (:actor b))])))

(defn- assoc-in*
  "`assoc-in` that replaces a non-map value on the way with a map: a later
   write below a value overrides it."
  [m [k & ks] v]
  (let [m (if (map? m) m {})]
    (if ks
      (assoc m k (assoc-in* (get m k) ks v))
      (assoc m k v))))

(defn- merge-cells [cells delta]
  (reduce-kv (fn [cells path cell]
               (let [current (get cells path)]
                 (if (or (nil? current) (wins? cell current))
                   (assoc cells path cell)
                   cells)))
             cells
             delta))

(defn- present?
  "Is there a value at `path` in `tree` (a map or any ILookup)?"
  [tree path]
  (let [missing #?(:clj (Object.) :cljs (js-obj))]
    (loop [node tree [k & ks :as path] path]
      (cond
        (empty? path) true
        (not (or (map? node)
                 #?(:clj (instance? clojure.lang.ILookup node)
                    :cljs (satisfies? ILookup node)))) false
        :else (let [v (get node k missing)]
                (if (identical? v missing)
                  false
                  (recur v ks)))))))

(defn replica
  "An LWW `Replica` for one actor.

   Options:
   - `:actor` — this replica's id, unique among replicas (required)
   - `:now`   — no-arg fn returning wall time in ms (default `hlc/now-ms`)"
  [{:keys [actor now] :or {now hlc/now-ms}}]
  (assert (some? actor) "lww/replica needs an :actor")
  (reify sync/Replica
    (empty-state [_]
      {:clock hlc/zero :cells {}})

    (merge-delta [_ state delta]
      (let [latest (reduce hlc/later (:clock state) (map :hlc (vals delta)))]
        (-> state
            (update :cells merge-cells delta)
            (assoc :clock (hlc/observe (:clock state) latest (now))))))

    (local-delta [this state after]
      (let [before (leaves (sync/as-data this state))
            after  (leaves after)
            ts     (hlc/tick (:clock state) (now))
            cell   (fn [v] {:value v :hlc ts :actor actor})]
        (merge
         (into {} (for [[path v] after
                        :when (or (not (contains? before path))
                                  (not= v (get before path)))]
                    [path (cell v)]))
         (into {} (for [path (keys before)
                        :when (not (contains? after path))]
                    [path {:deleted true :hlc ts :actor actor}])))))

    (as-data [_ state]
      (->> (:cells state)
           (remove (comp :deleted val))
           (sort-by cell-order)
           (reduce (fn [data [path {:keys [value]}]]
                     (if (empty? path) value (assoc-in* data path value)))
                   {})))

    (delta-paths [_ delta]
      (set (keys delta)))

    (restrict [_ delta tree]
      (into {} (filter (fn [[path cell]]
                         (present? tree (if (:deleted cell) (vec (butlast path)) path))))
            delta))))

^:rct/test
(comment
  (require '[sg.flybot.pullable.sync :as sync])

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

  ;; a later write below a value overrides it
  (def s3 (sync/merge-delta a (sync/empty-state a)
                            {[:a]    {:value 5 :hlc [1 0] :actor "a"}
                             [:a :b] {:value 1 :hlc [2 0] :actor "b"}}))
  (sync/as-data a s3) ;=> {:a {:b 1}}

  ;; the clock moves past every timestamp it has seen
  (:clock (sync/merge-delta a (sync/empty-state a) {[:x] {:value 1 :hlc [999999 0] :actor "z"}}))
  ;=> [999999 1]

  ;; restrict keeps what the subscriber's own tree shows
  (sync/restrict a da {:posts {{:id 1} {:tags [:y]}}}) ;=> {}
  (sync/restrict a da {:posts {{:id 1} {:title "A"}}}) ;=> da
  ;; a tombstone is kept while its parent is visible
  (contains? (sync/restrict a {[:posts {:id 1} :title] {:deleted true :hlc [1 0] :actor "a"}} {:posts {{:id 1} {}}})
             [:posts {:id 1} :title])
  ;=> true
  )
