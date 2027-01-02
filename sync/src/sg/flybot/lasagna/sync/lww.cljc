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

   Deleting the attribute itself ends every counter entry and every add to
   the set with an earlier `[hlc actor]` stamp; later ones stay, in whatever
   order they arrive. The cell then keeps the stamp of the latest such
   removal, `:removed [hlc actor]`, which ends older changes that arrive
   after it. A counter entry under a bare actor has no time, and is ended by
   any removal of the attribute.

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
            [sg.flybot.lasagna.sync.path :as path]
            [sg.flybot.lasagna.sync.value :as value]
            sg.flybot.lasagna.sync.evaluation))

;;=============================================================================
;; Entity collections
;;=============================================================================

(defn- id-query? [id-key q]
  (and (map? q) (= 1 (count q)) (contains? q id-key)))

(defn- matches? [q entity]
  (every? (fn [[k v]] (= v (get entity k))) q))

#?(:clj
     (defn- compared-to
       "The type whose values those of type `t` compare with, as `t` itself
   declares it, not what it extends: the T of its `Comparable<T>`, or `t` where
   it names no certain one. Nil when it declares none."
       {:examples {[String] String
                   [java.util.Date] java.util.Date
                   [java.time.chrono.ChronoLocalDate]
                     java.time.chrono.ChronoLocalDate
                   ;; it only inherits it
                   [java.time.LocalDate] nil
                   ;; without a T
                   [clojure.lang.Keyword] clojure.lang.Keyword
                   [Object] nil}}
       [^Class t]
       (some
         (fn [declared]
           (cond (= Comparable declared) t
                 (and (instance? java.lang.reflect.ParameterizedType declared)
                      (= Comparable
                         (.getRawType ^java.lang.reflect.ParameterizedType
                                      declared)))
                   (let [arg (first (.getActualTypeArguments
                                      ^java.lang.reflect.ParameterizedType
                                      declared))
                         arg (if (instance? java.lang.reflect.ParameterizedType
                                            arg)
                               (.getRawType ^java.lang.reflect.ParameterizedType
                                            arg)
                               arg)]
                     (if (and (class? arg) (not= Object arg)) arg t))))
         (.getGenericInterfaces t))))

#?(:clj
     (defn- family-name
       "The name of the family within which values of class `c` compare: the
   widest type that it or what it extends is Comparable to. Constants of an
   enum compare within that enum. Of a class that is not Comparable it is its
   own name."
       {:examples
          {[java.time.LocalDate] "java.time.chrono.ChronoLocalDate"
           [java.time.chrono.ThaiBuddhistDate]
             "java.time.chrono.ChronoLocalDate"
           [java.time.LocalDateTime] "java.time.chrono.ChronoLocalDateTime"
           [java.time.ZonedDateTime] "java.time.chrono.ChronoZonedDateTime"
           [java.util.Date] "java.util.Date"
           [String] "java.lang.String"
           [clojure.lang.Keyword] "clojure.lang.Keyword"
           [java.util.concurrent.TimeUnit] "java.util.concurrent.TimeUnit"
           [Object] "java.lang.Object"}}
       [^Class c]
       (let [types (cons c (supers c))
             enum (first (filter (fn [^Class t] (.isEnum t)) types))
             families (distinct (keep compared-to types))
             widest (remove (fn [^Class t]
                              (some (fn [^Class wider]
                                      (and (not= t wider)
                                           (.isAssignableFrom wider t)))
                                    families))
                      families)]
         (if enum
           (.getName ^Class enum)
           (or (first (sort (map (fn [^Class t] (.getName t)) widest)))
               (.getName c))))))

#?(:clj
     (def ^:private ^java.lang.ClassValue family-names
       "`family-name` by class, each worked out once: a sort asks for it at
   every comparison."
       (proxy [java.lang.ClassValue] [] (computeValue [c] (family-name c)))))

(defn- type-kind
  "The name of the family within which `v`, which is not nil, compares by its
   type (see `family-name`)."
  {:examples {["a"] (partial = (type-kind "b"))
              [:a] (partial not= (type-kind "a"))
              [true] (partial = (type-kind false))}}
  [v]
  #?(:clj (.get family-names (class v))
     :cljs (if (instance? js/Date v)
             "js/Date"
             (str (some-> (type v)
                          type->str)))))

(defn- own-order?
  "Does the type of `v` say itself how its values compare?"
  {:examples {[:a] true [[1]] true [{:a 1}] false [#{1}] false}}
  [v]
  #?(:clj (instance? Comparable v)
     :cljs (satisfies? IComparable v)))

(defn- value-kind
  "The name of the kind of `v`: only values of one kind are compared by what
   they hold, see `value-order`. All numbers are one kind, but for NaN, which
   has no place among them; so are all sequential values, and all sets and all
   maps that have no order of their own. Of anything else it is the family
   within which it compares (see `type-kind`). That of nil is the first."
  {:examples {[nil] ""
              [1] "number"
              [1.5] "number"
              [##NaN] "NaN"
              [[1 "a"]] "sequential"
              [(list 2)] "sequential"
              [#{1}] "set"
              [{:a 1}] "map"}}
  [v]
  (cond (nil? v) ""
        (number? v) (if (== v v) "number" "NaN")
        (sequential? v) "sequential"
        (and (set? v) (not (own-order? v))) "set"
        (and (map? v) (not (own-order? v))) "map"
        :else (type-kind v)))

(defn- ordered-parts
  "The parts of `v`, a value of `kind` (see `value-kind`), as a vector in an
   order that is the same for equal values: those of a set, and the entries of
   a map by their keys, are sorted by the comparator `order`. Nil for a kind
   without parts."
  {:examples {[compare "sequential" (list 2 1)] [2 1]
              [compare "set" #{3 1 2}] [1 2 3]
              [compare "map" {:b 1 :a 2}] [[:a 2] [:b 1]]
              [compare "map" {}] []
              [compare "number" 1] nil}}
  [order kind v]
  (case kind
    "sequential" (vec v)
    "set" (vec (sort order v))
    "map" (vec (sort-by key order v))
    nil))

(defn- natural-order
  "Compares `a` and `b`, two values of one kind without parts: as `compare`
   does, or by how they print where they have no order of their own."
  {:examples {[1 2] -1
              [2 1] 1
              ["a" "a"] 0
              [:a :b] neg?
              [false true] neg?
              ;; no order of their own
              [#"a" #"b"] neg?}}
  [a b]
  (try (compare a b)
       (catch #?(:clj Exception
                 :cljs :default)
         _
         (compare (pr-str a) (pr-str b)))))

(defn- value-order
  "A comparator for any two values, which never throws. Values that compare
   with each other keep their natural order, nil first. Others are ordered by
   their kind (see `value-kind`). Sequential values, sets and maps are ordered
   by how many parts they have, then by the first part that differs, as
   vectors are by `compare`, each part by this order again."
  {:examples
     {[1 2] -1
      [3 2.5] 1
      [nil 1] neg?
      ["b" "a"] pos?
      ;; of different types: one order, whichever comes first
      [1 "x"] (if (neg? (compare (value-kind 1) (value-kind "x"))) neg? pos?)
      ["x" 1] (if (neg? (compare (value-kind 1) (value-kind "x"))) pos? neg?)
      [##NaN ##NaN] 0
      ;; vectors: the shorter first, then part by part
      [[3] [1 "b"]] neg?
      [[1 "b"] [2 "a"]] neg?
      [[1 2] [1 2]] 0
      [[] []] 0
      ;; without a natural order
      [{:a 1} {:a 2}] neg?
      [{:b 1 :a 1} {:a 1 :b 1}] 0
      [#{1 2} #{3 1}] neg?
      [#{1 "x"} #{"x" 1}] 0
      ;; of different classes that compare with each other
      [#?(:clj (java.time.LocalDate/of 2024 1 2)
          :cljs 5)
       #?(:clj (java.time.chrono.ThaiBuddhistDate/from
                 (java.time.LocalDate/of 2024 1 1))
          :cljs 4)]
        pos?
      [#?(:clj (java.time.chrono.ThaiBuddhistDate/from
                 (java.time.LocalDate/of 2024 1 1))
          :cljs 4)
       #?(:clj (java.time.LocalDate/of 2024 1 2)
          :cljs 5)]
        neg?}}
  [a b]
  (let [kind-a (value-kind a)
        kind-b (value-kind b)]
    (if (not= kind-a kind-b)
      (compare kind-a kind-b)
      (if-let [parts-a (ordered-parts value-order kind-a a)]
        (let [parts-b (ordered-parts value-order kind-b b)]
          (if (= (count parts-a) (count parts-b))
            (or (first (remove zero? (map value-order parts-a parts-b))) 0)
            (compare (count parts-a) (count parts-b))))
        (natural-order a b)))))

(defn- lookup
  "The entity of `entities`, `{id-query entity}`, that `q` finds: the one under
   it when it is an id query, for any other map the first that matches in the
   order of `sort-fn` (see `value-order`), else `not-found`."
  {:examples
     {[:id :id {{:id 1} {:id 1 :t "a"} {:id "x"} {:id "x" :t "b"}} {:t "b"} nil]
        {:id "x" :t "b"}
      [:id :id {{:id 1} {:id 1 :t "a"} {:id "x"} {:id "x" :t "b"}} {:t "z"}
       :none]
        :none
      [:id :id {{:id 1} {:id 1 :t "a"} {:id "x"} {:id "x" :t "b"}} {:id "x"}
       nil]
        {:id "x" :t "b"}
      [:id :id {{:id 2} {:id 2 :t "a"} {:id 1} {:id 1 :t "a"}} {:t "a"} nil]
        {:id 1 :t "a"}
      [:id :n {{:id 1} {:id 1 :n 5 :t "a"} {:id 2} {:id 2 :n "high" :t "b"}}
       {:t "b"} nil]
        {:id 2 :n "high" :t "b"}
      [:id :id {} {:t "a"} :none] :none
      [:id :id {{:id 1} {:id 1}} 0 :none] :none
      [:id :id {{:id 1} {:id 1 :t "a"} {:id "x"} {:id "x" :t "b"}}
       {:t "nothing"} :none]
        :none
      [:id :id
       {{:id {:a 1}} {:id {:a 1} :t "a"} {:id {:a 2}} {:id {:a 2} :t "b"}}
       {:t "b"} nil]
        (partial = {:id {:a 2} :t "b"})
      [:id :id
       {{:id [1 "a"]} {:id [1 "a"] :t "a"} {:id ["a" 1]} {:id ["a" 1] :t "b"}}
       {:t "b"} nil]
        (partial = {:id ["a" 1] :t "b"})}}
  [id-key sort-fn entities q not-found]
  (cond (id-query? id-key q) (get entities q not-found)
        (map? q) (or (first (filter #(matches? q %)
                              (sort-by sort-fn value-order (vals entities))))
                     not-found)
        :else not-found))

(defn- put
  "Put `e` into `entities` (`{id-query entity}`) at query `q`, which is nil
   where an entity is added without one: nil removes the entities matching
   `q`, and without a query is no entity, so it changes nothing; a sequential
   puts each without a query, a map is keyed by its id (or by `q` when it has
   none)."
  {:examples
     {[:id {{:id 1} {:id 1}} nil {:id 2}] {{:id 1} {:id 1} {:id 2} {:id 2}}
      ;; nil without a query is no entity
      [:id {{:id 1} {:id 1}} nil nil] {{:id 1} {:id 1}}
      [:id {} nil nil] {}
      [:id {{:id 1} {:id 1}} nil [{:id 2} nil [nil {:id 3}] nil]]
        {{:id 1} {:id 1} {:id 2} {:id 2} {:id 3} {:id 3}}
      ;; nil at a query removes what matches it
      [:id {{:id 1} {:id 1} {:id 2} {:id 2}} {:id 1} nil] {{:id 2} {:id 2}}
      [:id {{:id 1} {:id 1 :by "bob"} {:id 2} {:id 2 :by "ann"}} {:by "bob"}
       nil]
        {{:id 2} {:id 2 :by "ann"}}
      [:id {{:id 1} {:id 1}} {} nil] {}
      [:id {{:id 1} {:id 1}} nil [{:id 2} [{:id 3} nil] {:id 4}]]
        (partial
          =
          {{:id 1} {:id 1} {:id 2} {:id 2} {:id 3} {:id 3} {:id 4} {:id 4}})}}
  [id-key entities q e]
  (cond (and (nil? q) (nil? e)) entities
        (nil? e) (if (id-query? id-key q)
                   (dissoc entities q)
                   (into {} (remove (fn [[_ v]] (matches? q v))) entities))
        (sequential? e) (reduce #(put id-key %1 nil %2) entities e)
        :else (let [id (get e id-key)]
                (cond (some? id) (assoc entities {id-key id} e)
                      (id-query? id-key q) (assoc entities q e)
                      :else (throw (ex-info "Entity has no id"
                                            {:id-key id-key :entity e}))))))

#?(:clj
     (deftype EntityColl [id-key sort-fn entities]
       clojure.lang.ILookup
         (valAt [_ q] (lookup id-key sort-fn entities q nil))
         (valAt [_ q not-found] (lookup id-key sort-fn entities q not-found))
       clojure.lang.Associative
         (containsKey [_ q]
           (not (identical? ::none (lookup id-key sort-fn entities q ::none))))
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
         (seq [_] (seq (sort-by sort-fn value-order (vals entities))))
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
         (-contains-key? [_ q]
           (not (identical? ::none (lookup id-key sort-fn entities q ::none))))
         (-assoc [_ q e] (EntityColl. id-key sort-fn (put id-key entities q e)))
       ICollection
         (-conj [_ e] (EntityColl. id-key sort-fn (put id-key entities nil e)))
       IEmptyableCollection
         (-empty [_] (EntityColl. id-key sort-fn {}))
       ICounted
         (-count [_] (count entities))
       ISeqable
         (-seq [_] (seq (sort-by sort-fn value-order (vals entities))))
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
   (default `id-key`). Ids and sort values may be of any types: those that
   compare with each other are in their natural order, others in a consistent
   one. A nil added to it, by `conj` or within a list, is no
   entity and changes nothing; only `(assoc coll query nil)` removes."
  ([id-key] (entity-coll id-key id-key))
  ([id-key sort-fn] (->EntityColl id-key sort-fn {})))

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
  {:examples
     {[:id [{:id 1} nil {:id 2}]] (partial = {{:id 1} {:id 1} {:id 2} {:id 2}})
      [:id (array-map {:id 1} {:id 1} nil nil)] (partial = {{:id 1} {:id 1}})
      [:id {{:id 1} {:id 1} {:id 2} [{:id 2} nil]}]
        (partial = {{:id 1} {:id 1} {:id 2} {:id 2}})}}
  [id-key v]
  (cond (instance? EntityColl v) (.-entities ^EntityColl v)
        (map? v) (reduce-kv (fn [m q e] (put id-key m q e)) {} v)
        (nil? v) nil
        :else (put id-key {} nil (vec v))))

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

(defn- gone-paths
  "The paths to put a tombstone on when all of `v`, stored data at `path`, is
   removed: each entity of a declared collection in it, which also removes what
   is in the entity, and each leaf outside of those."
  {:examples
     {[{[:posts] :id} [:posts] {{:id 1} {:id 1 :t "a"} {:id 2} {:id 2}}]
        (fn [paths] (= #{[:posts {:id 1}] [:posts {:id 2}]} (set paths)))
      ;; a collection in a map that is removed
      [{[:board :posts] :id} [:board]
       {:name "b" :posts {{:id 1} {:id 1 :t "a"}}}]
        (fn [paths] (= #{[:board :name] [:board :posts {:id 1}]} (set paths)))
      ;; a collection inside an entity of another
      [{[:posts] :id [:posts {:id 1} :notes] :id} [:posts {:id 1} :notes]
       {{:id 7} {:id 7 :n 1}}]
        [[:posts {:id 1} :notes {:id 7}]]
      [{[:posts] :id [:posts {:id 1} :notes] :id} [:posts]
       {{:id 1} {:id 1 :notes {{:id 7} {:id 7 :n 1}}}}]
        [[:posts {:id 1}]]
      [{[:posts] :id} [:posts] {}] empty?
      ;; no collection
      [{} [:a] {:b {:c 1}}] [[:a :b :c]]
      [{} [:a] 1] [[:a]]}}
  [collections path v]
  (cond (not (container? collections path v)) [path]
        (contains? collections path) (map #(conj path %) (keys v))
        :else (mapcat (fn [[k child]]
                        (gone-paths collections (conj path k) child))
                v)))

(defn- replaced-leaves
  "`[[path value-or-::gone] ...]` for what differs at `path` between `before`,
   stored data, and `after`, normalized, where at most one of them is a
   container or either is `::absent`: the leaves of `after` that `before` does
   not have, and what of `before` is gone (see `gone-paths`)."
  {:examples {[{} [:a] 1 2] [[[:a] 2]]
              [{} [:a] 1 ::absent] [[[:a] ::gone]]
              [{} [:a] ::absent {:b 1}] [[[:a :b] 1]]
              [{} [:a] 1 {:b 1}] [[[:a :b] 1] [[:a] ::gone]]
              [{} [:a] {:b 1} 2] [[[:a] 2] [[:a :b] ::gone]]
              ;; a collection that is removed: its entity, not the leaves of that
              [{[:posts] :id} [:posts] {{:id 1} {:id 1 :t "a"}} ::absent]
                [[[:posts {:id 1}] ::gone]]
              [{[:posts] :id} [:posts] ::absent {{:id 1} {:id 1}}]
                [[[:posts {:id 1} :id] 1]]
              [{[:posts] :id} [:posts] {} ::absent] []}}
  [collections path before after]
  (let [leaves
          (fn [v]
            (if (= ::absent v) {} (into {} (leaves-of collections path v))))
        old (leaves before)
        new (leaves after)
        ;; `after` is no container here if `before` is one, so nothing in
        ;; `before` is left
        gone (if (container? collections path before)
               (gone-paths collections path before)
               (remove #(contains? new %) (keys old)))]
    (concat (for [[p v] new
                  :when (not (value/same-value? v (get old p ::absent)))]
              [p v])
            (for [p gone] [p ::gone]))))

(defn- diff-walk
  "`[[path value-or-::gone] ...]` for the leaves that differ between `before`
   (stored data) and `after`. Identical subtrees are skipped, so the cost
   follows what changed, not the size of the data. An entity of a declared
   collection that is removed, by itself, with its collection or with a map
   above that, is gone as one, not leaf by leaf."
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
            :else (replaced-leaves collections path before after)))))

(defn- keyed-by-id
  "The value at `path` in `tree`, what a user or source has, or `::absent`,
   where every declared collection on the way, and at the end, is read by id:
   a set, or a map with an entity under another query, becomes `{id-query
   entity}`. In others an entity is found by its id as they are."
  {:examples
     {[{[:posts] :id} {:posts {{:by "bob"} {:id 1 :by "bob"}}} [:posts]]
        {{:id 1} {:id 1 :by "bob"}}
      [{[:posts] :id} {:posts #{{:id 1 :by "bob"}}} [:posts {:id 1} :by]] "bob"
      [{[:posts] :id} {:posts [{:id 1 :by "bob"}]} [:posts]] [{:id 1 :by "bob"}]
      [{[:posts] :id} {:posts {{:id 1} {:n 1}}} [:posts {:id 1}]] {:n 1}
      ;; a collection inside an entity of another
      [{[:posts] :id [:posts {:id 1} :notes] :id}
       {:posts [{:id 1 :notes #{{:id 7 :n 1}}}]}
       [:posts {:id 1} :notes {:id 7}]]
        {:id 7 :n 1}
      [{[:posts] :id} {:posts #{}} [:posts {:id 1}]] ::absent
      [{[:posts] :id} {} [:posts]] ::absent
      [{} {:tags #{:x}} [:tags]] #{:x}}}
  [collections tree path]
  (loop [i 0
         v tree]
    (let [id-key (get collections (subvec path 0 i))
          other-keys? (and id-key
                           (or (set? v)
                               (and (map? v)
                                    (not (every? #(id-query? id-key %)
                                                 (keys v))))))
          v (if other-keys? (entities-map id-key v) v)]
      (if (= i (count path))
        v
        (recur (inc i) (path/get-path v [(nth path i)] ::absent))))))

(defn- queried-at
  "Where in `path` an entity of a declared collection is named by something
   else than its id alone, e.g. 1 for `[:posts {:author \"bob\"}]`; nil when
   nowhere."
  {:examples {[{[:posts] :id} [:posts {:author "bob"} :title]] 1
              [{[:posts] :id} [:posts {:id 1 :author "bob"}]] 1
              [{[:shop :items] :id} [:shop :items {:sku "a"}]] 2
              [{[:posts] :id} [:posts {:id 1} :title]] nil
              [{[:posts] :id} [:posts]] nil
              [{[:posts] :id} [:tags {:author "bob"}]] nil
              [{[:posts] :id} []] nil}}
  [collections path]
  (first (filter (fn [i]
                   (when-let [id-key (get collections (subvec path 0 i))]
                     (not (id-query? id-key (nth path i)))))
           (range (count path)))))

(defn- id-query-of
  "The id query that `entity` is stored under. Throws when it has no id, as
   `put` does."
  {:examples {[:id {:id 1 :author "bob"}] {:id 1}}}
  [id-key entity]
  (ffirst (put id-key {} nil entity)))

(defn- ids-matching
  "The id queries of the entities of `coll` that `q` matches, the one a lookup
   finds first. `coll` is `{id-query entity}`, looked up in `sort-fn` order, an
   `EntityColl`, which has its own, or what a user or source has there, e.g. a
   vector, in which `q` may be a position too."
  {:examples
     {[:id :id {{:id 2} {:id 2 :by "bob"} {:id 1} {:id 1 :by "bob"}}
       {:by "bob"}]
        [{:id 1} {:id 2}]
      [:id :n {{:id 2} {:id 2 :by "bob" :n 1} {:id 1} {:id 1 :by "bob" :n 2}}
       {:by "bob"}]
        [{:id 2} {:id 1}]
      [:id :id [{:id 2 :by "bob"} {:id 3 :by "ann"} {:id 1 :by "bob"}]
       {:by "bob"}]
        [{:id 2} {:id 1}]
      [:id :id (conj (entity-coll :id) {:id 1 :by "bob"}) {:by "bob"}] [{:id 1}]
      [:id :id [{:id 1 :by "bob"}] {:by "nobody"}] []
      [:id :id [{:id 1 :by "bob"}] 0] [{:id 1}]
      [:id :id {{:id 1} {:id 1 :by "bob"}} 0] nil
      ;; a copy stored under another query is not an entity's place
      [:id :id {{:by "bob"} {:id 1 :by "bob"}} {:by "bob"}] []
      [:id :id nil {:by "bob"}] []}}
  [id-key sort-fn coll q]
  (let [[order entities] (cond (instance? EntityColl coll)
                                 [(.-sort-fn ^EntityColl coll)
                                  (.-entities ^EntityColl coll)]
                               (map? coll) [sort-fn coll])]
    (cond entities (when (map? q)
                     (->> entities
                          (filter (fn [[k e]]
                                    (and (id-query? id-key k) (matches? q e))))
                          (sort-by (comp order val) value-order)
                          (mapv key)))
          (map? q) (mapv #(id-query-of id-key %) (path/query-matches coll [] q))
          :else (when-some [e (path/get-path coll [q] nil)]
                  [(id-query-of id-key e)]))))

(defn- ids-named
  "The entities that a query stands for in an edit, when it matched those of
   `held` before and matches those of `found` after, each with the one a lookup
   finds first: the one it finds now, the one it found before, and those it no
   longer finds, which were removed or changed in what it asks for."
  {:examples {[[{:id 1}] [{:id 1}]] [{:id 1}]
              [[{:id 1}] []] [{:id 1}]
              [[] [{:id 1}]] [{:id 1}]
              ;; the same two, in another order
              [[{:id 1} {:id 2}] [{:id 2} {:id 1}]] [{:id 2} {:id 1}]
              [[{:id 1} {:id 2}] [{:id 1} {:id 2}]] [{:id 1}]
              [[{:id 1} {:id 2}] [{:id 1}]] [{:id 1} {:id 2}]
              [[{:id 1} {:id 2}] []] [{:id 1} {:id 2}]
              [nil nil] []}}
  [held found]
  (distinct (concat (take 1 found) (take 1 held) (remove (set found) held))))

(defn- paths-by-id
  "The paths that `path` comes to in stored data: an entity of a declared
   collection that it names by another query is addressed by its id (see
   `ids-named`), and there is none when that finds nothing. So too for each
   collection further down the path. `before` is stored data, `after` what it
   became, read as `keyed-by-id` says; `sort-fns` are those of the collections
   that are not in the order of their id. A path into a collection that
   `before` does not have stays: all of that collection is new."
  {:examples
     {[{[:posts] :id} nil {:posts {{:id 1} {:id 1 :by "bob"}}}
       {:posts [{:id 1 :by "bob"}]} [:posts {:by "bob"} :title]]
        [[:posts {:id 1} :title]]
      [{[:posts] :id} nil {:posts {{:id 1} {:id 1 :by "bob"}}}
       {:posts [{:id 1 :by "carl"}]} [:posts {:by "bob"}]]
        [[:posts {:id 1}]]
      [{[:posts] :id} nil {:posts {{:id 1} {:id 1 :by "bob"}}}
       {:posts [{:id 1 :by "carl"}]} [:posts {:by "carl"}]]
        [[:posts {:id 1}]]
      [{[:posts] :id} nil {:posts {{:id 1} {:id 1 :by "bob"}}} {:posts []}
       [:posts {:by "bob"}]]
        [[:posts {:id 1}]]
      [{[:posts] :id} nil {:posts {}} {:posts []} [:posts {:by "bob"}]] []
      [{[:posts] :id} nil {} {:posts [{:id 1 :by "bob"}]} [:posts {:by "bob"}]]
        [[:posts {:by "bob"}]]
      [{[:posts] :id} nil {:posts {}} {:posts []} [:posts {:id 1}]] [[:posts
                                                                      {:id 1}]]
      ;; what was found first before is so in the order of the sort
      [{[:posts] :id} {[:posts] :n}
       {:posts {{:id 1} {:id 1 :by "bob" :n 2} {:id 2} {:id 2 :by "bob" :n 1}}}
       {:posts [{:id 1 :by "bob" :n 2} {:id 2 :by "bob" :n 1}]}
       [:posts {:by "bob"}]]
        [[:posts {:id 1}] [:posts {:id 2}]]
      ;; found only now, in a set inside an entity found by a query
      [{[:posts] :id [:posts {:id 1} :notes] :id} nil
       {:posts {{:id 1} {:id 1 :by "bob" :notes {}}}}
       {:posts [{:id 1 :by "bob" :notes #{{:id 7 :by "ann"}}}]}
       [:posts {:by "bob"} :notes {:by "ann"}]]
        [[:posts {:id 1} :notes {:id 7}]]}}
  [collections sort-fns before after path]
  (let [i (queried-at collections path)
        at (when i (subvec path 0 i))
        held (when i (path/get-path before at nil))]
    (if-not (map? held)
      [path]
      (let [id-key (get collections at)
            sort-fn (get sort-fns at id-key)
            q (nth path i)]
        (mapcat
          #(paths-by-id collections sort-fns before after (assoc path i %))
          (ids-named (ids-matching id-key sort-fn held q)
                     (ids-matching id-key
                                   sort-fn
                                   (keyed-by-id collections after at)
                                   q)))))))

(defn- diff-at
  "`diff-walk` limited to the subtrees at `paths`, for an `after` that is
   known to differ from `before` only there. Each walk starts at the
   highest point on its path where `before` is not a map, since `after` may
   have replaced a value there with a map.

   An entity of a declared collection is compared where it is stored, under
   its id, by whatever query a path names it (see `paths-by-id`), and in
   whatever form `after` has the collection (see `keyed-by-id`): no path
   makes a second copy of it, and what did not change is not in the answer."
  {:examples {[{[:posts] :id} nil {:posts {{:id 1} {:id 1 :by "bob" :n 1}}}
               {:posts [{:id 1 :by "bob" :n 1}]} [[:posts {:by "bob"}]]]
                []
              [{[:posts] :id} nil {:posts {{:id 1} {:id 1 :by "bob" :n 1}}}
               {:posts [{:id 1 :by "bob" :n 2}]}
               [[:posts {:by "bob"}] [:posts {:id 1}]]]
                [[[:posts {:id 1} :n] 2]]
              [{[:posts] :id} nil {:posts {{:id 1} {:id 1 :by "bob" :n 1}}}
               {:posts []} [[:posts {:by "bob"}]]]
                [[[:posts {:id 1}] ::gone]]
              ;; a set inside an entity that is found by a query
              [{[:posts] :id [:posts {:id 1} :notes] :id} nil
               {:posts {{:id 1}
                          {:id 1 :by "bob" :notes {{:id 7} {:id 7 :n 1}}}}}
               {:posts [{:id 1 :by "bob" :notes #{{:id 7 :n 1}}}]}
               [[:posts {:by "bob"} :notes {:n 1}]]]
                []
              [{} nil {:a 1 :b 1} {:a 2 :b 2} [[:a]]] [[[:a] 2]]}}
  [collections sort-fns before after paths]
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
                         (keyed-by-id collections after start))))
    (distinct (mapcat #(paths-by-id collections sort-fns before after %)
                (map vec paths)))))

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

(defn- contents-kind
  "The kind of contents, `:counter` or `:set`, by which cells `a` and `b`
   merge: that of both, or of one when the other is a tombstone. Nil when they
   are last-writer-wins."
  {:examples {[{:counter {}} {:counter {}}] :counter
              [{:deleted true} {:set {}}] :set
              [{:counter {}} {:deleted true}] :counter
              [{:counter {}} {:set {}}] nil
              [{:deleted true} {:deleted true}] nil
              [{:value 1} {:deleted true}] nil
              [{:value 1} {:counter {}}] nil}}
  [a b]
  (some (fn [kind]
          (when (and (some #(contains? % kind) [a b])
                     (every? #(or (contains? % kind) (:deleted %)) [a b]))
            kind))
        [:counter :set]))

(defn- removal
  "The stamp, `[hlc actor]` as `entry-order` has it, of the latest removal at
   its own path that `cell` knows of: a tombstone's own, or what a counter or
   set keeps as `:removed`; nil when there is none."
  {:examples {[{:deleted true :hlc [2 0] :actor :b}] [[2 0] ":b"]
              [{:counter {} :hlc [3 0] :actor "c" :removed [[2 0] "b"]}] [[2 0]
                                                                          "b"]
              [{:counter {} :hlc [3 0] :actor "c"}] nil
              [nil] nil}}
  [cell]
  (if (:deleted cell)
    (entry-order [(:hlc cell) (:actor cell)])
    (:removed cell)))

(defn- outlives?
  "Is what was made under `tag`, a tag or a bare actor, later than the removal
   stamped `removed`? At the same time the actor decides, as between cells. A
   bare actor has no time, so it is older than any edit."
  {:examples {[[[2 0] "b"] [[3 0] "a"]] true
              [[[2 0] "b"] [[1 0] "c"]] false
              [[[2 0] "b"] [[2 0] "c"]] true
              [[[2 0] "b"] [[2 0] "a"]] false
              [[[2 0] "b"] [[2 0] "b"]] false
              [[[2 0] "b"] "c"] false}}
  [removed tag]
  (pos? (compare (entry-order tag) removed)))

(defn- entries-left
  "Those of a counter's `entries` that outlive the removal `removed`."
  {:examples
     {[[[2 0] "b"]
       {"c" {:p 9 :n 0} [[1 0] "a"] {:p 5 :n 0} [[3 0] "c"] {:p 1 :n 0}}]
        {[[3 0] "c"] {:p 1 :n 0}}
      [[[2 0] "b"] {}] {}}}
  [removed entries]
  (into {} (filter (fn [[k _]] (outlives? removed k))) entries))

(defn- ops-left
  "The elements of a set, `{element {:add tags :rem tags}}`, with only the
   tags that outlive the removal `removed`, and without the elements that have
   none. A removed tag goes as its add does: that is ended whenever it comes."
  {:examples {[[[2 0] "b"]
               {:old {:add #{[[1 0] "a"]}}
                :new {:add #{[[1 0] "a"] [[3 0] "c"]} :rem #{[[1 0] "a"]}}
                :gone {:rem #{[[3 0] "c"]}}}]
                {:new {:add #{[[3 0] "c"]} :rem #{}}
                 :gone {:add #{} :rem #{[[3 0] "c"]}}}
              [[[2 0] "b"] {}] {}}}
  [removed elements]
  (let [left (fn [tags] (into #{} (filter #(outlives? removed %)) tags))]
    (into {}
          (keep (fn [[e ops]]
                  (let [added (left (:add ops))
                        gone (left (:rem ops))]
                    (when (or (seq added) (seq gone))
                      [e {:add added :rem gone}]))))
          elements)))

(defn- merge-sets
  "The `:set` of cells `a` and `b` merged: of each element, every tag added
   and every tag removed."
  {:examples {[{:set {:x {:add #{[[1 0] "a"]}}}}
               {:set {:x {:rem #{[[1 0] "a"]}} :y {:add #{[[2 0] "b"]}}}}]
                {:set {:x {:add #{[[1 0] "a"]} :rem #{[[1 0] "a"]}}
                       :y {:add #{[[2 0] "b"]}}}}
              [{} {:set {:y {:add #{[[2 0] "b"]}}}}]
                {:set {:y {:add #{[[2 0] "b"]}}}}}}
  [a b]
  {:set (merge-with (fn [x y]
                      {:add (into (or (:add x) #{}) (:add y))
                       :rem (into (or (:rem x) #{}) (:rem y))})
                    (:set a)
                    (:set b))})

(defn- merged-contents
  "The contents of `kind` of cells `a` and `b` merged, one of which may be a
   tombstone, without what the latest removal that either knows of has ended,
   and with the stamp of that as `:removed`."
  {:examples {[:counter {:deleted true :hlc [2 0] :actor "b"}
               {:counter {[[1 0] "a"] {:p 5 :n 0} [[3 0] "c"] {:p 1 :n 0}}
                :hlc [3 0]
                :actor "c"}]
                {:counter {[[3 0] "c"] {:p 1 :n 0}} :removed [[2 0] "b"]}
              [:set {:set {:x {:add #{[[1 0] "a"]}}} :hlc [1 0] :actor "a"}
               {:deleted true :hlc [2 0] :actor "b"}]
                {:set {} :removed [[2 0] "b"]}
              [:set {:set {:x {:add #{[[1 0] "a"]}}}} {:set {}}]
                {:set {:x {:add #{[[1 0] "a"]}}}}}}
  [kind a b]
  (let [removed (latest [(removal a) (removal b)])
        held #(if (:deleted %) {} %)
        [merge-kind left] (case kind
                            :counter [merge-counters entries-left]
                            :set [merge-sets ops-left])
        contents (merge-kind (held a) (held b))]
    (if removed
      (assoc contents
        kind (left removed (get contents kind))
        :removed removed)
      contents)))

(defn- merge-cell
  "Merge two cells for the same path. Two counters or two sets merge their
   contents, stamped with the later of the two. A tombstone ends what a
   counter or set holds from before it, and the merged cell keeps its stamp as
   `:removed`, so that older changes that arrive later are ended too; it is
   the tombstone itself when that is the later and nothing outlives it.
   Anything else is last-writer-wins. The order of merging makes no
   difference."
  {:examples
     {[nil {:value 1 :hlc [1 0] :actor "a"}] {:value 1 :hlc [1 0] :actor "a"}
      [{:value 1 :hlc [1 0] :actor "a"} {:deleted true :hlc [2 0] :actor "b"}]
        {:deleted true :hlc [2 0] :actor "b"}
      ;; all that was counted is older than the tombstone
      [{:counter {[[1 0] "a"] {:p 5 :n 0}} :hlc [1 0] :actor "a"}
       {:deleted true :hlc [2 0] :actor "b"}]
        {:deleted true :hlc [2 0] :actor "b"}
      ;; a later counter remembers the tombstone
      [{:deleted true :hlc [2 0] :actor "b"}
       {:counter {[[3 0] "c"] {:p 1 :n 0}} :hlc [3 0] :actor "c"}]
        {:counter {[[3 0] "c"] {:p 1 :n 0}}
         :hlc [3 0]
         :actor "c"
         :removed [[2 0] "b"]}
      ;; which ends an older entry that arrives last
      [{:counter {[[3 0] "c"] {:p 1 :n 0}}
        :hlc [3 0]
        :actor "c"
        :removed [[2 0] "b"]}
       {:counter {[[1 0] "a"] {:p 5 :n 0}} :hlc [1 0] :actor "a"}]
        {:counter {[[3 0] "c"] {:p 1 :n 0}}
         :hlc [3 0]
         :actor "c"
         :removed [[2 0] "b"]}
      ;; a tombstone that arrives last ends only what is older
      [{:set {:old {:add #{[[1 0] "a"]}} :new {:add #{[[3 0] "c"]}}}
        :hlc [3 0]
        :actor "c"} {:deleted true :hlc [2 0] :actor "b"}]
        {:set {:new {:add #{[[3 0] "c"]} :rem #{}}}
         :hlc [3 0]
         :actor "c"
         :removed [[2 0] "b"]}}}
  [current cell]
  (let [later (if (or (nil? current) (wins? cell current)) cell current)
        kind (when current (contents-kind current cell))]
    (if (nil? kind)
      later
      (let [contents (merged-contents kind current cell)]
        (if (and (:deleted later) (empty? (get contents kind)))
          later
          (merge (dissoc later :deleted :since :removed) contents))))))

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
  "The cell for the change that made a set `v`, by someone who saw what
   `set-seen` answers: a new tag for each element that was not shown, and the
   removal of the tags held of each that is not in `v`. Nil when nothing
   changed, unless the set is to be written anew."
  {:examples
     {[{:shown #{:a :b}
        :held {:a #{[[1 0] "c"]} :b #{[[1 0] "c"]}}
        :anew? false} "c" [5 0] #{:b :c}]
        {:set {:c {:add #{[[5 0] "c"]}} :a {:rem #{[[1 0] "c"]}}}
         :hlc [5 0]
         :actor "c"}
      [{:shown #{:a} :held {:a #{[[1 0] "c"]}} :anew? false} "c" [5 0] #{:a}]
        nil
      ;; the same elements, after what held them was removed
      [{:shown #{} :held {:a #{[[1 0] "c"]}} :anew? true} "c" [5 0] #{:a}]
        {:set {:a {:add #{[[5 0] "c"]}}} :hlc [5 0] :actor "c"}
      ;; an old element that is not given again does not come back
      [{:shown #{} :held {:a #{[[1 0] "c"]}} :anew? true} "c" [5 0] #{:b}]
        {:set {:b {:add #{[[5 0] "c"]}} :a {:rem #{[[1 0] "c"]}}}
         :hlc [5 0]
         :actor "c"}
      [{:shown #{} :held {} :anew? true} "c" [5 0] #{}]
        {:set {} :hlc [5 0] :actor "c"}
      [{:shown #{} :held {} :anew? false} "c" [5 0] #{}] nil}}
  [{:keys [shown held anew?]} actor ts v]
  (let [v (set v)
        added
          (for [e v :when (not (contains? shown e))] [e {:add #{[ts actor]}}])
        removed
          (for [[e tags] held :when (not (contains? v e))] [e {:rem tags}])
        ops (into {} (concat added removed))]
    (when (or anew? (seq ops)) {:set ops :hlc ts :actor actor})))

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

(defn- set-seen
  "What an edit of the set at `path` is made on: the elements `:shown` by the
   state's data, none when a removal or a value above has ended the cell there;
   the tags `:held` by that cell, `{element tags}`, of every element in it,
   shown or not; and whether the set is to be written `:anew?`, even when it is
   empty: it is not shown, but was held or removed before, there or above."
  {:examples
     {[{:cells {:a {:t {::cell {:set {:x {:add #{[[1 0] "s"]}}}
                                :hlc [1 0]
                                :actor "s"}}}}
        :data {:a {:t #{:x}}}} [:a :t]]
        {:shown #{:x} :held {:x #{[[1 0] "s"]}} :anew? false}
      ;; older than the tombstone above it: held, but not shown
      [{:cells {:a {::cell {:deleted true :hlc [4 0] :actor "s"}
                    :t {::cell {:set {:x {:add #{[[1 0] "s"]}}}
                                :hlc [1 0]
                                :actor "s"}}}}
        :data {}} [:a :t]]
        {:shown #{} :held {:x #{[[1 0] "s"]}} :anew? true}
      ;; removed above, without a cell of its own
      [{:cells {:a {::cell {:deleted true :hlc [4 0] :actor "s"}}} :data {}}
       [:a :t]]
        {:shown #{} :held {} :anew? true}
      ;; removed itself, as where a map outside collections was removed
      [{:cells {:a {:t {::cell {:deleted true :hlc [4 0] :actor "s"}}}}
        :data {}} [:a :t]]
        {:shown #{} :held {} :anew? true}
      ;; an element that was removed is not held
      [{:cells {:t {::cell {:set {:x {:add #{[[1 0] "s"]} :rem #{[[1 0] "s"]}}}
                            :hlc [2 0]
                            :actor "s"}}}
        :data {:t #{}}} [:t]]
        {:shown #{} :held {} :anew? false}
      [{:cells {} :data {}} [:a :t]] {:shown #{} :held {} :anew? false}}}
  [{:keys [cells data]} path]
  (let [held (into {}
                   (for [[e ops] (:set (live-cell cells path))
                         :when (present? ops)]
                     [e (set (:add ops))]))
        shown? (not= ::absent (get-in data path ::absent))]
    {:shown (if shown? (set (keys held)) #{})
     :held held
     :anew? (and (not shown?)
                 (or (some? (get-in cells (conj path ::cell)))
                     (some? (removed-at cells path))))}))

(defn- set-shown?
  "Does the state's data show, at `path`, the set that a `:set` cell holds
   there? Not where the cell is missing, removed or last-writer-wins, nor where
   the data has another value there or a whole value above, e.g. a list with a
   set in it."
  {:examples {[{:cells {:t {::cell {:set {} :hlc [1 0] :actor "s"}}}
                :data {:t #{}}} [:t]]
                true
              [{:cells {} :data {}} [:a :t]] false
              ;; removed above
              [{:cells {:a {::cell {:deleted true :hlc [4 0] :actor "s"}
                            :t {::cell {:set {} :hlc [1 0] :actor "s"}}}}
                :data {}} [:a :t]]
                false
              ;; a last-writer-wins value
              [{:cells {:t {::cell {:value "x" :hlc [1 0] :actor "s"}}}
                :data {:t "x"}} [:t]]
                false
              [{:cells {:t {::cell {:value #{:x} :hlc [1 0] :actor "s"}}}
                :data {:t #{:x}}} [:t]]
                false
              ;; the set shown is part of a list stored whole
              [{:cells {:l {::cell {:value [{:t #{}}] :hlc [2 0] :actor "s"}
                            0 {:t {::cell {:set {} :hlc [1 0] :actor "c"}}}}}
                :data {:l [{:t #{}}]}} [:l 0 :t]]
                false}}
  [{:keys [cells data]} path]
  (and (contains? (live-cell cells path) :set)
       (set?
         (reduce (fn [v k] (if (map? v) (get v k) (reduced nil))) data path))))

(defn- set-change
  "The cell for the change that made the set at `path` of `state` `v`, or nil
   when nothing changed (see `set-cell`). An empty set is a value like any
   other: where no set is shown yet, it is recorded as a cell with no
   elements."
  {:examples
     {[{:cells {} :data {}} [:t] "c" [5 0] #{}] {:set {} :hlc [5 0] :actor "c"}
      ;; in place of another value
      [{:cells {:t {::cell {:value "x" :hlc [1 0] :actor "c"}}} :data {:t "x"}}
       [:t] "c" [5 0] #{}]
        {:set {} :hlc [5 0] :actor "c"}
      ;; there again, unchanged
      [{:cells {:t {::cell {:set {} :hlc [1 0] :actor "c"}}} :data {:t #{}}}
       [:t] "c" [5 0] #{}]
        nil
      [{:cells {:t {::cell
                      {:set {:x {:add #{[[1 0] "c"]}}} :hlc [1 0] :actor "c"}}}
        :data {:t #{:x}}} [:t] "c" [5 0] #{}]
        {:set {:x {:rem #{[[1 0] "c"]}}} :hlc [5 0] :actor "c"}
      [{:cells {} :data {}} [:t] "c" [5 0] #{:x}]
        {:set {:x {:add #{[[5 0] "c"]}}} :hlc [5 0] :actor "c"}
      ;; nil is no set
      [{:cells {} :data {}} [:t] "c" [5 0] nil] nil}}
  [state path actor ts v]
  (let [first-empty? (and (= #{} v) (not (set-shown? state path)))]
    (set-cell (cond-> (set-seen state path) first-empty? (assoc :anew? true))
              actor
              ts
              v)))

(defn- cells-for
  "The delta of `changes`, `[[path value-or-::gone] ...]`, made by `actor` on
   `state`. `stamp-of` is a fn of a path giving the stamp of its change. A
   counter or set is compared with what the state shows of it: one that was
   removed with something above it is written anew, also when it is equal to
   what it was before, and one that is not there yet is written also when it is
   zero or empty."
  {:examples {[{} {:cells {} :data {}} {[:a] [1 0] [:b] [2 0]} "a"
               [[[:a] 1] [[:b] ::gone]]]
                {[:a] {:value 1 :hlc [1 0] :actor "a"}
                 [:b] {:deleted true :hlc [2 0] :actor "a"}}}}
  [types state stamp-of actor changes]
  (into {}
        (keep (fn [[path v]]
                (let [ts (stamp-of path)]
                  (when-let [cell (cond (= ::gone v)
                                          {:deleted true :hlc ts :actor actor}
                                        :else
                                          (case (type-at types path)
                                            :counter (counter-cell
                                                       (counter-seen state path)
                                                       actor
                                                       ts
                                                       v)
                                            :set
                                              (set-change state path actor ts v)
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
  {:examples {[[1000 9223372036854775807]] false}}
  [h]
  (sg.flybot.lasagna.sync.hlc/timestamp? h))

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
   an entity's own path), or nil. `:removed` is for merging to say: a client
   that removes an attribute sends a tombstone, whose time is checked."
  {:examples {[{[:n] :counter} [:n] false
               {:counter {[[3 0] "c"] {:p 1 :n 0}} :hlc [3 0] :actor "c"}]
                nil
              [{[:n] :counter} [:n] false
               {:counter {[[3 0] "c"] {:p 1 :n 0}}
                :hlc [3 0]
                :actor "c"
                :removed [[2 0] "b"]}]
                "a client's :counter or :set cell has no :removed"
              [{[:t] :set} [:t] false
               {:set {:x {:add #{[[3 0] "c"]}}}
                :hlc [3 0]
                :actor "c"
                :removed [[2 0] "b"]}]
                "a client's :counter or :set cell has no :removed"
              [{[:t] :set} [:t] false {:deleted true :hlc [3 0] :actor "c"}]
                nil}}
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
          (and t (not (:deleted cell)) (contains? cell :removed))
            "a client's :counter or :set cell has no :removed"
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

(defn- removed-with?
  "Does `delta` remove something above `path`, no earlier than `cell`, its
   tombstone at `path`? Then `cell` removes nothing that this does not."
  {:examples {[{[:posts {:id 1}] {:deleted true :hlc [5 0] :actor "c"}}
               [:posts {:id 1} :id] {:deleted true :hlc [5 0] :actor "c"}]
                true
              [{[:posts {:id 1}] {:deleted true :hlc [6 0] :actor "c"}}
               [:posts {:id 1} :notes {:id 7} :id]
               {:deleted true :hlc [5 0] :actor "c"}]
                true
              ;; an entity written again between the two would lose its id alone
              [{[:posts {:id 1}] {:deleted true :hlc [4 0] :actor "c"}}
               [:posts {:id 1} :id] {:deleted true :hlc [5 0] :actor "c"}]
                false
              [{[:posts {:id 1} :id] {:deleted true :hlc [5 0] :actor "c"}}
               [:posts {:id 1} :id] {:deleted true :hlc [5 0] :actor "c"}]
                false
              [{[:posts {:id 2}] {:deleted true :hlc [5 0] :actor "c"}}
               [:posts {:id 1} :id] {:deleted true :hlc [5 0] :actor "c"}]
                false
              ;; not a cell that a client may send
              [{[:posts {:id 1}] {:deleted true :hlc "now" :actor "c"}}
               [:posts {:id 1} :id] {:deleted true :hlc [5 0] :actor "c"}]
                false}}
  [delta path cell]
  (boolean (some (fn [i]
                   (let [above (get delta (subvec path 0 i))]
                     (and (:deleted above)
                          (hlc? (:hlc above))
                          (not (wins? cell above)))))
                 (range (count path)))))

(defn- id-problem
  "Why a client may not send `cell` at `path`, one of `delta`, for the sake of
   an entity's id, or nil: in a declared collection the id attribute is the id
   in the path, so a cell there makes that very value, and none is below it. It
   is removed only with its entity, see `removed-with?`. An attribute of the
   same name deeper in the entity, or outside declared collections, is no id.
   `path` and `cell` are such that `path-problem` and `cell-problem` find
   nothing wrong with them."
  {:examples
     {[{[:posts] :id} {} [:posts {:id 5} :id] {:value 5}] nil
      [{[:posts] :id} {} [:posts {:id 5} :id] {:value 1}]
        "the :id of an entity is the id in its path"
      [{[:posts] :id} {} [:posts {:id 5} :id] {:value "5"}]
        "the :id of an entity is the id in its path"
      [{[:posts] :id} {} [:posts {:id 5} :id] {:value nil}]
        "the :id of an entity is the id in its path"
      ;; removed alone, also where the id is nil
      [{[:posts] :id} {} [:posts {:id 5} :id]
       {:deleted true :hlc [5 0] :actor "c"}]
        "the :id of an entity is the id in its path"
      [{[:posts] :id} {} [:posts {:id nil} :id]
       {:deleted true :hlc [5 0] :actor "c"}]
        "the :id of an entity is the id in its path"
      ;; removed with its entity
      [{[:posts] :id} {[:posts {:id 5}] {:deleted true :hlc [5 0] :actor "c"}}
       [:posts {:id 5} :id] {:deleted true :hlc [5 0] :actor "c"}]
        nil
      ;; another id is none, also where the entity is removed
      [{[:posts] :id} {[:posts {:id 5}] {:deleted true :hlc [5 0] :actor "c"}}
       [:posts {:id 5} :id] {:value 1 :hlc [5 0] :actor "c"}]
        "the :id of an entity is the id in its path"
      ;; below it
      [{[:posts] :id} {} [:posts {:id 5} :id :id] {:value 5}]
        "the :id of an entity is the id in its path"
      ;; the entity itself, and its other attributes
      [{[:posts] :id} {} [:posts {:id 5}] {:deleted true}] nil
      [{[:posts] :id} {} [:posts {:id 5} :title] {:value "a"}] nil
      [{[:posts] :id} {} [:posts {:id 5} :author :id] {:value 1}] nil
      ;; a collection inside an entity of another
      [{[:posts] :id [:posts {:id 1} :notes] :id} {}
       [:posts {:id 1} :notes {:id 7} :id] {:value 7}]
        nil
      [{[:posts] :id [:posts {:id 1} :notes] :id} {}
       [:posts {:id 1} :notes {:id 7} :id] {:value 1}]
        "the :id of an entity is the id in its path"
      ;; not declared
      [{} {} [:posts {:id 5} :id] {:value 1}] nil}}
  [collections delta path cell]
  (some
    (fn [[c id-key]]
      (let [n (count c)]
        (when (and (< (inc n) (count path))
                   (= c (subvec path 0 n))
                   (= id-key (nth path (inc n)))
                   (not (if (:deleted cell)
                          (removed-with? delta path cell)
                          (and (= (+ 2 n) (count path))
                               (value/same-value? (cell-value cell)
                                                  (get (nth path n) id-key))))))
          (str "the " (pr-str id-key) " of an entity is the id in its path"))))
    collections))

(defn- validate-delta
  {:examples {[{} {} 60000 (constantly 1700000000000)
               {[:title] {:value "a" :hlc [1700000000000 0] :actor "x"}}]
                (partial = {:actor "x"})}}
  [collections types max-drift now delta]
  (let [bad (fn [msg] {:error {:type :invalid-delta :message msg}})]
    (if-not (map? delta)
      (bad "a delta is a map of path to cell")
      (let [problem
              (some
                (fn [[path cell]]
                  (when-let [p (or (path-problem collections path)
                                   (cell-problem
                                     types
                                     path
                                     (= (vec path) (entity-of collections path))
                                     cell)
                                   (id-problem collections delta path cell))]
                    (str (pr-str path) ": " p)))
                delta)
            actors (set (map :actor (vals delta)))]
        (cond problem (bad problem)
              (< 1 (count actors)) (bad "a change comes from one actor")
              (and max-drift
                   (some #(hlc/too-far? (:hlc %) (now) max-drift) (vals delta)))
                {:error {:type :clock-drift
                         :message "Change stamped too far in the future"}}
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

(defn- unheld-reason
  "Why a path of merge type `t`, nil for last-writer-wins, cannot hold `v`, or
   nil when it can. A set is made of any collection, and of nil, which has no
   elements."
  {:examples {[:counter 3] nil
              [:counter 0.5] nil
              [:counter nil] "A :counter must be a number"
              [:counter "many"] "A :counter must be a number"
              [:counter {}] "A :counter must be a number"
              [:set #{:a}] nil
              [:set [:a]] nil
              [:set nil] nil
              [:set 7] "A :set must be a collection"
              [:set :a] "A :set must be a collection"
              [nil nil] nil
              [nil 7] nil}}
  [t v]
  (case t
    :counter (when-not (number? v) "A :counter must be a number")
    :set (when-not (or (nil? v) (seqable? v)) "A :set must be a collection")
    nil))

(defn- misfit
  "What is wrong with a change `[path value-or-::gone]` whose value the merge
   type declared for its place cannot hold, as `{:path :message}`, or nil. A
   value below a `:counter` is there because the counter has a map, which is no
   number: the path is then that of the counter."
  {:examples
     {[{[:n] :counter} [[:n] 3]] nil
      [{[:n] :counter} [[:n] nil]] {:path [:n]
                                    :message "A :counter must be a number"}
      [{[:n] :counter} [[:n] ::gone]] nil
      ;; a map at a counter was walked into
      [{[:n] :counter} [[:n :a] 1]] {:path [:n]
                                     :message "A :counter must be a number"}
      [{[:n] :counter} [[:n :a] ::gone]] nil
      ['{[:posts ?_ :likes] :counter} [[:posts {:id 9} :likes] "x"]]
        {:path [:posts {:id 9} :likes] :message "A :counter must be a number"}
      [{[:t] :set} [[:t] 7]] {:path [:t] :message "A :set must be a collection"}
      [{[:t] :set} [[:t] nil]] nil
      [{[:t] :set} [[:t :a] 1]] nil
      [{[:n] :counter} [[:title] nil]] nil
      [nil [[:n] nil]] nil}}
  [types [path v]]
  (when-not (= ::gone v)
    (let [counter (first (filter #(= :counter (type-at types %))
                           (map #(subvec path 0 %) (range (count path)))))
          reason (if counter
                   (unheld-reason :counter {})
                   (unheld-reason (type-at types path) v))]
      (when reason {:path (or counter path) :message reason}))))

(defn- sliced
  "The delta of those of `cells`, a trie, that overlap `paths`, each as it
   counts there (see `resolved`).
   With `collections` and `types`, only what is at or below `paths`, for a
   state that holds nothing else: of a value stored whole above a path, the
   part there, stamped as the whole is, without what the types declared there
   cannot hold (see `misfit`). Where that has nothing, or what was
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
      ;; a part with a counter that is nil
      [{} '{[:l ?_ :n] :counter}
       {:l {::cell {:value [{:n nil :t 2}] :hlc [3 0] :actor "s"}}} [[:l 0]]]
        {[:l 0 :t] {:value 2 :hlc [3 0] :actor "s"}}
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
                                          (remove #(misfit types %)
                                            (leaves-of collections path part)))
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
   in the source at `now`, each stamped as `source-stamp` says. Where one is a
   value that its merge type cannot hold (see `misfit`), it throws as a tree
   that cannot be read does (see `evaluation/from-tree`), with the reason and
   the path in the cause."
  {:examples {[{} {:cells {} :data {}} [3 0] "s" #{[:a]} [[[:a] 1] [[:b] 2]]]
                {[:a] {:value 1 :hlc [3 0] :actor "s"}
                 [:b] {:value 2 :hlc [0 0] :actor "s"}}
              [{[:n] :counter [:t] :set} {:cells {} :data {}} [3 0] "s" #{}
               [[[:n] 3] [[:t] #{:x}]]]
                {[:n] {:counter {[[0 0] "s"] {:p 3 :n 0}} :hlc [0 0] :actor "s"}
                 [:t] {:set {:x {:add #{[[0 0] "s"]}}} :hlc [0 0] :actor "s"}}}}
  [types state now actor known? changes]
  (let [changes (into {} changes)]
    (if-let [{:keys [path message]} (some #(misfit types %) changes)]
      (sg.flybot.lasagna.sync.evaluation/from-tree
        #(throw (ex-info message {:path path})))
      (cells-for types
                 state
                 #(source-stamp (:cells state) now known? changes %)
                 actor
                 changes))))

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

   In a declared collection an entity is stored, compared and addressed by
   its id alone. The paths given to `local-delta` and `source-delta` may name
   it by another query, e.g. `[:posts {:author \"bob\"}]`: the delta is that
   of the entity the query finds, in the state or in `after`, under
   `[:posts {:post/id 1}]`, and holds only the leaves that differ. So no path
   makes a second copy of an entity, and a delta for data that did not change
   is empty. An entity found there without an id is refused, as anywhere.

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
   ahead. It also refuses those that would make the id attribute of an entity
   in a declared collection anything other than the id in its path: another
   value, a removal of that attribute alone, or a write below it.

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
                   (diff-at collections sort (:data state) after paths)))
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
                      (diff-at collections sort (:data state) after paths)))
      (narrowed [_ state paths] (sliced collections types (:cells state) paths))
    sync/Clocked
      (used [_ known delta] (stamps-used actor known delta))
      (avoiding [_ state known] (avoiding-stamps state known))))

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
