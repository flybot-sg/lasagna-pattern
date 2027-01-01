(ns sg.flybot.lasagna.pattern.schema
  "Schema validation and filtering for lasagna patterns.

   A schema is one of:
   - the result of sg.flybot.lasagna.pattern.malli/schema.
   - an info: a map that describes one level of data, see `info`.
   - a leaf keyword, see `leaves`.
   - a plain map of key to schema, which declares these keys only.")

;;=============================================================================
;; Info
;;=============================================================================

(defn info
  "Marks `m` as the info of a schema. Its keys:
   `:type` :map, :seq or :any. Any other type is a leaf: it has no keys or
   elements.
   `:child-schema` (fn [key-or-index]) -> the schema of a child. Called only
   for a child that a pattern or a value has, so a schema can be recursive.
   `:valid-keys` the set of keys the schema declares. Absent, it takes any key.
   `:key-error` (fn [k]) -> nil when `k` is valid, {::undeclared why} when the
   schema does not declare `k`, else why `k` is invalid. The first `why` names
   the undeclared part of `k`, or is nil.
   `:key-schema` (fn [k]) -> the schema of key `k` itself, for a map that is
   looked up by data, such as {:id 1}. Absent, a key is kept as it is.
   `:positional?` true when `:child-schema` takes a position, as in a tuple.
   It then returns nil past the last position.
   `:resolve` (fn [value]) -> the info of `value`, for a union where the value
   picks its alternative, see `tagged-info`.
   `:by-value?` (fn [key]) -> whether the schema of `key` depends on what
   `:resolve` picks.
   `:form` the schema it was made from, as plain data."
  [m]
  (assoc m ::info true))

(deftype ^:no-doc Schema [info])

(def ^:private leaves
  "The keywords that are schemas."
  #{:any :map :seq :string :number :keyword :symbol :boolean})

(defn get-schema-info
  "The info of `schema`. Throws when `schema`, or a value in a plain map, is
   not a schema."
  ([schema] (get-schema-info schema []))
  ([schema path]
   (cond
     (instance? Schema schema) (.-info ^Schema schema)
     (::info schema) schema
     (leaves schema) (info {:type schema})
     (map? schema)   (let [children (into {} (map (fn [[k s]] [k (get-schema-info s (conj path k))])) schema)]
                       (info {:type :map
                              :child-schema #(get children %)
                              :valid-keys (set (keys children))}))
     :else (throw (ex-info (str "Not a schema" (when (seq path) (str " at " (pr-str path)))
                                ". For Malli, use pm/schema (sg.flybot.lasagna.pattern.malli/schema).")
                           {:schema schema :path path})))))

(defn form
  "`schema` as plain data: the `:form` of each info, or its `:type` when it has
   none."
  [schema]
  (cond
    (instance? Schema schema) (form (.-info ^Schema schema))
    (::info schema) (get schema :form (:type schema))
    ;; not update-vals: MAGIC runs Clojure 1.10
    (map? schema)   (into {} (map (fn [[k s]] [k (form s)])) schema)
    :else           schema))

(defn seq-of
  "The schema of a list whose elements are of `schema`, such as {:id :number}."
  [schema]
  (let [element (get-schema-info schema)]
    (->Schema (info {:type :seq :child-schema (constantly element) :form [(form schema)]}))))

(defn- info-of
  "The info `schema` gives for `value`."
  [schema value]
  (let [{:keys [resolve] :as info} (get-schema-info schema)]
    (if resolve (resolve value) info)))

;;=============================================================================
;; Unions and intersections
;;=============================================================================

(defn- kind
  "The kind of value `info` describes: :map, :seq or :leaf."
  [{:keys [type]}]
  (if (#{:map :seq} type) type :leaf))

(defn ^:no-doc key-problem
  "Why map or seq `info` refuses key `k`, as `:key-error` says, or nil."
  [{:keys [valid-keys key-error]} k]
  (or (when key-error (key-error k))
      (when (and valid-keys (not (contains? valid-keys k))) {::undeclared nil})))

(defn ^:no-doc by-value?
  "Whether the schema of key `k` in `info` depends on the value."
  [{:keys [by-value?]} k]
  (boolean (when by-value? (by-value? k))))

(defn with-key
  "`what` followed by key `k` when it is a name or a number. Another key, such
   as a lookup key, holds data, which may be long or secret."
  [what k]
  (cond-> what (or (ident? k) (number? k)) (str " " (pr-str k))))

(defn- elements
  "The schemas of the elements seq `info` describes."
  [{:keys [child-schema positional?]}]
  (cond
    positional? (take-while some? (map child-schema (range)))
    child-schema [(child-schema 0)]
    :else [:any]))

(defn- vagueness
  "How little `problem`, from a :key-error, tells: 0 for an invalid key, 1 for
   an undeclared one with a reason, 2 for one without."
  [problem]
  (if-let [[_ why] (when (map? problem) (find problem ::undeclared))]
    (if why 1 2)
    0))

(defn ^:no-doc any-key-error
  "A :key-error that refuses a key when each of `key-errors` does, with the
   problem that tells the most."
  [key-errors]
  (fn [k]
    (let [problems (map #(% k) key-errors)]
      (when (every? some? problems)
        (first (sort-by vagueness problems))))))

(declare union-of all-of)

(defn- schemas-at
  "What `property`, :child-schema or :key-schema, of the map `infos` that do not
   refuse key `k` gives for it."
  [property infos k]
  (keep #(when-not (key-problem % k) ((or (property %) (constantly :any)) k)) infos))

(defn- key-schemas
  "The :key-schema of the map `infos` when one has it: the `join` of theirs."
  [infos join]
  (when (some :key-schema infos)
    {:key-schema #(join (schemas-at :key-schema infos %))}))

(defn- merge-infos
  "One info for alternatives of one kind: a key or element passes if one of
   them declares it, under the union of their schemas."
  [infos]
  (if (= 1 (count infos))
    (first infos)
    (case (kind (first infos))
      :map (merge {:type :map
                   :valid-keys (when (every? :valid-keys infos) (reduce into #{} (map :valid-keys infos)))
                   :key-error (when (some :key-error infos)
                                (any-key-error (map #(partial key-problem %) infos)))
                   :child-schema (fn [k] (union-of (schemas-at :child-schema infos k)))}
                  (key-schemas infos union-of))
      :seq (if (every? :positional? infos)
             {:type :seq
              :positional? true
              :child-schema (fn [i] (union-of (keep #((:child-schema %) i) infos)))}
             (let [element (delay (union-of (mapcat elements infos)))]
               {:type :seq :child-schema (fn [_] @element)}))
      :leaf {:type (let [ts (set (map :type infos))] (if (= 1 (count ts)) (first ts) :leaf))})))

(defn- meet-infos
  "One info for a value that each of `infos`, none of them a union, describes,
   or nil when they are of several kinds. One that declares nothing gives way to
   the others. Each :key-error must accept a key."
  [infos]
  (let [known     (remove (comp #{:any :leaf} :type) infos)
        declaring (filter #(some % [:valid-keys :key-error :child-schema]) known)]
    (cond
      (next (distinct (map kind known))) nil
      (not (next declaring)) (first (concat declaring known (remove (comp #{:any} :type) infos) infos))
      (= :seq (kind (first declaring)))
      {:type :seq
       :positional? (boolean (some :positional? declaring))
       :child-schema (fn [i] (let [children (map #((:child-schema %) i) declaring)]
                               (when (every? some? children) (all-of children))))}
      :else
      (assoc (if-let [key-errors (seq (keep :key-error declaring))]
               (merge {:key-error (fn [k] (some #(% k) key-errors))} (key-schemas declaring all-of))
               {:valid-keys (reduce into (map :valid-keys declaring))})
             :type :map
             :child-schema (fn [k] (all-of (schemas-at :child-schema declaring k)))))))

(defn- at-length
  "Seq `info` for a value of `n` elements, position by position, or nil when it
   is positional and has another number of positions."
  [{:keys [child-schema positional?] :as info} n]
  (let [child (or child-schema (constantly :any))]
    (when (or (not positional?)
              (and (nil? (child n)) (some? (child (dec n)))))
      (assoc info :positional? true :child-schema #(when (< % n) (child %))))))

(defn- choices
  "The choices of `info`. A value has one of them, which is a list of infos that
   all describe it. An info that is no union is its own one choice."
  [info]
  (:choices info [[info]]))

(defn- choices-info
  "One info for a value that has one of `choices`. Those of one kind merge; those
   of several kinds stay apart under :parts, by kind. With a tuple among several
   seqs, a value only has the choices that fit its length."
  [choices]
  (let [choices (distinct (map distinct choices))
        infos   (keep meet-infos choices)
        kinds   (group-by kind infos)
        parts   (into {} (map (fn [[k infos]] [k (merge-infos infos)])) kinds)
        any?    (some #(= :any (:type %)) infos)]
    (cond-> (assoc (cond
                     any? {:type :any}
                     (= 1 (count parts)) (val (first parts))
                     :else {:type :union :parts parts})
                   :choices choices)
      (and (not any?) (next (:seq kinds)) (some :positional? (:seq kinds)))
      (assoc :resolve (fn [v]
                        (let [fitting (when (and (coll? v) (not (map? v)))
                                        (seq (keep #(at-length % (count v)) (:seq kinds))))]
                          (choices-info (if fitting (map list fitting) choices))))))))

(defn- combine
  "The info of the choices that `f` makes from those of each of `schemas`, or nil
   without schemas."
  [f schemas]
  (let [infos    (distinct (map get-schema-info schemas))
        combined #(choices-info (f (map choices %)))]
    (if (next infos)
      (info (cond-> (combined infos)
              (some :resolve infos)
              (assoc :by-value? (fn [k] (some #(by-value? % k) infos))
                     :resolve (fn [v]
                                (let [infos (distinct (map #(info-of % v) infos))
                                      {:keys [resolve] :as all} (combined infos)]
                                  (assoc (if resolve (resolve v) all) :branches (into {} (map :branches) infos)))))))
      (first infos))))

(defn ^:no-doc union-of
  "The info of a value that one of `schemas` describes, or nil without schemas."
  [schemas]
  (combine #(apply concat %) schemas))

(defn ^:no-doc all-of
  "The info of a value that each of `schemas` describes, or nil without schemas."
  [schemas]
  (combine #(reduce (fn [acc choices] (for [a acc, c choices] (concat a c))) [[]] %) schemas))

(defn ^:no-doc tagged-info
  "The info of union `id` of `schemas`, where `(pick value)` gives the one
   that describes `value`, or nil: the value then keeps no key. A trimmed map
   holds the one picked for it as metadata: `pick` may read a key that the trim
   drops."
  [id schemas pick]
  (assoc (union-of schemas)
         :by-value? (constantly true)
         :resolve (fn [v]
                    (if-let [s (or (get-in (meta v) [::branches id]) (pick v))]
                      (update (info-of s v) :branches assoc id s)
                      {:type :map :valid-keys #{} :choices []}))))

(defn ^:no-doc narrow
  "The info of the part of union `info` that a pattern or value of `ptn-type`
   (:map or :seq) meets, or `info` when it is no union."
  {:examples {[{:type :map} :seq] (partial = {:type :map})}}
  [info ptn-type]
  (if (= :union (:type info)) (get (:parts info) ptn-type) info))

(defn ^:no-doc with-other-keys
  "Map info `info`, with info `others` for the map of the keys that `info` does
   not declare."
  [{:keys [valid-keys child-schema] :as info} others]
  (let [own?    #(contains? valid-keys %)
        combine (fn [other]
                  (let [{:keys [type key-error] :as other-map} (narrow other :map)
                        other-valid (:valid-keys other-map)
                        other-child (:child-schema other-map (constantly :any))]
                    (if (#{:map :any} type)
                      (-> (dissoc info :valid-keys)
                          (merge (if (and other-valid (not key-error))
                                   {:valid-keys (into valid-keys other-valid)}
                                   {:key-error #(when-not (own? %) (key-problem other-map %))}))
                          (merge (when-let [key-schema (:key-schema other-map)]
                                   {:key-schema #(if (own? %) :any (key-schema %))}))
                          (assoc :child-schema #((if (own? %) child-schema other-child) %)))
                      info)))]
    (cond-> (combine others)
      (:resolve others)
      (assoc :by-value? #(and (not (own? %)) (by-value? others %))
             :resolve (fn [v]
                        (let [resolved (info-of others (if (map? v) (apply dissoc v valid-keys) v))]
                          (assoc (combine resolved) :branches (:branches resolved))))))))

;;=============================================================================
;; Schema Filtering
;;=============================================================================

(defn- lookup-only?
  "Whether `v` gives values by key and does not list its keys."
  [v]
  (and #?(:cljs (satisfies? ILookup v) :default (instance? clojure.lang.ILookup v))
       (not (seqable? v))))

(defn- source?
  "Whether `v` lists its items and is no Clojure collection."
  [v]
  (and #?(:cljs (satisfies? ISeqable v) :default (instance? clojure.lang.Seqable v))
       (not (coll? v))))

(defn- host-map? [v]
  #?(:clj  (instance? java.util.Map v)
     :cljr (instance? System.Collections.IDictionary v)
     :cljs false))

(defn- primitive-array? [v]
  #?(:clj  (boolean (when-let [t (some-> ^Class (class v) .getComponentType)] (.isPrimitive ^Class t)))
     :cljr (boolean (when (instance? Array v) (.IsPrimitive (.GetElementType (class v)))))
     :cljs (js/ArrayBuffer.isView v)))

(defn- host-seq? [v]
  #?(:clj  (or (instance? java.util.Collection v) (some-> ^Class (class v) .isArray))
     :cljr (instance? System.Collections.ICollection v)
     :cljs (array? v)))

(defn- holder?
  "Whether `v` is an object that holds other values and is no collection, such
   as an atom, an iterator or a java.util.Optional."
  [v]
  #?(:clj  (or (instance? clojure.lang.IDeref v) (instance? Iterable v) (instance? java.util.Iterator v)
               (instance? java.util.Map$Entry v) (instance? java.util.Optional v) (instance? java.util.stream.BaseStream v))
     :cljr (or (instance? clojure.lang.IDeref v) (instance? System.Collections.IEnumerable v)
               (instance? System.Collections.IEnumerator v) (instance? System.Collections.DictionaryEntry v))
     :cljs (or (satisfies? IDeref v) (object? v) (and (some? v) (fn? (unchecked-get v js/Symbol.iterator))))))

(defn- value-kind
  "The kind of `v`: :map or :seq for a collection, of Clojure or of the host,
   :holder, or nil for any other value and for a data source."
  [v]
  (cond
    (map? v)                                                   :map
    (or (coll? v) (sequential? v))                             :seq
    (or (string? v) (source? v) (primitive-array? v))          nil
    (host-map? v)                                              :map
    (host-seq? v)                                              :seq
    (holder? v)                                                :holder))

(defn- clojure-data
  "`v`, or the Clojure collection of the same items when it is one of the host."
  [v]
  (if (coll? v)
    v
    (case (value-kind v)
      :map #?(:cljr    (zipmap (.Keys ^System.Collections.IDictionary v) (.Values ^System.Collections.IDictionary v))
              :default (into {} v))
      :seq (if #?(:clj (instance? java.util.Set v) :default false) (set v) (vec v))
      v)))

(defn- declares?
  "Whether `info` says what a map or seq holds."
  [{:keys [valid-keys key-error child-schema]}]
  (boolean (or valid-keys key-error child-schema)))

(defn- list-info?
  "Whether `info` declares a list and no map."
  {:examples {[{:type :seq}] true
              [{:type :map}] false
              [{:type :any}] false
              [(union-of [:string (seq-of :number)])] true
              [(union-of [{:a :number} (seq-of :number)])] false}}
  [{:keys [type parts]}]
  (or
    (= :seq type)
    (and (= :union type) (contains? parts :seq) (not (contains? parts :map)))))

(defn- read-keys
  "A map of those keys `ks` that lookup `v` has, with their values."
  {:examples {[{:a 1 :b nil :z 0} [:a :b :c]] {:a 1 :b nil} [{:a 1} nil] {}}}
  [v ks]
  (into {} (keep #(let [x (get v % ::none)] (when (not= ::none x) [% x]))) ks))

(defn- trim-elements
  "Seq or set `data` with each element as `(trim-child v schema i)` gives it, or
   nil at a position `child-schema` has no schema for. A vector or set stays one,
   another seq is lazy unless `realize?`."
  {:examples {[[1 2] {0 :number} (fn [v schema i] [v schema i]) false]
                [[1 :number 0] nil]
              [#{1} {0 :number} (fn [v _ _] (inc v)) false] #{2}
              ['(1) {0 :number} (fn [v _ _] (inc v)) true] #(and (seq? %)
                                                                 (= [2] %))}}
  [data child-schema trim-child realize?]
  (let [trim (fn [i v] (when-let [s (child-schema i)] (trim-child v s i)))]
    (cond (vector? data) (into [] (map-indexed trim) data)
          (set? data) (into #{} (map #(trim 0 %)) data)
          :else (cond-> (map-indexed trim data) realize? doall))))

(defn- trim-entries
  "Map `m` with the keys that map `info` declares, each as `(trim-key k schema)`
   gives it and its value as `(trim-child v schema k)` does. An entry goes with a
   key that is trimmed to nil."
  {:examples {[{:a 1 :z 0} {:valid-keys #{:a} :child-schema {:a :number}} nil
               (fn [v schema k] [v schema k])]
                {:a [1 :number :a]}
              [{1 :a 2 :b nil :c} {:key-schema (constantly :number)}
               (fn [k _] (when (= 1 k) k)) nil]
                {1 :a nil :c}}}
  [m {:keys [key-schema child-schema] :as info} trim-key trim-child]
  (reduce-kv (fn [acc k v]
               (if (key-problem info k)
                 acc
                 (let [key (cond-> k key-schema (trim-key (key-schema k)))]
                   (cond-> acc
                     (or (nil? k) (some? key))
                       (assoc key
                         (cond-> v
                           child-schema (trim-child (child-schema k) k)))))))
             {}
             m))

(defn- looked-up?
  "Whether `v` is a map of lookup keys to what an object gave for them, as
   `mark-looked-up` marks it, here and in the map matcher of impl."
  {:examples {[{{:id 1} {:id 1}}] false
              [(with-meta {{:id 2} {:id 2}} {::looked-up true})] true
              [nil] false}}
  [v]
  (and (map? v) (boolean (::looked-up (meta v)))))

(defn- mark-looked-up
  "Map `v` marked as one of lookup keys to what an object gave for them, which a
   trim to the schema of a list then keeps. Under any other schema the mark means
   nothing. A marked map, and a value that is no map, is given back as it is.
   The map matcher of impl, mmap, sets the same key, ::looked-up, itself in the
   metadata of the map it makes of an object that is no map."
  {:examples {[{0 :a}] #(and (= {0 :a} %) (looked-up? %))
              ;; the mark stays when a key is added
              [{}] #(looked-up? (assoc % {:id 1} {:id 1}))
              [nil] nil
              [[1]] [1]}}
  [v]
  (cond-> v
    (and (map? v) (not (looked-up? v))) (vary-meta assoc ::looked-up true)))

(defn- looked-up-list
  "The seq info that the items in `value` are trimmed by, when `value` is a map
   of items looked up in a list and `schema` declares one, else nil."
  {:examples {[(mark-looked-up {0 1}) (seq-of :number)] #(= :seq (:type %))
              [{0 1} (seq-of :number)] nil
              [(mark-looked-up {:a 1}) {:a :number}] nil
              [[1] (seq-of :number)] nil}}
  [value schema]
  (when (looked-up? value)
    (let [info (get-schema-info schema)]
      (when (list-info? info) (narrow info :seq)))))

(defn- item-key-schemas
  "The schemas that a map as lookup key, such as {:id 1}, is judged by in a list
   that seq `info` describes: those of the elements that can be maps. Each is
   taken with all alternatives of a union, as a key holds only some fields, which
   may not tell the alternative."
  {:examples
     {[{:type :seq :child-schema (constantly {:id :number})}]
        #(= [#{:id}] (map :valid-keys %))
      [{:type :seq :positional? true :child-schema {0 :string 1 {:id :number}}}]
        #(= [#{:id}] (map :valid-keys %))
      [{:type :seq}] #(= [:any] (map :type %))
      [{:type :seq :child-schema (constantly :string)}] []}}
  [info]
  (into []
        (comp (map get-schema-info)
              (filter #(#{:map :any} (:type (narrow % :map))))
              (map #(dissoc % :resolve :by-value?)))
        (elements info)))

(defn- trim-lookup-key
  "Lookup key `k` of a list that seq `info` describes, a map trimmed by
   `(trim-key k schema)` to the fields that each element which can be a map
   declares. Nil for a map when no element can be one."
  {:examples {[{:id 1 :pw 2} {:child-schema (constantly {:id :number})}
               (fn [k {:keys [valid-keys]}] (select-keys k valid-keys))]
                {:id 1}
              [{:id 1} {:child-schema (constantly :string)} nil] nil
              [0 {:child-schema (constantly :string)} nil] 0}}
  [k info trim-key]
  (if (map? k)
    (when-let [schemas (seq (item-key-schemas info))]
      (reduce trim-key k schemas))
    k))

(defn- declared-item
  "The schema of whatever a lookup may give in a list that seq `info` describes:
   where each position has its own schema, the union of these, or nil when there
   is no position. What is shown of the item that is found, `item-schemas` tells."
  {:examples
     {[{:type :seq}] :any
      [{:type :seq :child-schema (constantly :number)}] :number
      [{:type :seq :positional? true :child-schema {0 :number}}] #(= :number
                                                                     (:type %))
      [{:type :seq :positional? true :child-schema {0 :string 1 {:id :number}}}]
        #(= #{:leaf :map} (set (keys (:parts %))))
      [{:type :seq :positional? true :child-schema {}}] nil}}
  [{:keys [child-schema positional?] :as info}]
  (cond (nil? child-schema) :any
        positional? (union-of (elements info))
        :else (child-schema 0)))

(defn- position-schemas
  "The schemas that positional seq `info` has for an item at `positions`. Those
   of all positions when it is not known where the item stands, so that nothing
   passes that one of them hides. Empty when it only stands past the last one."
  {:examples
     {[{:type :seq :positional? true :child-schema {0 :any 1 :number}} [1]]
        [:number]
      ;; at two positions
      [{:type :seq :positional? true :child-schema {0 :number 1 :any 2 :string}}
       [0 2]]
        [:number :string]
      ;; not listed
      [{:type :seq :positional? true :child-schema {0 :number 1 :string}} nil]
        [:number :string]
      ;; past the end
      [{:type :seq :positional? true :child-schema {0 :number}} [1]] []}}
  [{:keys [child-schema] :as info} positions]
  (if positions (keep child-schema positions) (elements info)))

(defn- item-schemas
  "The schemas that an item looked up in a list that seq `info` describes is
   trimmed by in turn. Empty when it is not declared. `positions`, where the item
   stands in the list, or nil, counts only where each position has its own
   schema."
  {:examples
     {[{:type :seq :child-schema (constantly :number)} nil] [:number]
      [{:type :seq} nil] [:any]
      [{:type :seq :positional? true :child-schema {0 :number 1 :string}} [1]]
        [:string]
      [{:type :seq :positional? true :child-schema {0 :number}} [1]] []}}
  [{:keys [positional?] :as info} positions]
  (if positional? (position-schemas info positions) [(declared-item info)]))

(defn- trim-in-turn
  "`item` as `(trim item schema)` gives it for each of `schemas` in turn. A
   schema that drops it cannot describe a value of its kind, and is left out. Nil
   when each of them drops it."
  {:examples {[{:a 1 :b 2 :c 3} [[:a :b] [:b :c]] select-keys] {:b 2}
              ;; a text and an item, of which only the second can be a map
              [{:id 8 :name "b" :pw "y"} [:string [:id :name]]
               (fn [v schema] (when (vector? schema) (select-keys v schema)))]
                {:id 8 :name "b"}
              [{:id 8} [:string] (constantly nil)] nil
              [nil [:any] (fn [v _] v)] nil
              [false [:any] (fn [v _] v)] false}}
  [item schemas trim]
  (reduce (fn [kept schema]
            (let [trimmed (trim (if (some? kept) kept item) schema)]
              (if (some? trimmed) trimmed kept)))
    nil
    schemas))

(defn- note-positions
  "`item` with `positions`, where a list has it, in its metadata: a later trim of
   the items that were looked up has no listing to tell them from. As it is
   without `positions`, or when it is no collection that holds metadata."
  {:examples {[{:id 1} [0]] #(= [{:id 1} [0]] [% (::positions (meta %))])
              [{:id 1} nil] #(nil? (meta %))
              [5 [0]] 5
              [nil [0]] nil}}
  [item positions]
  (if (and positions
           (coll? item)
           #?(:cljs (satisfies? IWithMeta item)
              :default (instance? clojure.lang.IObj item)))
    (vary-meta item assoc ::positions positions)
    item))

(defn- look-up-item
  "The item that `source` gives for key `k`, such as {:id 1} or a position, in a
   list that seq `info` describes, trimmed by `(trim item schema)` as its
   `item-schemas` say. `not-found` when `source` has none or it is not declared.
   `(places k item)` gives the positions of the item in the list, or nil when
   they are not known. It is called only where each position has its own schema,
   and the item then holds them, see `note-positions`."
  {:examples
     {;; by its id
      [{{:id 1} {:id 1 :pw 2}} {:type :seq :child-schema (constantly [:id])} nil
       select-keys {:id 1} :none]
        {:id 1}
      ;; by position
      [[{:id 7 :pw 2}] {:type :seq :child-schema (constantly [:id])} nil
       select-keys 0 :none]
        {:id 7}
      ;; no such item, and one that is nil
      [{} {:type :seq :child-schema (constantly [:id])} nil select-keys {:id 9}
       :none]
        :none
      [{{:id 2} nil} {:type :seq :child-schema (constantly [:id])} nil
       (fn [item _] item) {:id 2} :none]
        nil
      ;; the position where it is listed hides the name, whatever the key is
      [{1 {:id 1 :name "a"}}
       {:type :seq :positional? true :child-schema {0 [:id] 1 [:id :name]}}
       (constantly [0]) select-keys 1 :none]
        #(= [{:id 1} [0]] [% (::positions (meta %))])
      ;; listed past the last position
      [{1 {:id 1}} {:type :seq :positional? true :child-schema {0 [:id]}}
       (constantly [1]) select-keys 1 :none]
        :none}}
  [source info places trim k not-found]
  (let [item (get source k ::none)
        found? (not= ::none item)
        positions (when (and found? (some? item) (:positional? info))
                    (places k item))
        schemas (when found? (seq (item-schemas info positions)))]
    (if schemas
      (note-positions (trim-in-turn item schemas trim) positions)
      not-found)))

(defn- noted-positions
  "The positions that an earlier lookup noted in `item`, see `note-positions`, or
   nil."
  {:examples {[(with-meta {:id 1} {::positions [0]})] [0]
              [{:id 2}] nil
              [5] nil
              [nil] nil}}
  [item]
  (::positions (meta item)))

(defn- found-items
  "A map of those keys `ks` under which `source`, a map of items looked up in a
   list, has one that seq `info` declares, each with its item as
   `(trim-child item schema k)` gives it. Where the item stands in the list is
   what the lookup noted in it, see `note-positions`. An item without a note, as
   one that a pattern replaced, stands where the one does that the object in the
   mark of `source`, if any, gives for the key. Without both, where each position
   has its own schema, it keeps only what all positions declare that can describe
   it."
  {:examples
     {;; the lookup noted where the first stands
      [{{:id 7} (with-meta {:id 7 :name "a"} {::positions [0]})
        {:id 8} {:id 8 :name "b"}}
       {:type :seq :positional? true :child-schema {0 [:id :name] 1 [:id]}}
       [{:id 7} {:id 8}] (fn [item fields _] (select-keys item fields))]
        {{:id 7} {:id 7 :name "a"} {:id 8} {:id 8}}
      ;; the item was replaced, and the object tells where it stood
      [(with-meta {{:id 7} {:id 7 :name "new"}}
         {::looked-up {{:id 7} (with-meta {:id 7} {::positions [0]})}})
       {:type :seq :positional? true :child-schema {0 [:id :name] 1 [:id]}}
       [{:id 7}] (fn [item fields _] (select-keys item fields))]
        {{:id 7} {:id 7 :name "new"}}
      ;; no such item, and one that is nil
      [{0 nil} {:type :seq} [0 1] (fn [item _ _] item)] {0 nil}
      ;; a position that is not declared
      [{1 (with-meta {:id 7} {::positions [1]})}
       {:type :seq :positional? true :child-schema {0 [:id]}} [1]
       (fn [item _ _] item)]
        {}}}
  [source info ks trim-child]
  (let [object (::looked-up (meta source))
        places (fn [k item]
                 (or (noted-positions item) (noted-positions (get object k))))]
    (into {}
          (keep (fn [k]
                  (let [trim #(trim-child %1 %2 k)
                        item (look-up-item source info places trim k ::none)]
                    (when (not= ::none item) [k item]))))
          ks)))

(defn- trim-looked-up
  "Map `m` of items looked up in a list, marked as such, with its `found-items`
   under seq `info`, each as `(trim-child item schema k)` gives it, and each key
   as `(trim-key k schema)` does, see `trim-lookup-key`. The object that the mark
   of `m` may hold is not kept: it can show what is hidden."
  {:examples {[{{:id 1} 5} {:type :seq} (fn [k _] k) (fn [v _ k] [v k])]
                #(and (= {{:id 1} [5 {:id 1}]} %) (looked-up? %))
              [(with-meta {0 5} {::looked-up {0 5 1 :secret}}) {:type :seq} nil
               (fn [v _ _] v)]
                #(= {::looked-up true} (meta %))
              ;; a number is a key as any other, also past the last position
              [{0 5 1 6}
               {:type :seq :positional? true :child-schema {0 :number}} nil
               (fn [v schema _] [v schema])]
                {0 [5 :number] 1 [6 :number]}
              [{} {:type :seq} nil nil] {}}}
  [m info trim-key trim-child]
  (reduce-kv (fn [acc k item]
               (let [key (trim-lookup-key k info trim-key)]
                 (cond-> acc (some? key) (assoc key item))))
             (mark-looked-up {})
             (found-items m info (keys m) trim-child)))

(defn- trim-collection
  "Collection or lookup `value` of `kind`, see `value-kind`, trimmed to what
   `schema` declares, each key as `(trim-key k schema)` gives it and each value or
   element as `(trim-child v schema k)` does. Nil when `schema` declares none of
   its kind. `lookup?` tells that its declared keys are read into a map, or those
   that `:named` has. With `:read?`, a lookup whose keys `schema` cannot list
   throws."
  {:examples {[{:a 1 :z 0} {:a :number} :map false nil nil (fn [v _ _] v)] {:a
                                                                              1}
              [[1 2] (seq-of :number) :seq false nil nil (fn [v _ i] [i v])]
                [[0 1] [1 2]]
              [[1] :string :seq false nil nil nil] nil
              [[1] :any :seq false nil nil nil] [1]}}
  [value schema kind lookup? {:keys [named read?]} trim-key trim-child]
  (let [data (clojure-data value)
        resolved (info-of schema data)
        {:keys [type valid-keys key-error child-schema] :as info}
          (narrow resolved kind)
        ks (if named (keys named) valid-keys)
        listed (when (and lookup? (= :map type) ks) (read-keys value ks))
        value (or listed value)
        data (or listed data)]
    (cond
      (and read? (lookup-only? value) (= :map type) (or key-error child-schema))
        (throw (ex-info "The schema does not list the keys of this lookup"
                        {::unlisted true}))
      (or (= type :any)
          (and (lookup-only? value)
               (if read? (= :map type) (#{:map :seq} type))))
        value
      (and (map? data) (= type :map))
        (cond-> (if (declares? info)
                  (trim-entries data info trim-key trim-child)
                  value)
          (and (map? value) (seq (:branches resolved)))
            (vary-meta assoc ::branches (:branches resolved)))
      (and (= :seq kind) (= type :seq))
        (if child-schema
          (trim-elements data child-schema trim-child read?)
          value))))

(defn ^:no-doc filter-by-schema
  "Trim `value` to what `schema` declares: a map to its declared keys, each key
   and value under its own schema, a seq or set element by element. A
   collection of the host, such as a java.util.Map, becomes a Clojure one.
   Drops a collection `schema` declares no map or seq for, with its entry when
   it is a key, and an object that holds values, such as an atom. `:any`, and a
   map or seq schema that declares no keys or elements, keep it whole.
   Where `schema` declares a list, a map of the items that a pattern looked up
   in it, see `mark-looked-up`, keeps its keys, each item trimmed.

   A trim before a match takes `opaque`: it keeps a value `(opaque v)` flags,
   and reads the declared keys of an ILookup into a map. Its options say what to
   read of a data source, which it otherwise leaves as it is:
   `:named` {key options}, only these keys, each with its own options.
   `:view` (fn [source schema]) -> what stands for a source that is to be read by
   `:named` keys where `schema` declares a list, at any depth of `:named`.
   Without it, such a source is dropped.
   `:read?` all, at any depth: a source that lists its items becomes a vector,
   and an ILookup whose keys `schema` cannot list throws.
   `:source` (fn [source schema]) -> what stands for a source that lists its
   items and is not read, at any depth, see `seal-source`.
   `:whole` (fn [v]) -> [what stands for v] for a value, at any depth, that is no
   source data but was made by the pattern, and so is not trimmed, else nil."
  {:examples {;; a map keeps its declared keys, each trimmed under its own schema
              [{:a {:b 1 :z 0} "s" 1} {:a {:b :number}}] (partial = {:a {:b 1}})
              ;; before a match, it keeps an opaque value and reads the keys of an ILookup
              [{:a :e :b {:c 1} :z :e} {:a {:c :any} :b :number} #{:e {:c 1}}]
                (partial = {:a :e :b {:c 1}})}}
  ([value schema] (filter-by-schema value schema nil))
  ([value schema opaque] (filter-by-schema value schema opaque nil))
  ([value schema opaque {:keys [named read? source view whole] :as opts}]
   (let [made (when whole (whole value))
         kept? (boolean (and opaque (opaque value)))
         looked-up (when-not kept? (looked-up-list value schema))
         everywhere (when (or read? source) opts)
         trim-key #(filter-by-schema %1 %2 opaque everywhere)
         trim-child (fn [v s k]
                      (filter-by-schema v
                                        s
                                        opaque
                                        (cond-> (or everywhere
                                                    (cond-> (get named k)
                                                      view (assoc :view view)))
                                          whole (assoc :whole whole))))
         value
           (if (and read? (source? value) (not kept?)) (vec (seq value)) value)
         lookup? (and opaque
                      (or (lookup-only? value) (and named (source? value))))
         kind (if lookup? :map (value-kind value))]
     (cond
       made (first made)
       looked-up (trim-looked-up value looked-up trim-key trim-child)
       (or (nil? kind) kept?)
         (if (and source (source? value)) (source value schema) value)
       (and view named (source? value) (list-info? (get-schema-info schema)))
         (view value schema)
       :else (trim-collection value
                              schema
                              kind
                              lookup?
                              opts
                              trim-key
                              trim-child)))))

(defn- made?
  "Whether `v` is noted as made in the match of `token`, see `mark-made`. A note of
   another match, which source data may bring along, does not count."
  {:examples {[:t (with-meta [1] {::made :t})] true
              [:t (with-meta [2] {::made :other})] false
              [:t [3]] false
              [:t "a"] false
              [nil [3]] false}}
  [token v]
  (and (some? token) (= token (::made (meta v)))))

(defn- stand-in
  "A Clojure collection that can hold metadata, with the items of `v`, a collection
   that cannot, or with `v` itself when that is no collection."
  {:examples {[(first {:a 1})] #(and (= [:a 1] %)
                                     (= {:k 1} (meta (with-meta % {:k 1}))))
              [(to-array [1 2])] [1 2]
              [(delay 1)] #(= 1 (count %))}}
  [v]
  (case (value-kind v)
    (:map :seq) (if (coll? v) (into [] v) (clojure-data v))
    [v]))

(defn- mark-made
  "`v`, a value that a :sub or :regex made in the match of `token`, with a note of
   that in its metadata, which the trim of a result keeps whole and takes off, see
   `unmark-made`. For a value that holds no metadata but that a trim could drop,
   such as a host array, a `stand-in` with the note and the value itself. Any
   other value is as it is."
  {:examples
     {[:t ["a@b" "a"]] #(and (= ["a@b" "a"] %) (made? :t %))
      [:t (with-meta [1] {:k 1})] #(= {:k 1 ::made :t} (meta %))
      ;; a note of an earlier match
      [:t (with-meta [2] {::made :u ::stands-for 5})] #(= {::made :t} (meta %))
      [:t (first {:a 1})] #(and (made? :t %) (= [:a 1] (::stands-for (meta %))))
      [:t "a"] "a"
      [:t nil] nil
      [nil [3]] [3]}}
  [token v]
  (cond (or (nil? token) (made? token v)) v
        (and (coll? v)
             #?(:cljs (satisfies? IWithMeta v)
                :default (instance? clojure.lang.IObj v)))
          (vary-meta v #(assoc (dissoc % ::stands-for) ::made token))
        (or (value-kind v) (and (source? v) (not (string? v))))
          (with-meta (stand-in v) {::made token ::stands-for v})
        :else v))

(defn- still-made
  "The `:whole` of `filter-by-schema` for a trim during the match of `token`: [v]
   for a value noted as made, with its note, else nil."
  {:examples {[:t (mark-made :t [1])] #(and (= [[1]] %) (made? :t (first %)))
              [:t (mark-made :u [2])] nil
              [:t [3]] nil
              [:t nil] nil}}
  [token v]
  (when (made? token v) [v]))

(def ^:private ^:dynamic *match*
  "What the notes of the match that runs are told by, see `mark-made`, or nil."
  nil)

(defn- read-declared
  "`value` as a pattern may see it: what `schema` declares, with the data sources
   read as `opts` of `filter-by-schema` say, and what a step before made whole. A
   reduced reason when a source cannot be read."
  [value schema opaque opts]
  (try (filter-by-schema value
                         schema
                         opaque
                         (assoc opts :whole (partial still-made *match*)))
       (catch #?(:cljs ExceptionInfo
                 :default clojure.lang.ExceptionInfo)
         e
         (if (::unlisted (ex-data e)) (reduced (ex-message e)) (throw e)))))

(defn ^:no-doc filter-vars-by-schema
  "Filter each var in vars by its schema in var-schemas, with the options of
   `filter-by-schema`, if any."
  {:examples {['{a {:x 1 :z 0}} '{a {:x :number} b :string}]
                (partial = '{a {:x 1}})}}
  ([vars var-schemas] (filter-vars-by-schema vars var-schemas nil))
  ([vars var-schemas opts]
   (reduce-kv (fn [vs sym s]
                (cond-> vs
                  (contains? vs sym) (update sym
                                             #(filter-by-schema % s nil opts))))
              vars
              var-schemas)))

(defn- var-schemas
  "{sym schema} for the symbols in `syms` that `check-pattern!` marked."
  [syms]
  (into {} (keep #(when-let [s (::schema (meta %))] [% s])) syms))

(defn ^:no-doc same-declared?
  "Whether two bindings [sym value], each `sym` marked by `check-pattern!`,
   hold the same value under the schemas of both. What a pattern made counts
   whole."
  [[sym-a a] [sym-b b]]
  (let [schemas (keep (comp ::schema meta) [sym-a sym-b])
        opts {:whole (partial still-made *match*)}
        trim (fn [v] (reduce #(filter-by-schema %1 %2 nil opts) v schemas))]
    (boolean (and (seq schemas) (= (trim a) (trim b))))))

(defn- filtered-failure
  "`failure` without its :value, the data where the match failed, unless it is an
   :opaque failure: then that is the value :opaque flagged."
  {:examples {[{:reason "r" :value {:z 0}}] #(= {:reason "r" :value nil} %)
              [{:matcher-type :opaque :value :e}]
                #(= {:matcher-type :opaque :value :e} %)}}
  [failure]
  (cond-> failure (not= :opaque (:matcher-type failure)) (assoc :value nil)))

(def ^:private made-schema
  "The schema of a value that a :sub or :regex made: it hides nothing. Known by
   identity, so that it is told from an :any that the source data is under."
  (info {:type :any}))

(defn- restore-made
  "`v`, or the value that it stands for in the match of `token`, see `mark-made`."
  {:examples {[:t (with-meta [1] {::made :t ::stands-for 5})] 5
              [:t (with-meta [2] {::made :u ::stands-for 5})] [2]
              [:t (mark-made :t [3])] #(and (= [3] %) (made? :t %))
              [:t nil] nil}}
  [token v]
  (if (made? token v) (get (meta v) ::stands-for v) v))

(defn- unmark-made
  "`v` as the pattern made it in the match of `token`, without the note of
   `mark-made`."
  {:examples {[:t (mark-made :t [1])] #(and (= [1] %) (nil? (meta %)))
              [:t (mark-made :t (with-meta [2] {:k 1}))] #(= {:k 1} (meta %))
              [:t (with-meta [3] {::made :t ::stands-for 5})] 5
              [:t 5] 5
              [:t nil] nil}}
  [token v]
  (let [restored (restore-made token v)]
    (if (made? token restored)
      (with-meta restored (not-empty (dissoc (meta restored) ::made)))
      restored)))

(defn- whole-in
  "The `:whole` of `filter-by-schema` for a value that leaves the match of `token`,
   in its result or for a function: [v] without its note, see `unmark-made`, when
   it is noted as made, else nil."
  {:examples {[:t (mark-made :t [1])] #(and (= [[1]] %) (nil? (meta (first %))))
              [:t (with-meta [2] {::made :t ::stands-for 5})] [5]
              ;; noted by an earlier match
              [:t (mark-made :u [3])] nil
              [:t []] nil
              [:t nil] nil}}
  [token v]
  (when (made? token v) [(unmark-made token v)]))

(defn- refined-schema
  "`schema` for a later trim of `value`, as when it is realized and its metadata
   is lost: what `whole`, see `whole-in`, keeps in it is not trimmed then either.
   Looks into `value` only where that trim does."
  {:examples
     {[["a@b"] :string vector] #(identical? made-schema %)
      [{:email [1] :n 2} {:email :string :n :number} #(when (= [1] %) [%])]
        #(= [:any :number] (map (comp form (:child-schema %)) [:email :n]))
      [[[1] [2]] (seq-of :string) #(when (= [1] %) [%])]
        #(= [:any :string] (map (comp form (:child-schema %)) [0 1]))
      ["a" :string (constantly nil)] :string
      [nil :string (constantly nil)] :string}}
  [value schema whole]
  (let [kind (value-kind value)
        own
          (when (and (coll? value) (not (set? value)) (not (looked-up? value)))
            (narrow (info-of schema value) kind))
        {:keys [type child-schema]} own
        item #(if (= :map kind) (get value %) (nth value % nil))]
    (cond (whole value) made-schema
          (and child-schema (= kind type))
            (info (assoc (dissoc own :resolve :by-value? :choices)
                    :child-schema (fn [k]
                                    (when-let [s (child-schema k)]
                                      (refined-schema (item k) s whole)))))
          :else schema)))

(defn- refined-schemas
  "`schemas` of the variables `vars`, each as `refined-schema` gives it where the
   symbol is marked as one that may hold something made, see `mark-bound`."
  {:examples {['{x {:a 1}} '{x {:a :number}} (constantly nil)]
                (partial = '{x {:a :number}})
              [{'x [1]} {(with-meta 'x {::refine? true}) :string} vector]
                #(identical? made-schema (get % 'x))}}
  [vars schemas whole]
  (into {}
        (map (fn [[sym s]] [sym
                            (if (::refine? (meta sym))
                              (refined-schema (get vars sym) s whole)
                              s)]))
        schemas))

(defn- made-values
  "The value in `vars` of the variable that is the whole pattern and binds a made
   value, see `mark-bound`, in a vector: it is the value of the match too. Empty
   when there is no such variable."
  {:examples {[{(with-meta 'm {::result? true}) [1] 'n [2]}] [[1]]
              [{'m [1]}] []
              [{}] []}}
  [vars]
  (into [] (keep (fn [[sym v]] (when (::result? (meta sym)) v))) vars))

(defn- filtered-result
  "`result`, what the match of `token` gave, with its :val trimmed to `schema` and
   each var to the schema its symbol is marked with, with `opts` of
   `filter-by-schema`. What is noted as made in that match, and the value of a
   var that is the whole pattern and binds a made one, stays whole without its
   note. The schemas for a later trim of the vars are in the metadata, as
   ::var-schemas."
  {:examples {[{:val {:a [1] :b [2]} :vars {}} :t {:a :string :b :string} nil]
                #(= {:val {:a nil :b nil} :vars {}} %)
              [{:val {:a (mark-made :t [1]) :b (mark-made :u [3])} :vars {}} :t
               {:a :string :b :string} nil]
                #(= [{:val {:a [1] :b nil} :vars {}} nil]
                    [% (meta (:a (:val %)))])
              ;; the whole pattern is a variable
              [{:val [1]
                :vars {(with-meta 'm {::schema made-schema ::result? true})
                         [1]}} :t :string nil]
                #(= [{:val [1] :vars {'m [1]}} {'m made-schema}]
                    [% (::var-schemas (meta %))])}}
  [result token schema opts]
  (let [vars (:vars result)
        schemas (var-schemas (keys vars))
        whole (partial whole-in token)
        opts (assoc opts :whole whole)
        made (made-values vars)]
    (-> result
        (update :val
                #(if (seq made)
                   (unmark-made token (first made))
                   (filter-by-schema % schema nil opts)))
        (update :vars filter-vars-by-schema schemas opts)
        (vary-meta assoc ::var-schemas (refined-schemas vars schemas whole)))))

(defn ^:no-doc wrap-with-schema-filter
  "Wrap matcher to filter :val by schema, and each var by the schema
   `check-pattern!` marked its symbol with. What a :sub or :regex made of the
   data in this match stays whole in both, as the schema describes only the
   data. Records the schemas of the vars as ::var-schemas on the result's
   metadata, for a later trim that leaves made values whole too, see
   `filtered-result`. A failure loses its :value, unless it is an :opaque
   failure, see `filtered-failure`. failure? checks for MatchFailure.
   `opts` are options of `filter-by-schema`: without a `:source`, a data source
   in the result stays as it is, for a caller that realizes it and trims then."
  ([matcher schema failure?]
   (wrap-with-schema-filter matcher schema failure? nil))
  ([matcher schema failure? opts]
   (fn [mr]
     (let [token (volatile! nil) ; equal to no other
           result (binding [*match* token] (matcher mr))]
       (if (failure? result)
         (filtered-failure result)
         (filtered-result result token schema opts))))))

;;=============================================================================
;; Schema Validation
;;=============================================================================

(def ^:private subseq-pattern-types
  "Internal pattern types for sequence matching - always valid"
  #{:one :repeat :optional :term :subseq})

(defn- accepts?
  "Whether a pattern of `ptn-type` may meet a value `info` describes."
  [{:keys [type parts]} ptn-type]
  (or (subseq-pattern-types ptn-type)
      (#{:or :not :case :var :val :pred :any :-> :sub} ptn-type)
      (case type
        :any true
        (:map :seq) (= type ptn-type)
        :union (some #(accepts? % ptn-type) (vals parts))
        (= :regex ptn-type))))

(defn- mark-var
  "Core pattern `ptn` with the symbol of the variable it binds marked with
   `schema`, as ::schema metadata. A :repeat binds a run of elements, so its
   symbol gets a seq of `schema`. Skips :filter and :first: a schema that
   declares keys refuses them."
  [ptn schema]
  (let [v (vec ptn)
        [i s] (case (second ptn)
                :var    [2 schema]
                :repeat [(some #(when (= :as (v %)) (inc %)) (range 3 (count v)))
                         (seq-of schema)]
                nil)]
    (if (symbol? (get v i))
      (with-meta (apply list (update v i vary-meta assoc ::schema s)) (meta ptn))
      ptn)))

(defn- first-var-length
  "Index of the first element of seq pattern `ptn` that can match other than
   one element, or nil."
  [ptn core-pattern?]
  (first (keep-indexed (fn [i x] (when-not (and (core-pattern? x) (#{:one :term} (second x))) i))
                       (drop 2 ptn))))

(defn- whole-value-type
  "How core pattern `ptn` meets a value: as its type, or as :map or :seq when
   it compares the value with a map or another collection."
  [[_ ptn-type arg]]
  (or (when (= :val ptn-type) (#{:map :seq} (value-kind arg)))
      ptn-type))

(defn- trim-other-kind
  "`value`, or what `schema` declares of it when it is a collection of another
   kind than `ptn-type`, :map or :seq: a :seq pattern reads the entries of a
   map, and a :map pattern the items of a vector. What a step before made stays
   whole."
  [value ptn-type schema opaque]
  (if (= (value-kind value) ({:map :seq :seq :map} ptn-type))
    (filter-by-schema value schema opaque {:whole (partial still-made *match*)})
    value))

(defn- passes-trimmed?
  "Whether what core pattern `ptn` passes on needs no trim: a :pred trimmed it,
   or it is the result of a function or the groups of a :regex. False when only
   one of its parts may."
  [ptn core-pattern?]
  (let [[_ ptn-type & args] (when (core-pattern? ptn) ptn)]
    (case ptn-type
      (:sub :regex :pred) true
      (:var :->)    (boolean (some #(passes-trimmed? % core-pattern?) args))
      false)))

(defn- reads
  "What `ptn` reads of a data source, as options of `filter-by-schema`."
  [ptn core-pattern?]
  (let [[_ ptn-type & args] (when (core-pattern? ptn) ptn)
        join (fn join [a b]
               (cond
                 (nil? a) b
                 (nil? b) a
                 (or (:read? a) (:read? b)) {:read? true}
                 :else {:named (merge-with join (:named a) (:named b))}))]
    (case ptn-type
      :any      nil
      :map      {:named (into {} (map (fn [[k child]] [k (reads child core-pattern?)])) (partition 2 args))}
      (:or :->) (reduce join nil (map #(reads % core-pattern?) args))
      {:read? true})))

(defn ^:no-doc hides?
  "Whether a trim to `schema` may drop something of a value: false for :any, for
   a map or seq that declares nothing, and for a seq of these."
  [schema]
  (let [parts (fn [schema]
                (let [{:keys [type parts] :as info} (get-schema-info schema)]
                  (if (= :union type) (vals (dissoc parts :leaf)) [info])))
        open? #(and (#{:any :map :seq} (:type %)) (not (declares? %)))]
    (not-every? open? (mapcat #(if (and (= :seq (:type %)) (declares? %)) (mapcat parts (elements %)) [%])
                              (parts schema)))))

(defn- undeclared-path
  "The path to the first field of `v` that `declared`, its trim, lacks, or []
   when the field is in a set. Nil without one, and for a collection that the
   trim dropped: its schema lists no fields."
  {:examples {[#{{:a 1}} #{{}}] []}}
  [v declared]
  (let [fields #(if (map? %) % (zipmap (range) %))]
    (cond (or (nil? declared) (= v declared)) nil
          (set? v) []
          :else (some (fn [[k x]]
                        (if-let [[_ kept] (find (fields declared) k)]
                          (some->> (undeclared-path x kept)
                                   (into [k]))
                          [k]))
                      (fields v)))))

(defn- guess-problem
  "Why map `info` refuses lookup key `k`, which it takes as a key of the data: a
   field that the schema of the keys does not declare tells what the value hides."
  [{:keys [key-schema child-schema]} k]
  (when-let [path (when key-schema (undeclared-path k (filter-by-schema k (key-schema k))))]
    (when (hides? (child-schema k))
      {::undeclared (when (seq path) (assoc-in {} path ["disallowed key"]))})))

(defn- refuse!
  "Throws `refusal`, a [message data], if there is one."
  {:examples {[nil] nil}}
  [[message data :as refusal]]
  (when refusal (throw (ex-info message data))))

(defn- element-schemas
  "The schemas of what the `n` parts of a seq pattern meet under seq `info`, in
   order, nil where it declares none. From `var-len` on, the index of the first
   part of variable length, if any, that is the union of the positions that are
   left."
  {:examples {[{:child-schema {0 :number 1 :string}} 1 3]
                #(= [:number :string :string]
                    (into [(first %)] (map :type) (rest %)))
              [{:child-schema {0 :number}} nil 2] [:number nil]
              ;; no position is left
              [{:child-schema {0 :number}} 1 2] [:number nil]
              [{} nil 1] [nil]
              [{} nil 0] []}}
  [{:keys [child-schema]} var-len n]
  (let [tail (when var-len
               (union-of
                 (take-while some? (map child-schema (iterate inc var-len)))))]
    (mapv (fn [i]
            (cond (and var-len (>= i var-len)) tail
                  child-schema (child-schema i)))
      (range n))))

(defn- position-refusal
  "Why `child`, the part of a seq pattern at position `i`, is refused where list
   `schema` declares no such position, as [message data], or nil when `child`
   does not need an element there."
  {:examples {[:seq 2 '(? :one) seq?]
                ["Position 2 not in schema"
                 {:position 2 :schema :seq ::undeclared true}]
              [:seq 2 '(? :repeat) seq?] nil}}
  [schema i child core-pattern?]
  (when (and (core-pattern? child) (= :one (second child)))
    [(str "Position " i " not in schema")
     {:position i :schema schema ::undeclared true}]))

(defn- check-elements!
  "The parts `args` of a seq pattern, each checked by
   `(check pattern schema trimmed?)` under what `info`, that of list `schema`,
   declares where it stands, see `element-schemas`. Throws for one that needs a
   position that is not declared."
  {:examples {[['(? :one)] {:child-schema {0 :number}} nil :seq seq? vector]
                [['(? :one) :number false]]
              ;; nothing is left for the second, which may be empty
              [['(? :one) '(? :repeat)] {:child-schema {0 :number}} nil :seq
               seq? vector]
                [['(? :one) :number false] ['(? :repeat) nil false]]}}
  [args {:keys [child-schema] :as info} var-len schema core-pattern? check]
  (mapv (fn [i child s]
          (when (and child-schema (nil? s))
            (refuse! (position-refusal schema i child core-pattern?)))
          (check child s false))
    (range)
    args
    (element-schemas info var-len (count args))))

(defn- key-refusal
  "Why map `info` refuses key `k` of a pattern, as [message data], or nil."
  {:examples {[{:valid-keys #{:a}} :a] nil
              [{:valid-keys #{:a}} :pw] ["Key :pw not in schema"
                                         {:key :pw ::undeclared true}]
              [{:key-error (constantly "bad")} :a] ["Invalid key :a: \"bad\""
                                                    {:key :a :error "bad"}]}}
  [info k]
  (when-let [why (or (key-problem info k) (guess-problem info k))]
    (if-let [[_ detail] (when (map? why) (find why ::undeclared))]
      [(cond-> (str (with-key "Key" k) " not in schema")
         detail (str ": " (pr-str detail))) {:key k ::undeclared true}]
      [(str (with-key "Invalid key" k) ": " (pr-str why))
       {:key k :error why}])))

(defn- check-entries!
  "The keys and patterns `args` of a map pattern, each pattern checked by
   `(check pattern schema trimmed?)` under what map `info` declares for its key.
   Throws for a key that `info` refuses."
  {:examples {[[:a '(? :any)] {:valid-keys #{:a} :child-schema {:a :number}}
               vector]
                [:a ['(? :any) :number false]]
              [nil {} vector] []}}
  [args {:keys [child-schema] :as info} check]
  (into []
        (mapcat (fn [[k child]]
                  (refuse! (key-refusal info k))
                  [k (check child (when child-schema (child-schema k)) false)]))
        (partition 2 args)))

(defn- may-make?
  "Whether a :sub or :regex stands anywhere in core pattern `ptn`."
  {:examples {['(? :map :a (? :or (? :regex r) (? :any))) seq?] true
              ['(? :sub f) seq?] true
              ['(? :map :a (? :any)) seq?] false
              [:a seq?] false}}
  [ptn core-pattern?]
  (boolean (when (core-pattern? ptn)
             (or (#{:sub :regex} (second ptn))
                 (some #(may-make? % core-pattern?) (drop 2 ptn))))))

(defn- vary-marked
  "Checked pattern `ptn` with the metadata of the symbol that `mark-var` marked in
   it, if any, as `(f metadata & args)` gives it."
  {:examples {[(list '? :var (with-meta 'x {::schema :any})) assoc :k 1]
                #(= [nil {::schema :any :k 1}] (map meta [(first %) (last %)]))
              ['(? :map x y) assoc :k 1] #(= [nil nil] (map meta (drop 2 %)))}}
  [ptn f & args]
  (with-meta (apply list
               (map #(if (and (symbol? %) (::schema (meta %)))
                       (with-meta % (apply f (meta %) args))
                       %)
                 ptn))
    (meta ptn)))

(defn- makes?
  "Whether what core pattern `ptn` passes on is always a value that a :sub or
   :regex made, and no source data."
  {:examples {['(? :regex r) seq?] true
              ['(? :var x (? :-> (? :any) (? :sub f))) seq?] true
              ;; trimmed, but not made
              ['(? :pred f) seq?] false
              ;; only one alternative, or a part, is made
              ['(? :or (? :regex r) (? :any)) seq?] false
              ['(? :map :a (? :regex r)) seq?] false
              ['x seq?] false}}
  [ptn core-pattern?]
  (let [[_ ptn-type & args] (when (core-pattern? ptn) ptn)]
    (case ptn-type
      (:sub :regex) true
      (:var :->) (boolean (some #(makes? % core-pattern?) args))
      false)))

(defn- trimmed-after
  "What is known of the value of a chain after step `ptn`, when `trimmed?` was
   known before it: :within in a made value, :made when a step made it, true when
   it is trimmed, else false."
  {:examples {[false '(? :any) seq?] false
              [false '(? :pred f) seq?] true
              [true '(? :any) seq?] true
              [false '(? :regex r) seq?] :made
              [true '(? :sub f) seq?] :made
              [:made '(? :any) seq?] :made
              [:within '(? :sub f) seq?] :within}}
  [trimmed? ptn core-pattern?]
  (cond (#{:made :within} trimmed?) trimmed?
        (makes? ptn core-pattern?) :made
        :else (or trimmed? (passes-trimmed? ptn core-pattern?))))

(def ^:private restore-step
  "The step of a chain that gives the next one a made value itself, and not what
   stands for it, see `restore-made`."
  (list '? :update #(restore-made *match* %)))

(defn- check-steps
  "The steps `ptns` of a chain, each checked by `(check pattern schema trimmed?)`.
   A step is trimmed when the chain is, or when `passes-trimmed?` says so of one
   before it. It is :made from the first step on that makes a new value, see
   `trimmed-after`. Once a step may have made one, `restore-step` comes before
   each other, and a variable that is a step is marked with ::refine?, see
   `mark-bound`: its value may be made, though not by its own pattern."
  {:examples {[['(? :pred) '(? :any)] :number seq? false vector]
                [['(? :pred) :number false] ['(? :any) :number true]]
              [['(? :any) '(? :any)] :number seq? false vector]
                [['(? :any) :number false] ['(? :any) :number false]]}}
  [ptns schema core-pattern? trimmed? check]
  (first (reduce (fn [[checked trimmed? maybe-made?] x]
                   (let [step (check x schema trimmed?)]
                     [(if maybe-made?
                        (conj checked
                              restore-step
                              (vary-marked step assoc ::refine? true))
                        (conj checked step))
                      (trimmed-after trimmed? x core-pattern?)
                      (or maybe-made? (may-make? x core-pattern?))]))
           [[] trimmed? false]
           ptns)))

(defn- kind-refusal
  "Why a pattern of `ptn-type` does not meet a schema of `schema-type`."
  {:examples
     {[:map :string] "Schema violation: pattern :map vs schema :string"
      [:map :seq]
        "Schema violation: pattern :map vs schema :seq (the schema declares a list, no lookup by key)"}}
  [ptn-type schema-type]
  (str "Schema violation: pattern "
       ptn-type
       " vs schema "
       schema-type
       (when (= [:map :seq] [ptn-type schema-type])
         " (the schema declares a list, no lookup by key)")))

(defn- item-source?
  "Whether `v` lists its items, can be looked up in, and is no Clojure
   collection."
  {:examples {[[1]] false [nil] false [{:a 1}] false}}
  [v]
  (and (source? v)
       #?(:cljs (satisfies? ILookup v)
          :default (instance? clojure.lang.ILookup v))))

(defn- lookup-data
  "`value` when a pattern may look up items of a list in it: an object that lists
   its items and can be looked up in, the items already looked up in one, or a
   value `opaque` flags. Else a reduced {::refused why}."
  {:examples {[[1] (constantly false) "why"] #(and (reduced? %)
                                                   (= {::refused "why"} @%))
              [nil (constantly false) "why"] #(= {::refused "why"} @%)
              [[1] (constantly true) "why"] [1]
              [(mark-looked-up {0 1}) (constantly false) "why"] {0 1}}}
  [value opaque why]
  (if (or (opaque value) (looked-up? value) (item-source? value))
    value
    (reduced {::refused why})))

(defn- lookup-pattern
  "Map pattern `ptn` as one that looks up items of a list: it fails with `why` on
   a value that `lookup-data` refuses. No step changes the value, so that an
   object that was only read stays as it was in the $ of a sequence around it."
  {:examples {['(? :map 0 (? :any)) (constantly false) "why"]
                #(= '[4 :-> :update (? :map 0 (? :any))]
                    [(count %) (nth % 1) (second (nth % 2)) (nth % 3)])}}
  [ptn opaque why]
  (list '? :-> (list '? :update #(lookup-data % opaque why)) ptn))

(defn- pattern-refusal
  "Why `schema` refuses core pattern `ptn` itself, whatever its parts are, as
   [message data], or nil. `items?` tells that it looks up items of a list."
  {:examples {['(? :map :a (? :any)) :string false]
                ["Schema violation: pattern :map vs schema :string"
                 {:pattern-type :map :schema-type :string :schema :string}]
              ['(? :map 0 (? :any)) :seq true] nil
              ['(? :map :a (? :any)) :map false] nil
              ;; a keyword reads a key of a map this schema does not declare
              ['(? :sub :k) :string false]
                ["(? :sub :k) needs a function under a schema"
                 {:value :k :schema :string}]
              ['(? :sub :k) :any false] nil}}
  [[_ ptn-type :as ptn] schema items?]
  (let [{:keys [type] :as info} (get-schema-info schema)]
    (cond (not (or items? (accepts? info (whole-value-type ptn))))
            [(kind-refusal ptn-type type)
             {:pattern-type ptn-type :schema-type type :schema schema}]
          (and (= :sub ptn-type) (not= :any type) (not (fn? (last ptn))))
            [(str "(? :sub "
                  (pr-str (last ptn))
                  ") needs a function under a schema")
             {:value (last ptn) :schema schema}])))

(defn- split-sub
  "Core pattern `ptn`, with (? :sub p f) as a chain: f meets what p gives."
  {:examples {['(? :sub (? :any) inc)] '(? :-> (? :any) (? :sub inc))
              ['(? :sub inc)] '(? :sub inc)
              ['(? :any)] '(? :any)}}
  [ptn]
  (if (and (= :sub (second ptn)) (= 4 (count ptn)))
    (list '? :-> (nth ptn 2) (list '? :sub (nth ptn 3)))
    ptn))

(defn- trim-kind
  "Which trim the value of core pattern `ptn` needs before the match under
   `info`, see `trim-step`, or nil. `items?` tells that `ptn` looks up items of a
   list, `var-len` is the index of its first part of variable length against a
   positional schema, if any."
  {:examples {;; calls a function on its value
              ['(? :pred) {:type :number} false nil] :read-all
              ;; compares a collection
              ['(? :val {:a 1}) {:type :map} false nil] :read-all
              ['(? :val 1) {:type :number} false nil] nil
              ;; what an item shows depends on the content of the list
              ['(? :map) {:type :seq :resolve identity} true nil] :seal
              ['(? :map) {:type :seq :positional? true} true nil] :seal
              ['(? :map) {:type :seq} true nil] :other-kind
              ['(? :map) {:type :union :resolve identity} false nil] :read-named
              ['(? :seq) {:type :seq} false 1] :read-named
              ['(? :map) {:type :map} false nil] :other-kind
              ['(? :map) {:type :any} false nil] nil}}
  [[_ ptn-type :as ptn] {:keys [type resolve] :as info} items? var-len]
  (let [collection? (#{:map :seq} ptn-type)
        typed? (not= :any type)]
    (cond (and typed? (= :sub ptn-type)) :function-input
          (and typed?
               (or (= :pred ptn-type) (not= ptn-type (whole-value-type ptn))))
            :read-all
          (and items? (or resolve (:positional? (narrow info :seq)))) :seal
          (or var-len (and resolve collection?)) :read-named
          (and collection? typed?) :other-kind)))

(defn- items-info
  "The info of a map of lookup keys to the items they give in the list that
   `info-of-list` declares, for a map pattern. A map as key is undeclared when it
   has a field that an element which can be a map hides: a match would tell it. A
   number is taken also past the last position of a tuple, as it may be an id:
   what the object gives for it decides."
  {:examples
     {[(get-schema-info (seq-of {:id :number}))]
        #(= [nil {::undeclared {:pw ["disallowed key"]}} nil]
            [(key-problem % {:id 1}) (key-problem % {:pw 1}) (key-problem % 7)])
      ;; the second position hides the name
      [(info {:type :seq
              :positional? true
              :child-schema {0 {:id :number :name :string} 1 {:id :number}}})]
        #(= [nil {::undeclared {:name ["disallowed key"]}} nil nil]
            [(key-problem % {:id 8}) (key-problem % {:id 8 :name "b"})
             (key-problem % 1) (key-problem % 2)])
      ;; a tuple without positions has no item
      [(info {:type :seq :positional? true :child-schema {}})]
        #(= {::undeclared nil} (key-problem % 0))}}
  [info-of-list]
  (let [own (narrow info-of-list :seq)
        item (declared-item own)
        hidden-field (fn [k s]
                       (guess-problem {:key-schema (constantly s)
                                       :child-schema (constantly s)}
                                      k))]
    (info {:type :map
           :key-error (fn [k]
                        (cond (map? k) (some #(hidden-field k %)
                                             (item-key-schemas own))
                              (nil? item) {::undeclared nil}))
           :child-schema (constantly item)})))

(defn- looks-up-items?
  "Whether a :map pattern with the keys `ks` is a lookup of items in the list
   that `info` declares: each key is a position, or a map, which stands for
   fields of an item, where an item can be a map. False without keys, and when
   `info` takes a map too: then the schema of the map judges the keys. Whether
   the items declare the fields, or a tuple has the position, is not told here,
   see `items-info`."
  {:examples {[(get-schema-info (seq-of {:id :number})) [{:id 1} 0]] true
              [(get-schema-info (seq-of :any)) [{:id 1}]] true
              ;; a list that declares no elements
              [(info {:type :seq}) [{:id 1}]] true
              ;; no item is a map
              [(get-schema-info (seq-of :string)) [{:id 1}]] false
              ;; a position is taken whatever the items are
              [(get-schema-info (seq-of :string)) [0]] true
              ;; the map part judges the keys
              [(union-of [{:a :number} (seq-of {:id :number})]) [{:id 1}]] false
              [(get-schema-info :any) [{:id 1}]] false
              ;; a list or a leaf
              [(union-of [:string (seq-of {:id :number})]) [{:id 1} 0]] true
              ;; no lookup of an item
              [(get-schema-info (seq-of {:id :number})) []] false
              [(get-schema-info (seq-of {:id :number})) [:a]] false
              [(get-schema-info (seq-of {:id :number})) [-1]] false}}
  [info ks]
  (boolean (and (list-info? info)
                (seq ks)
                (every? #(or (nat-int? %)
                             (and (map? %)
                                  (seq (item-key-schemas (narrow info :seq)))))
                        ks))))

(deftype ^:no-doc DeclaredSource [listed lookup]
  #?@(:cljs [ILookup (-lookup [_ k] (lookup k nil))
             (-lookup [_ k not-found] (lookup k not-found)) ISeqable
             (-seq [_] (seq (listed))) ICounted (-count [_] (count (listed)))]
      :default [clojure.lang.ILookup (valAt [_ k] (lookup k nil))
                (valAt [_ k not-found] (lookup k not-found))
                clojure.lang.Seqable (seq [_] (seq (listed)))
                clojure.lang.Counted (count [_] (count (listed)))]))

(defn- source-data
  "The Clojure collection of the `items` a source lists: a map when each is a
   map entry, or there is none, else the items as they are."
  {:examples {[(seq {:a 1})] {:a 1} [[{:a 1}]] [{:a 1}] [nil] {}}}
  [items]
  (if (every? map-entry? items) (into {} items) items))

(defn- source-trim
  "What a trim to `schema` does with a source: :drop it when no map or seq is
   declared, keep it :whole when nothing can be hidden, else show what is
   :declared."
  {:examples {[:any] :whole
              [:map] :whole
              [:string] :drop
              [{:a :number}] :declared
              [(seq-of {:a :number})] :declared
              [(union-of [:string {:a :number}])] :declared}}
  [schema]
  (let [{:keys [type parts resolve]} (get-schema-info schema)
        types (if (= :union type) (keys parts) [type])]
    (cond (not-any? #{:any :map :seq} types) :drop
          (or resolve (hides? schema)) :declared
          :else :whole)))

(defn- declared-child
  "The schema of what a lookup of key `k` gives in a value `info` describes, or
   nil when `info` declares no such key."
  {:examples
     {[{:type :map :valid-keys #{:a} :child-schema {:a :number}} :a] :number
      [{:type :map :valid-keys #{:a} :child-schema {:a :number}} :pw] nil
      [{:type :map} :a] :any
      [{:type :any} :a] :any
      [{:type :seq} 0] nil}}
  [info k]
  (let [{:keys [type child-schema] :or {child-schema (constantly :any)} :as own}
          (narrow info :map)]
    (case type
      :any :any
      :map (when-not (or (key-problem own k)
                         (guess-problem (assoc own :child-schema child-schema)
                                        k))
             (child-schema k))
      nil)))

(defn- lookup-info
  "The info, of those `info` declares, that a lookup of key `k` meets in a
   source: a seq info where a list answers it. Where a map is declared too, that
   one answers each key it declares, and the list another key if the source lists
   no map. `content`, a delay of what the source lists, is read only when it
   decides."
  {:examples {[{:type :any} :a (delay {})] {:type :any}
              [{:type :map} :a (delay {})] {:type :map}
              [{:type :seq} {:id 1} (delay [])] {:type :seq}
              [(union-of [:string (seq-of :number)]) 0 (delay [1])]
                #(= :seq (:type %))
              ;; a map or a list
              [(union-of [{:a :number} (seq-of :number)]) :a (delay [1])]
                #(= :union (:type %))
              [(union-of [{:a :number} (seq-of :number)]) :b (delay [1])]
                #(= :seq (:type %))
              [(union-of [{:a :number} (seq-of :number)]) :b (delay {:b 1})]
                #(= :union (:type %))}}
  [info k content]
  (let [{:keys [resolve parts] :as own}
          (if (by-value? info k) (info-of info @content) info)]
    (if (or (list-info? own)
            (and (:seq parts)
                 (nil? (declared-child own k))
                 (not (map? @content))))
      (narrow (if resolve (resolve @content) own) :seq)
      own)))

(defn- item-positions
  "The positions in `items` of `item`, which a lookup of key `k` gave: where it
   itself stands, else where an equal one does, or nil. Only `k` when that is one
   of them. A number that is none of them is an id, and tells no position."
  {:examples {[[:a :b :a] :latest :a] [0 2]
              [[:a :b :a] 2 :a] [2]
              ;; the ids start at 1
              [[{:id 1} {:id 2}] 1 {:id 1}] [0]
              [[{:id 1} {:id 2}] {:id 2} {:id 2}] [1]
              [[:a] 0 :b] nil
              [nil 0 :a] nil}}
  [items k item]
  (let [where (fn [same?]
                (seq (keep-indexed (fn [i x] (when (same? item x) i)) items)))
        positions (or (where identical?) (where =))]
    (if (some #(= k %) positions) [k] positions)))

(defn- known-positions
  "The positions of `item`, which a lookup of key `k` gave, in a list: those that
   `items`, the listing, tells, else those that an earlier lookup noted in it. A
   view that is sealed once more lists new views inside its items, so the item
   equals none of them. Nil when neither tells any."
  {:examples {[[{:id 7} {:id 8}] {:id 8} {:id 8}] [1]
              ;; the listing counts more than the note
              [[{:id 7} {:id 8}] :b (with-meta {:id 8} {::positions [0]})] [1]
              ;; not equal to what is listed
              [[{:id 7 :notes 1}] {:id 7}
               (with-meta {:id 7 :notes 2} {::positions [0]})]
                [0]
              [[{:id 7}] {:id 9} {:id 9}] nil}}
  [items k item]
  (or (item-positions items k item) (noted-positions item)))

(defn- look-up-declared
  "The value of key `k` in `source`, trimmed by `(trim value schema)`, or
   `not-found` when `source` has none or `schema` does not declare `k`. Where
   `schema` declares a list, `source` is asked for any `k`, see `look-up-item`.
   `(data)`, the content of `source`, is called only when what is declared for
   the value depends on it."
  {:examples
     {[{:a 1 :pw 2} {:a :number} (constantly {}) filter-by-schema :a :none] 1
      [{:a 1 :pw 2} {:a :number} (constantly {}) filter-by-schema :pw :none]
        :none
      [{} {:a :number} (constantly {}) filter-by-schema :a :none] :none
      [{:a {:b 1 :pw 2}} {:a {:b :number}} (constantly {}) filter-by-schema :a
       nil]
        {:b 1}}}
  [source schema data trim k not-found]
  (let [content (delay (data))
        info (lookup-info (get-schema-info schema) k content)]
    (if (= :seq (:type info))
      (look-up-item source
                    info
                    #(known-positions @content %1 %2)
                    trim
                    k
                    not-found)
      (let [child (declared-child info k)
            v (if child (get source k ::none) ::none)]
        (if (= ::none v) not-found (trim v child))))))

(defn ^:no-doc seal-source
  "What stands for `source`, an object that lists its items and is no Clojure
   collection, in a result under `schema`, as the `:source` of
   `filter-by-schema`: a view that lists and looks up only what `schema`
   declares, at any depth, as the trim of a map or seq of the same content
   would. Where `schema` declares a list, the view passes each lookup, such as by
   an item's id or by position, on to `source` and trims the item found: nil or
   the default comes back only when `source` has no such item, or lists it past
   the last position that `schema` declares. Where each position has its own
   schema, the item is trimmed by that of the position it is listed at, whatever
   the key is. One that is not listed is trimmed by those of all positions that
   can describe it. It reads `source` when it is read itself. Nil when `schema`
   declares no map or seq, and `source` itself when `schema` hides nothing.
   A view that a pattern is to match takes `opaque`: a value it flags, `source`
   or one in it, stays as it is, see `filter-by-schema`."
  {:examples
     {;; what is not declared is not listed
      [(->DeclaredSource (constantly {:name "a" :pw "x"}) (constantly "x"))
       {:name :string}]
        #(= {:name "a"} (into {} %))
      ;; nor looked up
      [(->DeclaredSource (constantly {:pw "x"}) (constantly "x"))
       {:name :string}]
        #(= ["x" :none] [(get % :name) (get % :pw :none)])
      ;; each row of a list is trimmed
      [(->DeclaredSource (constantly [{:id 1 :pw "x"}]) (constantly nil))
       (seq-of {:id :number})]
        #(= [{:id 1}] (vec (seq %)))
      [(->DeclaredSource (constantly {:pw "x"}) (constantly nil)) :string] nil}}
  ([source schema] (seal-source source schema nil))
  ([source schema opaque]
   (case (if (and opaque (opaque source)) :whole (source-trim schema))
     :whole source
     :drop nil
     :declared
       (let [data #(source-data (seq source))
             seal #(seal-source %1 %2 opaque)
             trim #(filter-by-schema %1 %2 opaque {:source seal})]
         (->DeclaredSource
           #(trim (data) schema)
           (fn [k not-found]
             (look-up-declared source schema data trim k not-found)))))))

(defn- named-reads
  "What core pattern `ptn` reads of a data source before it matches, as options
   of `filter-by-schema`: a map pattern reads below a key only where the schema
   of the key depends on the value, as `info` says."
  {:examples {['(? :map :a (? :val 1)) {:by-value? #{:a}} seq?]
                {:named {:a {:read? true}}}
              ['(? :map :a (? :val 1)) {} seq?] {:named {:a nil}}
              ['(? :seq (? :one)) {} seq?] {:read? true}}}
  [ptn info core-pattern?]
  (let [below-by-value (fn [[k below]] [k (when (by-value? info k) below)])]
    (cond-> (reads ptn core-pattern?)
      (= :map (second ptn)) (update :named #(into {} (map below-by-value) %)))))

(defn- seal-list
  "`value` as a pattern that looks up items of a list may see it, where the
   content of the list decides what an item shows: a source as its sealed view,
   which can still answer any key, and other data trimmed to `schema`. A value
   that `opaque` flags stays as it is."
  {:examples {[[{:a 1 :b 2}] (seq-of {:b :number}) (constantly false)] [{:b 2}]
              [nil (seq-of {:b :number}) (constantly false)] nil
              [[{:a 1 :b 2}] (seq-of {:b :number}) (constantly true)] [{:a 1
                                                                        :b 2}]
              [(->DeclaredSource (constantly []) (constantly {:a 1 :b 2}))
               (seq-of {:b :number}) (constantly false)]
                #(= {:b 2} (get % {:b 2}))}}
  [value schema opaque]
  (filter-by-schema value schema opaque {:source #(seal-source %1 %2 opaque)}))

(defn- function-input
  "`value` as the function of a :sub may see it: its result is not trimmed, so
   nothing that `schema` does not declare may be in it, also not within a value
   that `opaque` flags. Data sources are read, but for a flagged one, which is
   sealed. What a step before made is whole and without its note. A reduced
   reason when a source cannot be read."
  {:examples {[{:a 1 :z 0} {:a :number} (constantly false)] #(= {:a 1} %)
              ;; within a flagged value
              [{:a {:op true :b 1}} {:a {:b :number}} #(and (map? %) (:op %))]
                #(= {:a {:b 1}} %)
              [[1] :string (constantly false)] nil
              [nil :string (constantly false)] nil}}
  [value schema opaque]
  (let [read (read-declared value schema opaque {:read? true})]
    (if (reduced? read)
      read
      (filter-by-schema read
                        schema
                        nil
                        {:source #(seal-source %1 %2)
                         :whole (partial whole-in *match*)}))))

(defn- trim-step
  "The pattern that trims a value to `schema` before core pattern `ptn` meets it,
   or nil without a `kind`, as `trim-kind` gives it:
   `:function-input` leaves nothing undeclared for a :sub, see `function-input`.
   `:read-all` reads the data sources in it too.
   `:seal` gives the sealed view of a source, see `seal-list`.
   `:read-named` reads a source as far as `ptn` does. With `views?`, one that
   `ptn` looks up items of a list in is sealed instead.
   `:other-kind` trims only a collection of another kind than `ptn` is for."
  {:examples {[nil '(? :any) :any (constantly false) seq? false] nil
              [:other-kind '(? :seq) {:a :number} (constantly false) seq? false]
                #(= [[:a 1]] (vec ((nth % 2) {:a 1 :b 2})))
              [:read-all '(? :pred) {:a :number} (constantly false) seq? false]
                #(= {:a 1} ((nth % 2) {:a 1 :b 2}))
              [:seal '(? :map) (seq-of {:a :number}) (constantly false) seq?
               true]
                #(= [{:a 1}] ((nth % 2) [{:a 1 :b 2}]))}}
  [kind ptn schema opaque core-pattern? views?]
  (let [trim (case kind
               :function-input #(function-input % schema opaque)
               :read-all #(read-declared % schema opaque {:read? true})
               :seal #(seal-list % schema opaque)
               :read-named
                 (let [opts (cond-> (named-reads ptn
                                                 (get-schema-info schema)
                                                 core-pattern?)
                              views? (assoc :view #(seal-source %1 %2 opaque)))]
                   #(read-declared % schema opaque opts))
               :other-kind #(trim-other-kind % (second ptn) schema opaque)
               nil)]
    (when trim (list '? :update trim))))

(defn- mark-bound
  "`checked`, core pattern `ptn` with its parts checked, with the symbol it binds
   marked, see `mark-var`: with `made-schema` when the value it meets is `made?` or
   it makes one, else with `schema`, and with ::refine? when only the match tells
   what in the value is made. ::result? tells that the variable gives the made
   value it binds as the value of the match: `with-made-step` takes it off a
   variable within another pattern."
  {:examples
     {['(? :var x (? :regex r)) '(? :var x (? :regex r)) :string seq? false]
        #(= [true true]
            ((juxt (comp (partial identical? made-schema) ::schema) ::result?)
              (meta (nth % 2))))
      ['(? :var x (? :any)) '(? :var x (? :any)) :string seq? true]
        #(= {::schema made-schema} (meta (nth % 2)))
      ['(? :var x (? :any)) '(? :var x (? :any)) :string seq? false]
        #(= {::schema :string} (meta (nth % 2)))
      ['(? :var x (? :or (? :regex r) (? :any)))
       '(? :var x (? :or (? :regex r) (? :any))) :string seq? false]
        #(= {::schema :string ::refine? true} (meta (nth % 2)))}}
  [checked ptn schema core-pattern? made?]
  (cond (makes? ptn core-pattern?)
          (vary-marked (mark-var checked made-schema) assoc ::result? true)
        made? (mark-var checked made-schema)
        (may-make? ptn core-pattern?)
          (vary-marked (mark-var checked schema) assoc ::refine? true)
        :else (mark-var checked schema)))

(def ^:private made-step
  "The step of a chain that notes its value as made, see `mark-made`."
  (list '? :update #(mark-made *match* %)))

(defn- with-made-step
  "`checked`, the checked form of `ptn`, a part of another pattern. With `noted?`,
   followed by `made-step` when `ptn` is a variable or chain that gives a made
   value: a variable does not note its value itself, see `without-made-step`, and
   a chain may have lost the note."
  {:examples {['(? :var x (? :regex r)) '(? :var x (? :regex r)) seq? true]
                #(= (list '? :-> '(? :var x (? :regex r)) made-step) %)
              ['(? :var x (? :regex r)) '(? :var x (? :regex r)) seq? false]
                '(? :var x (? :regex r))
              ;; no longer the variable that gives the value of the match
              [(list '?
                     :var
                     (with-meta 'y {::schema :any ::result? true})
                     '(? :regex r)) '(? :var y (? :regex r)) seq? false]
                #(= {::schema :any} (meta (nth % 2)))
              ['(? :var x (? :any)) '(? :var x (? :any)) seq? true]
                '(? :var x (? :any))
              [:a :a seq? true] :a}}
  [checked ptn core-pattern? noted?]
  (let [ptn-type (when (makes? ptn core-pattern?) (second ptn))
        inner
          (if (= :var ptn-type) (vary-marked checked dissoc ::result?) checked)]
    (if (and noted? (#{:var :->} ptn-type))
      (list '? :-> inner made-step)
      inner)))

(defn- needs-trim?
  "Whether a pattern of `ptn-type` trims its value itself, when `trimmed?` is
   known of it, see `trimmed-after`. A :sub does unless the value is made: the
   trim for a :pred leaves flagged values as they are."
  {:examples {[:pred false] true
              [:pred true] false
              [:pred :made] false
              [:sub true] true
              [:sub :made] false
              [:sub :within] false}}
  [ptn-type trimmed?]
  (or (not trimmed?) (and (= :sub ptn-type) (true? trimmed?))))

(defn- with-steps
  "Checked pattern `checked` of `ptn-type` after step `trim`, if any, and, with
   `noted?`, before `made-step` when it makes a value."
  {:examples {['(? :any) :any nil true] '(? :any)
              ['(? :pred f) :pred '(? :update t) true]
                '(? :-> (? :update t) (? :pred f))
              ['(? :regex r) :regex nil true]
                #(= (list '? :-> '(? :regex r) made-step) %)
              ['(? :regex r) :regex nil false] '(? :regex r)
              ['(? :sub f) :sub '(? :update t) true]
                #(= (list '? :-> '(? :update t) '(? :sub f) made-step) %)}}
  [checked ptn-type trim noted?]
  (let [steps (cond-> (if trim [trim checked] [checked])
                (and noted? (#{:sub :regex} ptn-type)) (conj made-step))]
    (if (next steps) (apply list '? :-> steps) checked)))

(defn- without-made-step
  "Checked pattern `ptn` without a `made-step` at its end: the symbol of the
   variable that binds its value tells that it is made."
  {:examples {[(list '? :-> '(? :regex r) made-step)] '(? :regex r)
              [(list '? :-> '(? :any) '(? :sub f) made-step)]
                '(? :-> (? :any) (? :sub f))
              ['(? :any)] '(? :any)
              ['x] 'x}}
  [ptn]
  (if (and (seq? ptn) (identical? made-step (last ptn)))
    (let [steps (butlast (drop 2 ptn))]
      (if (next steps) (apply list '? :-> steps) (first steps)))
    ptn))

(defn- check-parts
  "The arguments of core pattern `ptn`, each that is a pattern checked by
   `(check pattern schema trimmed?)` under what it meets: in a map or seq pattern
   what `declared`, the info of the map or list, has for it, else `schema`, that
   of the value of `ptn`. For `var-len` see `element-schemas`, for `trimmed?`
   `trimmed-after`."
  {:examples {['(? :var x (? :any)) :string nil nil seq? false (fn [p _ _] p)]
                '[x (? :any)]
              ['(? :-> (? :pred f) (? :any)) :string nil nil seq? false vector]
                '[[(? :pred f) :string false] [(? :any) :string true]]
              ['(? :map :a (? :any)) {:a :number}
               {:valid-keys #{:a} :child-schema {:a :number}} nil seq? false
               vector]
                '[:a [(? :any) :number false]]
              ;; data to compare
              ['(? :val 1) :number nil nil seq? false nil] [1]}}
  [[_ ptn-type & args] schema declared var-len core-pattern? trimmed? check]
  (case ptn-type
    :map (check-entries! args declared check)
    :seq (check-elements! args declared var-len schema core-pattern? check)
    :val args
    :-> (check-steps args schema core-pattern? trimmed? check)
    :var (mapv #(without-made-step (check % schema trimmed?)) args)
    ;; Other pattern types meet the same value
    (mapv #(check % schema trimmed?) args)))

(defn- part-trimmed
  "What is known, see `trimmed-after`, of the value that a part of a pattern of
   `ptn-type` meets, when `trimmed?` is known of the value of the pattern, and
   `part-trimmed?` of the part alone: what is in a made value is :within it."
  {:examples {[:map false false] false
              [:-> false :made] :made
              [:map :made false] :within
              [:seq :within false] :within
              [:or :made :made] :made
              [:or :within :within] :within
              [:map true false] false}}
  [ptn-type trimmed? part-trimmed?]
  (cond (not (#{:made :within} trimmed?)) part-trimmed?
        (#{:map :seq} ptn-type) :within
        :else trimmed?))

(defn ^:no-doc check-pattern!
  "Validate pattern against schema. Throws on violation.
   Returns the pattern, the symbol of each variable marked with the schema of
   the value it binds (see `mark-bound`), and a value that a :sub or :regex makes
   noted as made (see `mark-made`): the schema limits the data that it is made
   from, not the value. In it, these patterns trim their value before matching,
   so they see only what the schema declares:
   - a seq pattern with a variable-length element against a positional
     schema. From that element on, each element meets the union of the
     positions it may hold.
   - a map or seq pattern against a union that picks its alternative, or that
     meets a collection of the other kind. The first reads a data source as far
     as the pattern does, where what is declared depends on the value: a
     variable is marked with what all alternatives declare.
   - one that compares a collection or calls a function on its value. It reads
     the data sources too. In a chain, it does not trim again what
     `passes-trimmed?` says a step before trimmed or made, but for a :sub, see
     `needs-trim?`.
   core-pattern? checks if x is a (? :type ...) pattern, and opaque flags the
   values that trim keeps. trimmed? tells that the value is trimmed already. It
   is :made for one that a step before made, of which no part is trimmed, and
   :within for what is in such a value, which needs no note of its own.
   views? tells that the caller shows data sources as views, see `seal-source`.
   Only then may a map pattern look up items where the schema declares a list,
   by position or by a map of fields that the items declare, see
   `looks-up-items?`. It matches only an object that lists its items and can be
   looked up in, and meets its sealed view where the content of the list decides
   what an item shows. Without views?, a map pattern against a list is refused."
  {:examples {;; without a schema, the pattern as is
              ['(? :any) nil seq?] (partial = '(? :any))}}
  ([ptn schema core-pattern?]
   (check-pattern! ptn schema core-pattern? (constantly false)))
  ([ptn schema core-pattern? opaque]
   (check-pattern! ptn schema core-pattern? opaque false))
  ([ptn schema core-pattern? opaque trimmed?]
   (check-pattern! ptn schema core-pattern? opaque trimmed? false))
  ([ptn schema core-pattern? opaque trimmed? views?]
   (if-not (and schema (core-pattern? ptn))
     ptn
     (let [[_ ptn-type & args :as ptn] (split-sub ptn)
           info (get-schema-info schema)
           items? (and views?
                       (= :map ptn-type)
                       (looks-up-items? info (take-nth 2 args)))
           _ (refuse! (pattern-refusal ptn schema items?))
           declared (if items? (items-info info) (narrow info ptn-type))
           var-len (when (and (:positional? declared) (= :seq ptn-type))
                     (first-var-length ptn core-pattern?))
           made? (boolean (#{:made :within} trimmed?))
           check (fn [part s known]
                   (let [known (part-trimmed ptn-type trimmed? known)
                         noted? (and s (not= :within known))]
                     (-> part
                         (check-pattern! s core-pattern? opaque known views?)
                         (with-made-step part core-pattern? noted?))))
           parts (check-parts ptn
                              schema
                              declared
                              var-len
                              core-pattern?
                              trimmed?
                              check)
           checked (with-meta (apply list '? ptn-type parts) (meta ptn))
           refusal (when items? (kind-refusal ptn-type (:type info)))
           kind (when (needs-trim? ptn-type trimmed?)
                  (trim-kind ptn info items? var-len))
           trim (trim-step kind ptn schema opaque core-pattern? views?)]
       (-> checked
           (mark-bound ptn schema core-pattern? made?)
           (cond-> items? (lookup-pattern opaque refusal))
           (with-steps ptn-type trim (not= :within trimmed?)))))))
