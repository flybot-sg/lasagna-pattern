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

(defn ^:no-doc filter-by-schema
  "Trim `value` to what `schema` declares: a map to its declared keys, each key
   and value under its own schema, a seq or set element by element. A
   collection of the host, such as a java.util.Map, becomes a Clojure one.
   Drops a collection `schema` declares no map or seq for, with its entry when
   it is a key, and an object that holds values, such as an atom. `:any`, and a
   map or seq schema that declares no keys or elements, keep it whole.

   A trim before a match takes `opaque`: it keeps a value `(opaque v)` flags,
   and reads the declared keys of an ILookup into a map. Its options say what to
   read of a data source, which it otherwise leaves as it is:
   `:named` {key options}, only these keys, each with its own options.
   `:read?` all, at any depth: a source that lists its items becomes a vector,
   and an ILookup whose keys `schema` cannot list throws.
   `:source` (fn [source schema]) -> what stands for a source that lists its
   items and is not read, at any depth, see `seal-source`."
  {:examples {;; a map keeps its declared keys, each trimmed under its own schema
              [{:a {:b 1 :z 0} "s" 1} {:a {:b :number}}] (partial = {:a {:b 1}})
              ;; before a match, it keeps an opaque value and reads the keys of an ILookup
              [{:a :e :b {:c 1} :z :e} {:a {:c :any} :b :number} #{:e {:c 1}}]
                (partial = {:a :e :b {:c 1}})}}
  ([value schema] (filter-by-schema value schema nil))
  ([value schema opaque] (filter-by-schema value schema opaque nil))
  ([value schema opaque {:keys [named read? source] :as opts}]
   (let [value (if (and read? (source? value) (not (opaque value)))
                 (vec (seq value))
                 value)
         everywhere (when (or read? source) opts)
         below #(or everywhere (get named %))
         lookup? (and opaque
                      (or (lookup-only? value) (and named (source? value))))
         kind (if lookup? :map (value-kind value))]
     (if (or (nil? kind) (and opaque (opaque value)))
       (if (and source (source? value)) (source value schema) value)
       (let [data (clojure-data value)
             resolved (info-of schema data)
             {:keys [type valid-keys key-error key-schema child-schema]
              :as info}
               (narrow resolved kind)
             ks (if named (keys named) valid-keys)
             listed (when (and lookup? (= :map type) ks)
                      (into {}
                            (keep #(let [v (get value % ::none)]
                                     (when (not= ::none v) [% v])))
                            ks))
             value (or listed value)
             data (or listed data)
             trim-key #(cond-> %
                         key-schema
                           (filter-by-schema (key-schema %) opaque everywhere))]
         (cond (and read?
                    (lookup-only? value)
                    (= :map type)
                    (or key-error child-schema))
                 (throw (ex-info
                          "The schema does not list the keys of this lookup"
                          {::unlisted true}))
               (or (= type :any)
                   (and (lookup-only? value)
                        (if read? (= :map type) (#{:map :seq} type))))
                 value
               (and (map? data) (= type :map))
                 (cond-> (if (declares? info)
                           (reduce-kv (fn [acc k v]
                                        (if (key-problem info k)
                                          acc
                                          (let [key (trim-key k)]
                                            (cond-> acc
                                              (or (nil? k) (some? key))
                                                (assoc key
                                                  (cond-> v
                                                    child-schema
                                                      (filter-by-schema
                                                        (child-schema k)
                                                        opaque
                                                        (below k))))))))
                                      {}
                                      data)
                           value)
                   (and (map? value) (seq (:branches resolved)))
                     (vary-meta assoc ::branches (:branches resolved)))
               (and (= :seq kind) (= type :seq))
                 (if child-schema
                   (let [trim (fn [i v]
                                (when-let [s (child-schema i)]
                                  (filter-by-schema v s opaque (below i))))]
                     (cond (vector? data) (into [] (map-indexed trim) data)
                           (set? data) (into #{} (map #(trim 0 %)) data)
                           :else (cond-> (map-indexed trim data) read? doall)))
                   value)))))))

(defn- read-declared
  "`value` as a pattern may see it: what `schema` declares, with the data sources
   read as `opts` of `filter-by-schema` say. A reduced reason when one cannot be
   read."
  [value schema opaque opts]
  (try (filter-by-schema value schema opaque opts)
       (catch #?(:cljs ExceptionInfo :default clojure.lang.ExceptionInfo) e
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
   hold the same value under the schemas of both."
  [[sym-a a] [sym-b b]]
  (let [schemas (keep (comp ::schema meta) [sym-a sym-b])
        trim    #(reduce filter-by-schema % schemas)]
    (boolean (and (seq schemas) (= (trim a) (trim b))))))

(defn ^:no-doc wrap-with-schema-filter
  "Wrap matcher to filter :val by schema, and each var by the schema
   `check-pattern!` marked its symbol with. Records those schemas as
   ::var-schemas on the result's metadata. A failure loses its :value, the
   data where the match failed, unless it is an :opaque failure: then its
   :value is the value :opaque flagged. failure? checks for MatchFailure.
   `opts` are options of `filter-by-schema`: without a `:source`, a data source
   in the result stays as it is, for a caller that realizes it and trims then."
  ([matcher schema failure?]
   (wrap-with-schema-filter matcher schema failure? nil))
  ([matcher schema failure? opts]
   (fn [mr]
     (let [result (matcher mr)]
       (if (failure? result)
         (cond-> result
           (not= :opaque (:matcher-type result)) (assoc :value nil))
         (let [schemas (var-schemas (keys (:vars result)))]
           (-> result
               (update :val #(filter-by-schema % schema nil opts))
               (update :vars filter-vars-by-schema schemas opts)
               (vary-meta assoc ::var-schemas schemas))))))))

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
   map, and a :map pattern the items of a vector."
  [value ptn-type schema opaque]
  (if (= (value-kind value) ({:map :seq :seq :map} ptn-type))
    (filter-by-schema value schema opaque)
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

(defn ^:no-doc check-pattern!
  "Validate pattern against schema. Throws on violation.
   Returns the pattern, the symbol of each variable marked with the schema of
   the value it binds (see `mark-var`). In it, these patterns trim their value
   before matching, so they see only what the schema declares:
   - a seq pattern with a variable-length element against a positional
     schema. From that element on, each element meets the union of the
     positions it may hold.
   - a map or seq pattern against a union that picks its alternative, or that
     meets a collection of the other kind. The first reads a data source as far
     as the pattern does, where what is declared depends on the value: a
     variable is marked with what all alternatives declare.
   - one that compares a collection or calls a function on its value. It reads
     the data sources too. In a chain, it does not trim again what
     `passes-trimmed?` says a step before trimmed or made.
   core-pattern? checks if x is a (? :type ...) pattern, and opaque flags the
   values that trim keeps."
  {:examples {;; without a schema, the pattern as is
              ['(? :any) nil seq?] (partial = '(? :any))}}
  ([ptn schema core-pattern?]
   (check-pattern! ptn schema core-pattern? (constantly false)))
  ([ptn schema core-pattern? opaque]
   (check-pattern! ptn schema core-pattern? opaque false))
  ([ptn schema core-pattern? opaque trimmed?]
   (if-not (and schema (core-pattern? ptn))
     ptn
     (let [;; the function of (? :sub p f) meets what p gives
           ptn (if (and (= :sub (second ptn)) (= 4 (count ptn)))
                 (list '? :-> (nth ptn 2) (list '? :sub (nth ptn 3)))
                 ptn)
           ptn-type (second ptn)
           value-type (whole-value-type ptn)
           info (get-schema-info schema)
           check (fn [x s trimmed?]
                   (if (and s (core-pattern? x))
                     (check-pattern! x s core-pattern? opaque trimmed?)
                     x))]
       (when-not (accepts? info value-type)
         (throw (ex-info (str
                           "Schema violation: pattern "
                           ptn-type
                           " vs schema "
                           (:type info)
                           (when (= [:map :seq] [ptn-type (:type info)])
                             " (the schema declares a list, no lookup by key)"))
                         {:pattern-type ptn-type
                          :schema-type (:type info)
                          :schema schema})))
       ;; a keyword reads a key of a map this schema does not declare
       (when (and (= :sub ptn-type)
                  (not= :any (:type info))
                  (not (fn? (last ptn))))
         (throw (ex-info (str "(? :sub "
                              (pr-str (last ptn))
                              ") needs a function under a schema")
                         {:value (last ptn) :schema schema})))
       (let [{:keys [child-schema positional?] :as narrowed} (narrow info
                                                                     ptn-type)
             var-len (when (and positional? (= :seq ptn-type))
                       (first-var-length ptn core-pattern?))
             test? (and (not= :any (:type info))
                        (or (#{:pred :sub} ptn-type)
                            (not= ptn-type value-type)))
             trim
               (when-not trimmed?
                 (cond
                   test? (list '?
                               :update
                               #(read-declared % schema opaque {:read? true}))
                   (or var-len (and (:resolve info) (#{:map :seq} ptn-type)))
                     (let [opts (cond-> (reads ptn core-pattern?)
                                  (= :map ptn-type)
                                    (update :named
                                            #(into {}
                                                   (map
                                                     (fn [[k below]]
                                                       [k
                                                        (when (by-value? info k)
                                                          below)]))
                                                   %)))]
                       (list '? :update #(read-declared % schema opaque opts)))
                   (and (#{:map :seq} ptn-type) (not= :any (:type info)))
                     (list '?
                           :update
                           #(trim-other-kind % ptn-type schema opaque))))
             steps (fn [ptns]
                     (first (reduce (fn [[checked trimmed?] x]
                                      [(conj checked (check x schema trimmed?))
                                       (or trimmed?
                                           (passes-trimmed? x core-pattern?))])
                              [[] trimmed?]
                              ptns)))
             tail (when var-len
                    (union-of (take-while some?
                                          (map child-schema
                                            (iterate inc var-len)))))
             checked
               (case ptn-type
                 :map (into
                        []
                        (mapcat
                          (fn [[k child]]
                            (when-let [why (or (key-problem narrowed k)
                                               (guess-problem narrowed k))]
                              (throw
                                (if-let [[_ detail] (when (map? why)
                                                      (find why ::undeclared))]
                                  (ex-info (cond-> (str (with-key "Key" k)
                                                        " not in schema")
                                             detail (str ": " (pr-str detail)))
                                           {:key k ::undeclared true})
                                  (ex-info (str (with-key "Invalid key" k)
                                                ": "
                                                (pr-str why))
                                           {:key k :error why}))))
                            [k
                             (check child
                                    (when child-schema (child-schema k))
                                    false)]))
                        (partition 2 (drop 2 ptn)))
                 :seq (into []
                            (map-indexed
                              (fn [i child]
                                (let [s (if (and var-len (>= i var-len))
                                          tail
                                          (when child-schema (child-schema i)))]
                                  (when (and child-schema
                                             (nil? s)
                                             (core-pattern? child)
                                             (= :one (second child)))
                                    (throw (ex-info (str "Position "
                                                         i
                                                         " not in schema")
                                                    {:position i
                                                     :schema schema
                                                     ::undeclared true})))
                                  (check child s false))))
                            (drop 2 ptn))
                 :val (drop 2 ptn)
                 :-> (steps (drop 2 ptn))
                 ;; Other pattern types meet the same value
                 (mapv #(check % schema trimmed?) (drop 2 ptn)))
             checked-ptn (mark-var (with-meta (apply list '? ptn-type checked)
                                     (meta ptn))
                                   schema)]
         (if trim (list '? :-> trim checked-ptn) checked-ptn))))))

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

(defn- look-up-declared
  "The value of key `k` in `source`, trimmed by `(trim value schema)`, or
   `not-found` when `source` has none or `schema` does not declare `k`.
   `(data)`, the content of `source`, is called only when the schema of `k`
   depends on it."
  {:examples
     {[{:a 1 :pw 2} {:a :number} (constantly {}) filter-by-schema :a :none] 1
      [{:a 1 :pw 2} {:a :number} (constantly {}) filter-by-schema :pw :none]
        :none
      [{} {:a :number} (constantly {}) filter-by-schema :a :none] :none
      [{:a {:b 1 :pw 2}} {:a {:b :number}} (constantly {}) filter-by-schema :a
       nil]
        {:b 1}}}
  [source schema data trim k not-found]
  (let [info (get-schema-info schema)
        child (declared-child (if (by-value? info k) (info-of info (data)) info)
                              k)
        v (if child (get source k ::none) ::none)]
    (if (= ::none v) not-found (trim v child))))

(defn ^:no-doc seal-source
  "What stands for `source`, an object that lists its items and is no Clojure
   collection, in a result under `schema`, as the `:source` of
   `filter-by-schema`: a view that lists and looks up only what `schema`
   declares, at any depth, as the trim of a map or seq of the same content
   would. It reads `source` when it is read itself. Nil when `schema` declares
   no map or seq, and `source` itself when `schema` hides nothing."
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
  [source schema]
  (case (source-trim schema)
    :whole source
    :drop nil
    :declared (let [data #(source-data (seq source))
                    trim #(filter-by-schema %1 %2 nil {:source seal-source})]
                (->DeclaredSource
                  #(trim (data) schema)
                  (fn [k not-found]
                    (look-up-declared source schema data trim k not-found))))))
