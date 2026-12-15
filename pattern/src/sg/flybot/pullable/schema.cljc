(ns sg.flybot.pullable.schema
  "Schema validation and filtering for pullable patterns.

   This namespace provides:
   - Schema registry for type inference rules
   - Pattern-schema validation (pre-compilation)
   - Value filtering based on schema structure

   Schema rules are functions: (schema) -> {:type :child-schema :valid-keys :key-error} | nil
   Return nil to indicate the rule doesn't apply to this schema.")

;;=============================================================================
;; Schema Registry
;;=============================================================================

(defonce ^:private schema-rules (atom []))

(defn register-schema-rule!
  "Register a rule for schema type inference.
   Rule: (schema) -> {:type t, :child-schema fn, :valid-keys set, :key-error fn,
                      :positional? bool} | nil
   `:type` :map, :seq or :any. Any other type is a leaf, which holds no keys
   or elements.
   `:key-error` (fn [k]) -> why `k` is invalid, or nil.
   `:positional?` true when `:child-schema` takes an element's position, as in
   a tuple. `:child-schema` then returns nil past the last position.
   Return nil if rule doesn't apply. Rules tried in reverse order."
  [rule]
  (swap! schema-rules conj rule))

(defn get-schema-info
  "Get type info from a schema using registered rules.
   Returns {:type keyword, :child-schema fn-or-nil, :valid-keys set-or-nil,
            :key-error fn-or-nil}. A schema no rule knows is the leaf :unknown."
  [schema]
  (or (some #(% schema) (reverse @schema-rules))
      {:type :unknown}))

(defn ^:no-doc infer-schema-type
  "Infer the type keyword from a schema value."
  [schema]
  (:type (get-schema-info schema)))

;;=============================================================================
;; Unions
;;=============================================================================

(defn- kind
  "The kind of value `info` describes: :map, :seq or :leaf."
  [{:keys [type]}]
  (if (#{:map :seq} type) type :leaf))

(defn ^:no-doc union-of
  "A schema for a value one of `schemas` describes, or nil when there is none."
  [schemas]
  (case (count schemas)
    0 nil
    1 (first schemas)
    (into [:or] schemas)))

(defn- key-problem
  "Why map or seq `info` refuses key `k`, or nil."
  [{:keys [valid-keys key-error]} k]
  (or (when key-error (key-error k))
      (when (and valid-keys (not (valid-keys k))) "not in schema")))

(defn- elements
  "The schemas of the elements seq `info` describes."
  [{:keys [child-schema positional?]}]
  (cond
    positional? (take-while some? (map child-schema (range)))
    child-schema [(child-schema 0)]
    :else [:any]))

(defn- merge-infos
  "One info for alternatives of one kind: a key or element passes if one of
   them declares it, under the union of their schemas."
  [infos]
  (if (= 1 (count infos))
    (first infos)
    (let [key-error (when (some :key-error infos)
                      (fn [k] (when (every? #(key-problem % k) infos)
                                (some #(key-problem % k) infos))))]
      (case (kind (first infos))
        :map {:type :map
              :valid-keys (when (every? :valid-keys infos) (reduce into #{} (map :valid-keys infos)))
              :key-error key-error
              :child-schema (fn [k] (union-of (keep #(when-not (key-problem % k)
                                                        (if-let [cs (:child-schema %)] (cs k) :any))
                                                     infos)))}
        :seq (if (every? :positional? infos)
               {:type :seq
                :positional? true
                :child-schema (fn [i] (union-of (keep #((:child-schema %) i) infos)))}
               {:type :seq
                :indexed-lookup? (some :indexed-lookup? infos)
                :key-error key-error
                :child-schema (constantly (union-of (distinct (mapcat elements infos))))})
        :leaf {:type (let [ts (set (map :type infos))] (if (= 1 (count ts)) (first ts) :leaf))}))))

(defn ^:no-doc union-info
  "Info for a value one of `schemas` describes. Alternatives of one kind
   merge; alternatives of several kinds stay apart under :parts, by kind."
  [schemas]
  (let [infos (mapcat #(let [info (get-schema-info %)]
                         (if (= :union (:type info)) (vals (:parts info)) [info]))
                      schemas)
        parts (into {} (map (fn [[k infos]] [k (merge-infos infos)])) (group-by kind infos))]
    (cond
      (some #(= :any (:type %)) infos) {:type :any}
      (= 1 (count parts)) (val (first parts))
      :else {:type :union :parts parts})))

(defn- narrow
  "The info of the part of union `info` that a pattern or value of `ptn-type`
   (:map or :seq) meets, or `info` when it is no union."
  [info ptn-type]
  (if (= :union (:type info))
    (let [{:keys [parts]} info]
      (if (and (= :map ptn-type) (not (:map parts)) (:indexed-lookup? (:seq parts)))
        (:seq parts)
        (get parts ptn-type)))
    info))

;;=============================================================================
;; Schema Filtering
;;=============================================================================

(defn ^:no-doc filter-by-schema
  "Trim `value` to what `schema` declares: a map to its declared keys, a seq
   or set element by element, each under its own schema. A map under a seq
   schema with :ilookup holds elements by lookup key. Drops a collection
   `schema` declares no map or seq for. `:any`, and a map or seq schema that
   declares no keys or elements, keep it whole."
  [value schema]
  (if-not (coll? value)
    value
    (let [{:keys [type valid-keys key-error child-schema indexed-lookup?] :as info}
          (narrow (get-schema-info schema) (if (map? value) :map :seq))]
      (cond
        (= type :any) value

        (and (map? value) (or (= type :map) indexed-lookup?))
        (if (or valid-keys key-error child-schema)
          (reduce-kv (fn [acc k v]
                       (cond-> acc
                         (not (key-problem info k))
                         (assoc k (cond-> v child-schema
                                          (filter-by-schema (child-schema (if (= :seq type) 0 k)))))))
                     {} value)
          value)

        (and (or (sequential? value) (set? value)) (= type :seq))
        (if child-schema
          (let [trim (fn [i v] (some->> (child-schema i) (filter-by-schema v)))]
            (cond
              (vector? value) (into [] (map-indexed trim) value)
              (set? value) (into #{} (map #(trim 0 %)) value)
              :else (map-indexed trim value)))
          value)))))

(defn ^:no-doc filter-vars-by-schema
  "Filter each var in vars by its schema in var-schemas."
  [vars var-schemas]
  (reduce-kv (fn [vs sym s]
               (cond-> vs (contains? vs sym) (update sym filter-by-schema s)))
             vars
             var-schemas))

(defn ^:no-doc wrap-with-schema-filter
  "Wrap matcher to filter :val by schema, and each var by its schema in
   var-schemas, which it records as ::var-schemas on the result's metadata.
   A failure loses its :value, the data where the match failed.
   failure? checks for MatchFailure."
  [matcher schema var-schemas failure?]
  (fn [mr]
    (let [result (matcher mr)]
      (if (failure? result)
        (assoc result :value nil)
        (-> result
            (update :val filter-by-schema schema)
            (update :vars filter-vars-by-schema var-schemas)
            (vary-meta assoc ::var-schemas var-schemas))))))

;;=============================================================================
;; Schema Validation
;;=============================================================================

(def ^:private subseq-pattern-types
  "Internal pattern types for sequence matching - always valid"
  #{:one :repeat :optional :term :subseq})

(defn- accepts?
  "Whether a pattern of `ptn-type` may meet a value `info` describes."
  [{:keys [type indexed-lookup? parts]} ptn-type]
  (or (subseq-pattern-types ptn-type)
      (case type
        :any true
        :map (#{:map :var :any} ptn-type)
        ;; :map allowed on :seq only if schema has :ilookup annotation
        :seq (or (#{:seq :var :any} ptn-type)
                 (and (= ptn-type :map) indexed-lookup?))
        :union (some #(accepts? % ptn-type) (vals parts))
        (#{:var :val :pred :any :regex :-> :sub} ptn-type))))

(defn- var-schema
  "{sym schema} for the variable a core pattern binds, or {}. A :repeat binds
   a run of elements, so its variable gets a seq of `schema`. Skips :filter
   and :first: a schema that declares keys refuses them."
  [ptn schema]
  (case (second ptn)
    :var {(nth ptn 2) schema}
    :repeat (if-let [sym (second (drop-while #(not= :as %) (drop 3 ptn)))]
              {sym [schema]}
              {})
    {}))

(defn- first-var-length
  "Index of the first element of seq pattern `ptn` that can match other than
   one element, or nil."
  [ptn core-pattern?]
  (first (keep-indexed (fn [i x] (when-not (and (core-pattern? x) (#{:one :term} (second x))) i))
                       (drop 2 ptn))))

(defn ^:no-doc check-pattern!
  "Validate pattern against schema. Throws on violation.
   Returns [ptn var-schemas], var-schemas being {sym schema}: the schema of
   the value each variable binds. In ptn, a seq pattern with a variable-length
   element against a positional schema trims its value before matching, as
   only then is an element's position known. From that element on, each
   element meets the union of the positions it may hold.
   core-pattern? checks if x is a (? :type ...) pattern."
  [ptn schema core-pattern?]
  (if-not (and schema (core-pattern? ptn))
    [ptn {}]
    (let [ptn-type (second ptn)
          info (get-schema-info schema)
          check (fn [x s]
                  (if (and s (core-pattern? x))
                    (check-pattern! x s core-pattern?)
                    [x {}]))]
      (when-not (accepts? info ptn-type)
        (throw (ex-info (str "Schema violation: pattern :" ptn-type " vs schema :" (:type info)
                             (case [ptn-type (:type info)]
                               [:map :seq] " (add :ilookup to schema for indexed lookup)"
                               ([:map :unknown] [:seq :unknown])
                               " (no schema rule knows it: for Malli, require sg.flybot.pullable.malli and pass m/schema)"
                               nil))
                        {:pattern-type ptn-type :schema-type (:type info) :schema schema})))
      (let [{:keys [type child-schema valid-keys key-error positional?]} (narrow info ptn-type)
            var-len (when (and positional? (= :seq ptn-type))
                      (first-var-length ptn core-pattern?))
            tail (when var-len
                   (union-of (take-while some? (map child-schema (iterate inc var-len)))))
            checked
            (case ptn-type
              :map
              (into []
                    (mapcat
                     (fn [[k child]]
                       (when-let [err (and key-error (key-error k))]
                         (throw (ex-info (str "Invalid key " (pr-str k) ": " (pr-str err))
                                         {:key k :error err})))
                       (when (and valid-keys (not (valid-keys k)))
                         (throw (ex-info (str "Key " (pr-str k) " not in schema")
                                         {:key k :valid-keys valid-keys})))
                       ;; On a :seq schema with :ilookup, a key looks up an element
                       [[k {}] (check child (when child-schema (child-schema (if (= :seq type) 0 k))))]))
                    (partition 2 (drop 2 ptn)))
              :seq
              (into []
                    (map-indexed
                     (fn [i child]
                       (let [s (if (and var-len (>= i var-len)) tail (when child-schema (child-schema i)))]
                         (when (and child-schema (nil? s) (core-pattern? child) (= :one (second child)))
                           (throw (ex-info (str "Position " i " not in schema")
                                           {:position i :schema schema})))
                         (check child s))))
                    (drop 2 ptn))
              ;; Other pattern types
              (mapv #(check % schema) (drop 2 ptn)))
            checked-ptn (with-meta (apply list '? ptn-type (map first checked)) (meta ptn))]
        [(if var-len
           (list '? :-> (list '? :update #(filter-by-schema % schema)) checked-ptn)
           checked-ptn)
         (apply merge (var-schema ptn schema) (map second checked))]))))

;;=============================================================================
;; Built-in Schema Rules
;;=============================================================================

(defn ^:no-doc infer-value-type
  "Infer schema type from a runtime value."
  [v]
  (cond (map? v) :map, (sequential? v) :seq, (string? v) :string
        (keyword? v) :keyword, (symbol? v) :symbol, (number? v) :number
        (boolean? v) :boolean, :else :leaf))

;; Type keyword: :string, :number, :map, :seq, etc.
(register-schema-rule!
 #(when (keyword? %) {:type %}))

;; Record map: {:field1 type1 ...}
(register-schema-rule!
 #(when (map? %)
    {:type :map
     :child-schema (partial get %)
     :valid-keys (set (keys %))}))

;; Enum (set): #{:a :b :c}
(register-schema-rule!
 #(when (set? %)
    (let [types (set (map infer-value-type %))]
      {:type (if (= 1 (count types)) (first types) :leaf)})))

;; Homogeneous seq: [element-type]
(register-schema-rule!
 #(when (and (vector? %) (= 1 (count %)))
    {:type :seq :child-schema (constantly (first %))}))

;; [:= value], [:map-of key-type val-type], [:or schema ...], [:optional schema],
;; [:tuple schema ...]
(register-schema-rule!
 (fn [s]
   (when (vector? s)
     (let [[tag & args] s
           n (count args)]
       (case tag
         := (when (= 1 n) {:type (infer-value-type (first args))})
         :map-of (when (= 2 n) {:type :map :child-schema (constantly (second args))})
         :or (union-info args)
         :optional (when (= 1 n) (get-schema-info (first args)))
         :tuple {:type :seq :positional? true :child-schema #(get (vec args) %)}
         nil)))))
