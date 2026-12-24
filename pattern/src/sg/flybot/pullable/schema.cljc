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
                      :positional? bool, :resolve fn} | nil
   `:type` :map, :seq or :any. Any other type is a leaf, which holds no keys
   or elements.
   `:key-error` (fn [k]) -> nil when `k` is valid. {::undeclared why} when
   the schema does not declare `k`, `why` naming what it lacks, or nil.
   Else why `k` is invalid.
   `:positional?` true when `:child-schema` takes an element's position, as in
   a tuple. `:child-schema` then returns nil past the last position.
   `:resolve` (fn [value]) -> the info that describes `value`, for a union
   that tells its alternatives apart, see `tagged-info`.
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

^:rct/test
(comment
  ;; a schema no rule knows
  (get-schema-info 42) ;=> {:type :unknown}
  )

(defn- info-of
  "The info `schema` gives for `value`."
  [schema value]
  (let [{:keys [resolve] :as info} (get-schema-info schema)]
    (if resolve (resolve value) info)))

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

^:rct/test
(comment
  (map #(kind {:type %}) [:map :seq :string]) ;=> [:map :seq :leaf]
  )

(defn ^:no-doc union-of
  "A schema for a value one of `schemas` describes, or nil when there is none."
  [schemas]
  (case (count schemas)
    0 nil
    1 (first schemas)
    (into [:or] schemas)))

^:rct/test
(comment
  (map union-of [[] [:a] [:a :b]]) ;=> [nil :a [:or :a :b]]
  )

(defn- key-problem
  "Why map or seq `info` refuses key `k`, as `:key-error` says, or nil."
  [{:keys [valid-keys key-error]} k]
  (or (when key-error (key-error k))
      (when (and valid-keys (not (valid-keys k))) {::undeclared nil})))

^:rct/test
(comment
  (map #(key-problem {:valid-keys #{:a :x} :key-error (fn [k] (when (= :x k) "bad"))} %) [:x :b :a])
  ;=> ["bad" {::undeclared nil} nil]
  )

(defn- with-key
  "`what` followed by key `k` when it is a name or a number. Another key, such
   as a lookup key, holds data, which may be long or secret."
  [what k]
  (cond-> what (or (ident? k) (number? k)) (str " " (pr-str k))))

^:rct/test
(comment
  (map #(with-key "Key" %) [:a 1 {:pw "s"} "s"]) ;=> ["Key :a" "Key 1" "Key" "Key"]
  )

(defn- elements
  "The schemas of the elements seq `info` describes."
  [{:keys [child-schema positional?]}]
  (cond
    positional? (take-while some? (map child-schema (range)))
    child-schema [(child-schema 0)]
    :else [:any]))

^:rct/test
(comment
  ;; each position of a tuple, the element of a seq, or anything
  (map elements [{:positional? true :child-schema #(get [:a :b] %)} {:child-schema (constantly :c)} {}])
  ;=> [[:a :b] [:c] [:any]]
  )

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

^:rct/test
(comment
  ;; maps: the keys one alternative declares, under the union of their schemas
  (let [m (merge-infos (map get-schema-info [{:a :number} {:a :string :b :number}]))]
    [(:valid-keys m) ((:child-schema m) :a)])
  ;=> [#{:a :b} [:or :number :string]]

  ;; an open alternative accepts every key, under :any
  (let [m (merge-infos (map get-schema-info [{:a :number} :map]))]
    [(:valid-keys m) ((:child-schema m) :z)])
  ;=> [nil :any]

  ;; a key error refuses a key only when every alternative refuses it
  (let [m (merge-infos [{:type :map :key-error #(when-not (keyword? %) "keyword")}
                        {:type :map :valid-keys #{"s"}}])]
    (map (:key-error m) [:k "s" 1]))
  ;=> [nil nil "keyword"]

  ;; tuples merge position by position, a tuple and a seq element by element
  (let [t (merge-infos (map get-schema-info [[:tuple :a] [:tuple :b :c]]))
        s (merge-infos (map get-schema-info [[:tuple :a] [:b]]))]
    [(map (:child-schema t) [0 1 2]) ((:child-schema s) 5)])
  ;=> [[[:or :a :b] :c nil] [:or :a :b]]

  ;; leaves of one type keep it
  (map #(merge-infos (map get-schema-info %)) [[:string :string] [:string :number]])
  ;=> [{:type :string} {:type :leaf}]
  )

(defn- union-of-infos
  "One info for alternatives. Those of one kind merge; those of several kinds
   stay apart under :parts, by kind."
  [infos]
  (let [infos (mapcat #(if (= :union (:type %)) (vals (:parts %)) [%]) infos)
        parts (into {} (map (fn [[k infos]] [k (merge-infos infos)])) (group-by kind infos))]
    (cond
      (some #(= :any (:type %)) infos) {:type :any}
      (= 1 (count parts)) (val (first parts))
      :else {:type :union :parts parts})))

(defn ^:no-doc union-info
  "Info for a value one of `schemas` describes, see `union-of-infos`."
  [schemas]
  (let [infos (map get-schema-info schemas)]
    (cond-> (union-of-infos infos)
      (some :resolve infos)
      (assoc :resolve (fn [v]
                        (let [infos (map #(info-of % v) schemas)]
                          (assoc (union-of-infos infos) :branches (into {} (map :branches) infos))))))))

^:rct/test
(comment
  ;; alternatives of one kind merge
  (union-info [{:a :number} {:b :number}]) ;=>> {:type :map :valid-keys #{:a :b}}

  ;; several kinds stay apart, nested unions flatten
  (union-info [[:or :string :number] {:a :number}])
  ;=>> {:type :union :parts {:leaf {:type :leaf} :map {:type :map}}}

  ;; an :any alternative accepts everything
  (union-info [:any {:a :number}]) ;=> {:type :any}
  )

(defn ^:no-doc tagged-info
  "Info for union `schema` of `schemas`, where `(pick value)` gives the one
   that describes `value`, or nil. A trimmed map holds the one picked for it
   as metadata: `pick` may read a key that the trim drops."
  [schema schemas pick]
  (assoc (union-info schemas)
         :resolve (fn [v]
                    (if-let [s (or (get-in (meta v) [::branches schema]) (pick v))]
                      (update (info-of s v) :branches assoc schema s)
                      {:type :map :valid-keys #{}}))))

^:rct/test
(comment
  ;; a pattern may name a key of any alternative, a value has those of its own
  (let [{:keys [valid-keys resolve]} (tagged-info :s [{:a :any} {:b :any}] #(when (:a %) {:a :any}))]
    [valid-keys (map (comp :valid-keys resolve) [{:a 1} {} (with-meta {} {::branches {:s {:b :any}}})])])
  ;=> [#{:a :b} [#{:a} #{} #{:b}]]
  )

(defn ^:no-doc narrow
  "The info of the part of union `info` that a pattern or value of `ptn-type`
   (:map or :seq) meets, or `info` when it is no union."
  [info ptn-type]
  (if (= :union (:type info))
    (let [{:keys [parts]} info]
      (if (and (= :map ptn-type) (not (:map parts)) (:indexed-lookup? (:seq parts)))
        (:seq parts)
        (get parts ptn-type)))
    info))

^:rct/test
(comment
  ;; a union narrows to the part a map or seq meets, nil when there is none
  (let [u (union-info [:string {:a :number}])]
    [(:type (narrow u :map)) (narrow u :seq)])
  ;=> [:map nil]

  ;; a map meets a seq part with :ilookup
  (narrow {:type :union :parts {:seq {:type :seq :indexed-lookup? true}}} :map)
  ;=> {:type :seq :indexed-lookup? true}
  (narrow {:type :map} :seq) ;=> {:type :map}
  )

;;=============================================================================
;; Schema Filtering
;;=============================================================================

(defn- lookup-only?
  "Whether `v` gives values by key and does not list its keys."
  [v]
  (and #?(:cljs (satisfies? ILookup v) :default (instance? clojure.lang.ILookup v))
       (not (seqable? v))))

(defn ^:no-doc filter-by-schema
  "Trim `value` to what `schema` declares: a map to its declared keys, a seq
   or set element by element, each under its own schema. A map under a seq
   schema with :ilookup holds elements by lookup key. Drops a collection
   `schema` declares no map or seq for. `:any`, and a map or seq schema that
   declares no keys or elements, keep it whole. A trim before a match takes
   `opaque`: it keeps a value `(opaque v)` flags, and reads the declared keys
   of an ILookup into a map."
  ([value schema] (filter-by-schema value schema nil))
  ([value schema opaque]
   (let [lookup? (and opaque (lookup-only? value))]
     (if (or (not (or lookup? (coll? value)))
             (and opaque (opaque value)))
       value
       (let [resolved (info-of schema value)
             {:keys [type valid-keys key-error child-schema indexed-lookup?] :as info}
             (narrow resolved (if (or lookup? (map? value)) :map :seq))
             value (if (and lookup? (= :map type) valid-keys)
                     (into {} (keep #(let [v (get value % ::none)] (when (not= ::none v) [% v]))) valid-keys)
                     value)]
         (cond
           (or (= type :any) (and (lookup-only? value) (#{:map :seq} type))) value

           (and (map? value) (or (= type :map) indexed-lookup?))
           (cond-> (if (or valid-keys key-error child-schema)
                     (reduce-kv (fn [acc k v]
                                  (cond-> acc
                                    (not (key-problem info k))
                                    (assoc k (cond-> v child-schema
                                                     (filter-by-schema (child-schema (if (= :seq type) 0 k)) opaque)))))
                                {} value)
                     value)
             (seq (:branches resolved)) (vary-meta assoc ::branches (:branches resolved)))

           (and (or (sequential? value) (set? value)) (= type :seq))
           (if child-schema
             (let [trim (fn [i v] (when-let [s (child-schema i)] (filter-by-schema v s opaque)))]
               (cond
                 (vector? value) (into [] (map-indexed trim) value)
                 (set? value) (into #{} (map #(trim 0 %)) value)
                 :else (map-indexed trim value)))
             value)))))))

^:rct/test
(comment
  ;; a map keeps its declared keys, each trimmed under its own schema
  (filter-by-schema {:a {:b 1 :z 0} "s" 1} {:a {:b :number}}) ;=> {:a {:b 1}}

  ;; a seq or set element by element
  (map #(filter-by-schema % [{:a :number}]) [[{:a 1 :z 0}] #{{:a 1 :z 0}} (list {:a 1 :z 0})])
  ;=> [[{:a 1}] #{{:a 1}} [{:a 1}]]

  ;; a vector stays a vector, another seq becomes a lazy seq
  (map (comp vector? #(filter-by-schema % [:number])) [[1] '(1)]) ;=> [true false]

  ;; a position past the end of a tuple is dropped
  (filter-by-schema [1 2 3] [:tuple :number :number]) ;=> [1 2 nil]

  ;; :any, and a map or seq schema that declares nothing, keep the value whole
  (map filter-by-schema [{:z 0} {:z 0} [{:z 0}]] [:any :map :seq]) ;=> [{:z 0} {:z 0} [{:z 0}]]

  ;; a collection the schema declares no map or seq for is dropped, other values pass
  (map filter-by-schema [[1] {:a 1} 5] [{:a :number} :string {:a :number}]) ;=> [nil nil 5]

  ;; a union trims by the alternatives of the value's kind
  (filter-by-schema {:a 1 :z 0} [:or :string {:a :number}]) ;=> {:a 1}

  ;; before a match, it keeps an opaque value and reads the keys of an ILookup
  (filter-by-schema {:a :e :b {:c 1} :z :e} {:a {:c :any} :b :number} #{:e {:c 1}}) ;=> {:a :e :b {:c 1}}
  (let [m {:a 1 :z 0}
        lookup (reify clojure.lang.ILookup
                 (valAt [_ k] (get m k))
                 (valAt [_ k nf] (get m k nf)))]
    [(filter-by-schema lookup {:a :number :b :number} #{})
     (map #(identical? lookup (filter-by-schema lookup % #{})) [:map :any :string])])
  ;=> [{:a 1} [true true false]]
  )

(defn ^:no-doc filter-vars-by-schema
  "Filter each var in vars by its schema in var-schemas."
  [vars var-schemas]
  (reduce-kv (fn [vs sym s]
               (cond-> vs (contains? vs sym) (update sym filter-by-schema s)))
             vars
             var-schemas))

^:rct/test
(comment
  (filter-vars-by-schema '{a {:x 1 :z 0}} '{a {:x :number} b :string}) ;=> '{a {:x 1}}
  )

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

^:rct/test
(comment
  ;; equal in what both schemas declare, not equal there, and no schema
  (let [x (with-meta 'x {::schema {:n :number}})
        y (with-meta 'x {::schema {:n :number :age :number}})]
    [(same-declared? [x {:n 1 :pw 1}] [y {:n 1 :age 9 :pw 2}])
     (same-declared? [x {:n 1}] [y {:n 2}])
     (same-declared? '[x {:n 1}] '[x {:n 1 :pw 2}])])
  ;=> [true false false]
  )

(defn ^:no-doc wrap-with-schema-filter
  "Wrap matcher to filter :val by schema, and each var by the schema
   `check-pattern!` marked its symbol with. Records those schemas as
   ::var-schemas on the result's metadata. A failure loses its :value, the
   data where the match failed, unless it is an :opaque failure: then its
   :value is the value :opaque flagged. failure? checks for MatchFailure."
  [matcher schema failure?]
  (fn [mr]
    (let [result (matcher mr)]
      (if (failure? result)
        (cond-> result (not= :opaque (:matcher-type result)) (assoc :value nil))
        (let [schemas (var-schemas (keys (:vars result)))]
          (-> result
              (update :val filter-by-schema schema)
              (update :vars filter-vars-by-schema schemas)
              (vary-meta assoc ::var-schemas schemas)))))))

^:rct/test
(comment
  ;; trims :val and each var, and records the var schemas
  (let [x (with-meta 'x {::schema {:a :number}})
        r ((wrap-with-schema-filter (constantly {:val {:a 1 :z 0} :vars {x {:a 1 :z 0}}})
                                    {:a :number} :reason)
           nil)]
    [r (::var-schemas (meta r))])
  ;=> '[{:val {:a 1} :vars {x {:a 1}}} {x {:a :number}}]

  ;; a failure loses its :value
  ((wrap-with-schema-filter (constantly {:reason "r" :value {:z 0}}) :any :reason) nil)
  ;=> {:reason "r" :value nil}

  ;; an :opaque failure keeps the value :opaque flagged
  ((wrap-with-schema-filter (constantly {:reason "r" :matcher-type :opaque :value :e}) :any :reason) nil)
  ;=> {:reason "r" :matcher-type :opaque :value :e}
  )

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
      (#{:or :not :case} ptn-type)
      (case type
        :any true
        :map (#{:map :var :any} ptn-type)
        ;; :map allowed on :seq only if schema has :ilookup annotation
        :seq (or (#{:seq :var :any} ptn-type)
                 (and (= ptn-type :map) indexed-lookup?))
        :union (some #(accepts? % ptn-type) (vals parts))
        (#{:var :val :pred :any :regex :-> :sub} ptn-type))))

^:rct/test
(comment
  ;; what each kind of schema accepts
  (map (fn [[t info]] (boolean (accepts? info t)))
       [[:one {:type :string}] [:seq {:type :any}] [:map {:type :map}] [:seq {:type :seq}]
        [:map {:type :seq :indexed-lookup? true}] [:map {:type :union :parts {:map {:type :map}}}]
        [:var {:type :string}] [:or {:type :map}]])
  ;=> [true true true true true true true true]

  ;; and what it refuses
  (map (fn [[t info]] (boolean (accepts? info t)))
       [[:seq {:type :map}] [:map {:type :seq}] [:seq {:type :union :parts {:map {:type :map}}}]
        [:map {:type :string}]])
  ;=> [false false false false]
  )

(defn- mark-var
  "Core pattern `ptn` with the symbol of the variable it binds marked with
   `schema`, as ::schema metadata. A :repeat binds a run of elements, so its
   symbol gets a seq of `schema`. Skips :filter and :first: a schema that
   declares keys refuses them."
  [ptn schema]
  (let [v (vec ptn)
        [i s] (case (second ptn)
                :var    [2 schema]
                :repeat [(some #(when (= :as (v %)) (inc %)) (range 3 (count v))) [schema]]
                nil)]
    (if (symbol? (get v i))
      (with-meta (apply list (update v i vary-meta assoc ::schema s)) (meta ptn))
      ptn)))

^:rct/test
(comment
  (map #(var-schemas (mark-var % :s))
       '[(? :var x (? :any)) (? :repeat (? :any) :min 0 :as xs) (? :repeat (? :any) :min 0) (? :map)])
  ;=> '[{x :s} {xs [:s]} {} {}]
  )

(defn- first-var-length
  "Index of the first element of seq pattern `ptn` that can match other than
   one element, or nil."
  [ptn core-pattern?]
  (first (keep-indexed (fn [i x] (when-not (and (core-pattern? x) (#{:one :term} (second x))) i))
                       (drop 2 ptn))))

^:rct/test
(comment
  [(first-var-length '(? :seq (? :one a) (? :repeat b) (? :term)) seq?)
   (first-var-length '(? :seq (? :one a) (? :term)) seq?)]
  ;=> [1 nil]
  )

(defn- in-sequence?
  "Whether core pattern `ptn` matches elements of a seq, and not one value."
  [[_ ptn-type step]]
  (if (= :-> ptn-type)
    (and (seq? step) (in-sequence? step))
    (contains? subseq-pattern-types ptn-type)))

^:rct/test
(comment
  (map in-sequence? '[(? :one (? :any)) (? :any) (? :-> (? :one (? :any)) f) (? :->)]) ;=> [true false true false]
  )

(defn- whole-value-type
  "How core pattern `ptn` meets a value: as its type, or as :map or :seq when
   it compares the value with a map or another collection."
  [[_ ptn-type arg]]
  (cond
    (not (and (= :val ptn-type) (coll? arg))) ptn-type
    (map? arg) :map
    :else :seq))

^:rct/test
(comment
  (map whole-value-type '[(? :any) (? :val 1) (? :val {:a 1}) (? :val #{1})]) ;=> [:any :val :map :seq]
  )

(defn ^:no-doc check-pattern!
  "Validate pattern against schema. Throws on violation.
   Returns the pattern, the symbol of each variable marked with the schema of
   the value it binds (see `mark-var`). In it, these patterns trim their value
   before matching, so they see only what the schema declares:
   - a seq pattern with a variable-length element against a positional
     schema. From that element on, each element meets the union of the
     positions it may hold.
   - a map or seq pattern against a union that picks its alternative.
   - one that compares a collection or calls a function on its value, and a
     chain. The steps of a chain do not trim again: each meets what the one
     before returned.
   core-pattern? checks if x is a (? :type ...) pattern, and opaque flags the
   values that trim keeps."
  ([ptn schema core-pattern?]
   (check-pattern! ptn schema core-pattern? (constantly false)))
  ([ptn schema core-pattern? opaque]
   (check-pattern! ptn schema core-pattern? opaque false))
  ([ptn schema core-pattern? opaque trimmed?]
   (if-not (and schema (core-pattern? ptn))
     ptn
     (let [ptn-type (second ptn)
           value-type (whole-value-type ptn)
           info (get-schema-info schema)
           check (fn [x s trimmed?]
                   (if (and s (core-pattern? x))
                     (check-pattern! x s core-pattern? opaque trimmed?)
                     x))]
       (when-not (accepts? info value-type)
         (throw (ex-info (str "Schema violation: pattern " ptn-type " vs schema " (:type info)
                              (case [ptn-type (:type info)]
                                [:map :seq] " (add :ilookup to schema for indexed lookup)"
                                ([:map :unknown] [:seq :unknown])
                                " (no schema rule knows it: for Malli, require sg.flybot.pullable.malli and pass m/schema)"
                                nil))
                         {:pattern-type ptn-type :schema-type (:type info) :schema schema})))
       ;; its next steps meet a place in the seq, which no schema describes
       (when (and (= :-> ptn-type) (in-sequence? ptn))
         (throw (ex-info "Under a schema, a chain cannot start with a matcher of seq elements"
                         {:value ptn :schema schema})))
       ;; a keyword reads a key of a map this schema does not declare
       (when (and (= :sub ptn-type) (not= :any (:type info)) (not (fn? (last ptn))))
         (throw (ex-info (str "(? :sub " (pr-str (last ptn)) ") needs a function under a schema")
                         {:value (last ptn) :schema schema})))
       (let [{:keys [type child-schema positional?] :as narrowed} (narrow info ptn-type)
             var-len (when (and positional? (= :seq ptn-type))
                       (first-var-length ptn core-pattern?))
             trim? (and (not trimmed?)
                        (or var-len
                            (and (:resolve info) (#{:map :seq} ptn-type))
                            (and (not= :any (:type info))
                                 (or (#{:pred :sub :update :->} ptn-type) (not= ptn-type value-type)))))
             tail (when var-len
                    (union-of (take-while some? (map child-schema (iterate inc var-len)))))
             checked
             (case ptn-type
               :map
               (into []
                     (mapcat
                      (fn [[k child]]
                        (when-let [why (key-problem narrowed k)]
                          (throw (if-let [[_ detail] (when (map? why) (find why ::undeclared))]
                                   (ex-info (cond-> (str (with-key "Key" k) " not in schema")
                                              detail (str ": " (pr-str detail)))
                                            {:key k ::undeclared true})
                                   (ex-info (str (with-key "Invalid key" k) ": " (pr-str why)) {:key k :error why}))))
                        ;; On a :seq schema with :ilookup, a key looks up an element
                        [k (check child (when child-schema (child-schema (if (= :seq type) 0 k))) false)]))
                     (partition 2 (drop 2 ptn)))
               :seq
               (into []
                     (map-indexed
                      (fn [i child]
                        (let [s (if (and var-len (>= i var-len)) tail (when child-schema (child-schema i)))]
                          (when (and child-schema (nil? s) (core-pattern? child) (= :one (second child)))
                            (throw (ex-info (str "Position " i " not in schema")
                                            {:position i :schema schema ::undeclared true})))
                          (check child s false))))
                     (drop 2 ptn))
               :val (drop 2 ptn)
               ;; Other pattern types meet the same value
               (mapv #(check % schema (or trimmed? trim?)) (drop 2 ptn)))
             checked-ptn (mark-var (with-meta (apply list '? ptn-type checked) (meta ptn)) schema)]
         (if trim?
           (list '? :-> (list '? :update #(filter-by-schema % schema opaque)) checked-ptn)
           checked-ptn))))))

^:rct/test
(comment
  ;; without a schema, the pattern as is
  (check-pattern! '(? :any) nil seq?) ;=> '(? :any)

  ;; each variable marked with the schema of its value
  (let [ptn (check-pattern! '(? :map :a (? :var x (? :any))) {:a :number} seq?)]
    [ptn (var-schemas (flatten ptn))])
  ;=> ['(? :map :a (? :var x (? :any))) '{x :number}]

  ;; a test meets the declared keys only, and a chain trims once, at its start
  (let [schema  [:or :string {:a :number}]
        trimmed (fn [ptn] ((-> (check-pattern! ptn schema seq?) (nth 2) (nth 2)) {:a 1 :z 0}))]
    [(map trimmed '[(? :val {:a 1 :z 0}) (? :pred f) (? :-> (? :any) (? :pred f))])
     (nth (check-pattern! '(? :-> (? :any) (? :pred f)) schema seq?) 3)])
  ;=> '[({:a 1} {:a 1} {:a 1}) (? :-> (? :any) (? :pred f))]

  ;; refuses a chain of seq elements
  (check-pattern! '(? :-> (? :one (? :any)) (? :pred f)) :number seq?)
  ;throws=>> {:error/message "Under a schema, a chain cannot start with a matcher of seq elements"}

  ;; a map or seq to compare fits a schema of its kind only
  (map #(second (check-pattern! '(? :val {:a 1}) % seq?)) [{:a :number} :any]) ;=> [:-> :val]
  (check-pattern! '(? :val {:a 1}) [:number] seq?)
  ;throws=>> {:error/message #"Schema violation: pattern :val vs schema :seq.*"}

  ;; refuses an undeclared key, and a pattern of a kind the schema does not accept
  (check-pattern! '(? :map :b (? :any)) {:a :number} seq?)
  ;throws=>> {:error/message "Key :b not in schema"}
  (check-pattern! '(? :map :a (? :any)) :string seq?)
  ;throws=>> {:error/message "Schema violation: pattern :map vs schema :string"}

  ;; refuses a :sub of a keyword, which reads a key no part of the union declares
  (check-pattern! '(? :sub :secret) [:or :string {:name :string}] seq?)
  ;throws=>> {:error/message "(? :sub :secret) needs a function under a schema"}

  ;; with a hint for a seq schema, and for a schema no rule knows
  (check-pattern! '(? :map :a (? :any)) [:number] seq?)
  ;throws=>> {:error/message "Schema violation: pattern :map vs schema :seq (add :ilookup to schema for indexed lookup)"}
  (check-pattern! '(? :map :a (? :any)) 42 seq?)
  ;throws=>> {:error/message "Schema violation: pattern :map vs schema :unknown (no schema rule knows it: for Malli, require sg.flybot.pullable.malli and pass m/schema)"}

  ;; each element against the schema at its position, none past the end
  (var-schemas (flatten (check-pattern! '(? :seq (? :one (? :var x (? :any))) (? :term)) [:tuple :number] seq?)))
  ;=> '{x :number}
  (check-pattern! '(? :seq (? :one (? :any)) (? :one (? :any)) (? :term)) [:tuple :number] seq?)
  ;throws=>> {:error/message "Position 1 not in schema"}

  ;; after a variable-length element, the value is trimmed before it matches,
  ;; and each element meets the union of the positions it may hold
  (let [ptn (check-pattern! '(? :seq (? :one (? :var x (? :any)))
                                  (? :repeat (? :any) :min 0 :as mid)
                                  (? :one (? :var y (? :any)))
                                  (? :term))
                            [:tuple {:a :number} {:b :number} {:c :number}]
                            seq?)
        trim (-> ptn (nth 2) (nth 2))]
    [(second ptn) (trim [{:a 1 :z 0} {:b 1 :z 0}]) (var-schemas (flatten ptn))])
  ;=>
  [:-> [{:a 1} {:b 1}]
   '{x {:a :number} mid [[:or {:b :number} {:c :number}]] y [:or {:b :number} {:c :number}]}]
  )

;;=============================================================================
;; Built-in Schema Rules
;;=============================================================================

(defn ^:no-doc infer-value-type
  "Infer schema type from a runtime value."
  [v]
  (cond (map? v) :map, (sequential? v) :seq, (string? v) :string
        (keyword? v) :keyword, (symbol? v) :symbol, (number? v) :number
        (boolean? v) :boolean, :else :leaf))

^:rct/test
(comment
  (map infer-value-type [{} [] "s" :k 's 1 true nil])
  ;=> [:map :seq :string :keyword :symbol :number :boolean :leaf]
  )

;; Type keyword: :string, :number, :map, :seq, etc.
(register-schema-rule!
 #(when (keyword? %) {:type %}))

;; Record map: {:field1 type1 ...}
(register-schema-rule!
 #(when (map? %)
    {:type :map
     :child-schema (partial get %)
     :valid-keys (set (keys %))}))

^:rct/test
(comment
  (let [{:keys [type valid-keys child-schema]} (get-schema-info {:a :number})]
    [type valid-keys (child-schema :a) (child-schema :b)])
  ;=> [:map #{:a} :number nil]
  )

;; Enum (set): #{:a :b :c}
(register-schema-rule!
 #(when (set? %)
    (let [types (set (map infer-value-type %))]
      {:type (if (= 1 (count types)) (first types) :leaf)})))

^:rct/test
(comment
  ;; the type of its values, a leaf when they differ
  (map infer-schema-type [#{:a :b} #{:a 1}]) ;=> [:keyword :leaf]
  )

;; Homogeneous seq: [element-type]
(register-schema-rule!
 #(when (and (vector? %) (= 1 (count %)))
    {:type :seq :child-schema (constantly (first %))}))

^:rct/test
(comment
  ((:child-schema (get-schema-info [:number])) 7) ;=> :number
  )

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

^:rct/test
(comment
  (map infer-schema-type [[:= "x"] [:map-of :keyword :number] [:or {:a :number} {:b :number}]
                          [:optional {:a :number}]])
  ;=> [:string :map :map :map]

  ;; a tuple has no schema past its last position
  (map (:child-schema (get-schema-info [:tuple :a :b])) [1 2]) ;=> [:b nil]

  ;; a tag no rule knows
  (infer-schema-type [:map [:a :int]]) ;=> :unknown
  )
