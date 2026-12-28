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

^:rct/test
(comment
  (defn tuple [& ss] (info {:type :seq :positional? true :child-schema #(get (vec ss) %)}))

  ;; an info as is, a leaf, a plain map
  (let [i (info {:type :seq})] (identical? i (get-schema-info i))) ;=> true
  (get-schema-info :number) ;=>> {:type :number}
  (let [{:keys [type valid-keys child-schema]} (get-schema-info {:a :number})]
    [type valid-keys (:type (child-schema :a)) (child-schema :b)])
  ;=> [:map #{:a} :number nil]

  ;; anything else throws, at any depth of a plain map
  (get-schema-info [:number])
  ;throws=>> {:error/message "Not a schema. For Malli, use pm/schema (sg.flybot.lasagna.pattern.malli/schema)."}
  (get-schema-info {:a {:b [:or :string]}}) ;throws=>> {:error/message #"Not a schema at \[:a :b\].*"}
  (get-schema-info :strnig) ;throws=>> {:error/message #"Not a schema.*"}
  )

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

^:rct/test
(comment
  (form {:a (info {:type :seq :form :s}) :b {:c :number :d (seq-of {:e :any}) :f (info {:type :seq})}})
  ;=> {:a :s :b {:c :number :d [{:e :any}] :f :seq}}
  )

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

^:rct/test
(comment
  (map #(kind {:type %}) [:map :seq :string]) ;=> [:map :seq :leaf]
  )

(defn ^:no-doc key-problem
  "Why map or seq `info` refuses key `k`, as `:key-error` says, or nil."
  [{:keys [valid-keys key-error]} k]
  (or (when key-error (key-error k))
      (when (and valid-keys (not (contains? valid-keys k))) {::undeclared nil})))

^:rct/test
(comment
  (map #(key-problem {:valid-keys #{:a :x} :key-error (fn [k] (when (= :x k) "bad"))} %) [:x :b :a])
  ;=> ["bad" {::undeclared nil} nil]

  ;; nil and false are keys too
  (map #(key-problem {:valid-keys #{nil false}} %) [nil false :a]) ;=> [nil nil {::undeclared nil}]
  )

(defn ^:no-doc by-value?
  "Whether the schema of key `k` in `info` depends on the value."
  [{:keys [by-value?]} k]
  (boolean (when by-value? (by-value? k))))

(defn with-key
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

^:rct/test
(comment
  (def problems [{::undeclared nil} {::undeclared "why"} {:id ["should be an integer"]}])
  (map #((any-key-error (map constantly %)) :k) [problems (take 2 problems) (take 1 problems) (cons nil problems)])
  ;=> [{:id ["should be an integer"]} {::undeclared "why"} {::undeclared nil} nil]
  )

(declare union-of all-of)

(defn- children-at
  "The schemas of key `k` in the map `infos` that do not refuse it."
  [infos k]
  (keep #(when-not (key-problem % k) (if-let [cs (:child-schema %)] (cs k) :any)) infos))

(defn- merge-infos
  "One info for alternatives of one kind: a key or element passes if one of
   them declares it, under the union of their schemas."
  [infos]
  (if (= 1 (count infos))
    (first infos)
    (case (kind (first infos))
      :map {:type :map
            :valid-keys (when (every? :valid-keys infos) (reduce into #{} (map :valid-keys infos)))
            :key-error (when (some :key-error infos)
                         (any-key-error (map #(partial key-problem %) infos)))
            :child-schema (fn [k] (union-of (children-at infos k)))}
      :seq (if (every? :positional? infos)
             {:type :seq
              :positional? true
              :child-schema (fn [i] (union-of (keep #((:child-schema %) i) infos)))}
             (let [element (delay (union-of (mapcat elements infos)))]
               {:type :seq :child-schema (fn [_] @element)}))
      :leaf {:type (let [ts (set (map :type infos))] (if (= 1 (count ts)) (first ts) :leaf))})))

^:rct/test
(comment
  ;; maps: the keys one alternative declares, under the union of their schemas
  (let [m (merge-infos (map get-schema-info [{:a {:x :any}} {:a {:y :any} :b :number}]))]
    [(:valid-keys m) (:valid-keys ((:child-schema m) :a))])
  ;=> [#{:a :b} #{:x :y}]

  ;; an open alternative accepts every key, under :any
  (let [m (merge-infos (map get-schema-info [{:a :number} :map]))]
    [(:valid-keys m) (:type ((:child-schema m) :z))])
  ;=> [nil :any]

  ;; a key error refuses a key only when every alternative refuses it
  (let [m (merge-infos [{:type :map :key-error #(when-not (keyword? %) "keyword")}
                        {:type :map :valid-keys #{"s"}}])]
    (map (:key-error m) [:k "s" 1]))
  ;=> [nil nil "keyword"]

  ;; tuples merge position by position, a tuple and a seq element by element
  (let [t (merge-infos [(tuple :string) (tuple :string :number)])
        s (merge-infos [(tuple :string) (get-schema-info (seq-of :string))])]
    [(map (comp :type (:child-schema t)) [0 1 2]) (:type ((:child-schema s) 5))])
  ;=> [[:string :number nil] :string]

  ;; leaves of one type keep it
  (map #(:type (merge-infos (map get-schema-info %))) [[:string :string] [:string :number]])
  ;=> [:string :leaf]
  )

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
               {:key-error (fn [k] (some #(% k) key-errors))}
               {:valid-keys (reduce into (map :valid-keys declaring))})
             :type :map
             :child-schema (fn [k] (all-of (children-at declaring k)))))))

(defn- choices
  "The choices of `info`. A value has one of them, which is a list of infos that
   all describe it. An info that is no union is its own one choice."
  [info]
  (:choices info [[info]]))

(defn- choices-info
  "One info for a value that has one of `choices`. Those of one kind merge; those
   of several kinds stay apart under :parts, by kind."
  [choices]
  (let [choices (distinct (map distinct choices))
        infos   (keep meet-infos choices)
        parts   (into {} (map (fn [[k infos]] [k (merge-infos infos)])) (group-by kind infos))]
    (assoc (cond
             (some #(= :any (:type %)) infos) {:type :any}
             (= 1 (count parts)) (val (first parts))
             :else {:type :union :parts parts})
           :choices choices)))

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
                                (let [infos (distinct (map #(info-of % v) infos))]
                                  (assoc (combined infos) :branches (into {} (map :branches) infos)))))))
      (first infos))))

(defn ^:no-doc union-of
  "The info of a value that one of `schemas` describes, or nil without schemas."
  [schemas]
  (combine #(apply concat %) schemas))

(defn ^:no-doc all-of
  "The info of a value that each of `schemas` describes, or nil without schemas."
  [schemas]
  (combine #(reduce (fn [acc choices] (for [a acc, c choices] (concat a c))) [[]] %) schemas))

^:rct/test
(comment
  ;; alternatives of one kind merge
  (union-of [{:a :number} {:b :number}]) ;=>> {:type :map :valid-keys #{:a :b}}

  ;; several kinds stay apart, nested unions flatten
  (union-of [(union-of [:string :number]) {:a :number}])
  ;=>> {:type :union :parts {:leaf {:type :leaf} :map {:type :map}}}

  ;; an :any alternative accepts everything, and no schemas give nil
  (map (comp :type union-of) [[:any {:a :number}] []]) ;=> [:any nil]
  )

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
    (get (:parts info) ptn-type)
    info))

^:rct/test
(comment
  ;; a union narrows to the part a map or seq meets, nil when there is none
  (let [u (union-of [:string {:a :number}])]
    [(:type (narrow u :map)) (narrow u :seq)])
  ;=> [:map nil]

  (narrow {:type :map} :seq) ;=> {:type :map}
  )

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
                          (assoc :child-schema #((if (own? %) child-schema other-child) %)))
                      info)))]
    (cond-> (combine others)
      (:resolve others)
      (assoc :by-value? #(and (not (own? %)) (by-value? others %))
             :resolve (fn [v]
                        (let [resolved (info-of others (if (map? v) (apply dissoc v valid-keys) v))]
                          (assoc (combine resolved) :branches (:branches resolved))))))))

^:rct/test
(comment
  (defn keys-of [info] (map #(if (key-problem info %) :refused (:type (get-schema-info ((:child-schema info) %)))) [:a :b "s"]))
  (def own (get-schema-info {:a :number}))

  ;; the others declare their keys, check them, take any key, or are no map
  (map #(keys-of (with-other-keys own (get-schema-info %)))
       [{:a :string :b :string} (info {:type :map :key-error #(when-not (string? %) "no") :child-schema (constantly :string)})
        :any (union-of [:string {:b :string}]) :string])
  ;=> [[:number :string :refused] [:number :refused :string] [:number :any :any] [:number :string :refused] [:number :refused :refused]]

  ;; the value picks the others by the keys that are not its own
  (let [{:keys [resolve]} (with-other-keys own (tagged-info :s [{:b :string}] #(when-not (:a %) {:b :string})))]
    (keys-of (resolve {:a 1 :b "x"})))
  ;=> [:number :string :refused]

  ;; a key of a union depends on the value when it does in one of its parts
  (let [tagged (tagged-info :s [{:b :string}] (constantly nil))
        mixed  (with-other-keys own tagged)]
    (map (fn [schemas] (map #(by-value? (union-of schemas) %) [:a :b]))
         [[mixed] [mixed {:a :string}] [mixed tagged]]))
  ;=> [[false true] [false true] [true true]]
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
   or set element by element, each under its own schema. Drops a collection
   `schema` declares no map or seq for. `:any`, and a map or seq schema that
   declares no keys or elements, keep it whole. A trim before a match takes
   `opaque`: it keeps a value `(opaque v)` flags, and reads the declared keys
   of an ILookup into a map, or `named`, the keys the pattern names, when
   `schema` cannot list them."
  ([value schema] (filter-by-schema value schema nil))
  ([value schema opaque] (filter-by-schema value schema opaque nil))
  ([value schema opaque named]
   (let [lookup? (and opaque (lookup-only? value))]
     (if (or (not (or lookup? (coll? value)))
             (and opaque (opaque value)))
       value
       (let [resolved (info-of schema value)
             {:keys [type valid-keys key-error child-schema] :as info}
             (narrow resolved (if (or lookup? (map? value)) :map :seq))
             ks    (or valid-keys named)
             value (if (and lookup? (= :map type) ks)
                     (into {} (keep #(let [v (get value % ::none)] (when (not= ::none v) [% v]))) ks)
                     value)]
         (cond
           (or (= type :any) (and (lookup-only? value) (#{:map :seq} type))) value

           (and (map? value) (= type :map))
           (cond-> (if (or valid-keys key-error child-schema)
                     (reduce-kv (fn [acc k v]
                                  (cond-> acc
                                    (not (key-problem info k))
                                    (assoc k (cond-> v child-schema (filter-by-schema (child-schema k) opaque)))))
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
  (map #(filter-by-schema % (seq-of {:a :number})) [[{:a 1 :z 0}] #{{:a 1 :z 0}} (list {:a 1 :z 0})])
  ;=> [[{:a 1}] #{{:a 1}} [{:a 1}]]

  ;; a vector stays a vector, another seq becomes a lazy seq
  (map (comp vector? #(filter-by-schema % (seq-of :number))) [[1] '(1)]) ;=> [true false]

  ;; a position past the end of a tuple is dropped
  (filter-by-schema [1 2 3] (tuple :number :number)) ;=> [1 2 nil]

  ;; :any, and a map or seq schema that declares nothing, keep the value whole
  (map filter-by-schema [{:z 0} {:z 0} [{:z 0}]] [:any :map :seq]) ;=> [{:z 0} {:z 0} [{:z 0}]]

  ;; a collection the schema declares no map or seq for is dropped, other values pass
  (map filter-by-schema [[1] {:a 1} 5] [{:a :number} :string {:a :number}]) ;=> [nil nil 5]

  ;; a union trims by the alternatives of the value's kind
  (filter-by-schema {:a 1 :z 0} (union-of [:string {:a :number}])) ;=> {:a 1}

  ;; before a match, it keeps an opaque value and reads the keys of an ILookup
  (filter-by-schema {:a :e :b {:c 1} :z :e} {:a {:c :any} :b :number} #{:e {:c 1}}) ;=> {:a :e :b {:c 1}}
  (let [m {:a 1 :z 0}
        lookup (reify clojure.lang.ILookup
                 (valAt [_ k] (get m k))
                 (valAt [_ k nf] (get m k nf)))]
    [(filter-by-schema lookup {:a :number :b :number} #{})
     (map #(identical? lookup (filter-by-schema lookup % #{})) [:map :any :string])
     (filter-by-schema lookup :map #{} [:a :b])])
  ;=> [{:a 1} [true true false] {:a 1}]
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
  [{:keys [type parts]} ptn-type]
  (or (subseq-pattern-types ptn-type)
      (#{:or :not :case} ptn-type)
      (case type
        :any true
        :map (#{:map :var :any} ptn-type)
        :seq (#{:seq :var :any} ptn-type)
        :union (some #(accepts? % ptn-type) (vals parts))
        (#{:var :val :pred :any :regex :-> :sub} ptn-type))))

^:rct/test
(comment
  ;; what each kind of schema accepts
  (map (fn [[t info]] (boolean (accepts? info t)))
       [[:one {:type :string}] [:seq {:type :any}] [:map {:type :map}] [:seq {:type :seq}]
        [:map {:type :union :parts {:map {:type :map}}}]
        [:var {:type :string}] [:or {:type :map}]])
  ;=> [true true true true true true true]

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
                :repeat [(some #(when (= :as (v %)) (inc %)) (range 3 (count v)))
                         (seq-of schema)]
                nil)]
    (if (symbol? (get v i))
      (with-meta (apply list (update v i vary-meta assoc ::schema s)) (meta ptn))
      ptn)))

^:rct/test
(comment
  (map #(form (var-schemas (mark-var % :string)))
       '[(? :var x (? :any)) (? :repeat (? :any) :min 0 :as xs) (? :repeat (? :any) :min 0) (? :map)])
  ;=> '[{x :string} {xs [:string]} {} {}]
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
                              (when (= [:map :seq] [ptn-type (:type info)])
                                " (the schema declares a list, no lookup by key)"))
                         {:pattern-type ptn-type :schema-type (:type info) :schema schema})))
       ;; a keyword reads a key of a map this schema does not declare
       (when (and (= :sub ptn-type) (not= :any (:type info)) (not (fn? (last ptn))))
         (throw (ex-info (str "(? :sub " (pr-str (last ptn)) ") needs a function under a schema")
                         {:value (last ptn) :schema schema})))
       (let [{:keys [child-schema positional?] :as narrowed} (narrow info ptn-type)
             var-len (when (and positional? (= :seq ptn-type))
                       (first-var-length ptn core-pattern?))
             trim? (and (not trimmed?)
                        (or var-len
                            (and (:resolve info) (#{:map :seq} ptn-type))
                            (and (not= :any (:type info))
                                 (or (#{:pred :sub :update :->} ptn-type) (not= ptn-type value-type)))))
             named (when (= :map ptn-type) (take-nth 2 (drop 2 ptn)))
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
                        [k (check child (when child-schema (child-schema k)) false)]))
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
           (list '? :-> (list '? :update #(filter-by-schema % schema opaque named)) checked-ptn)
           checked-ptn))))))

^:rct/test
(comment
  ;; without a schema, the pattern as is
  (check-pattern! '(? :any) nil seq?) ;=> '(? :any)

  ;; each variable marked with the schema of its value
  (let [ptn (check-pattern! '(? :map :a (? :var x (? :any))) {:a :number} seq?)]
    [ptn (var-schemas (flatten ptn))])
  ;=>> ['(? :map :a (? :var x (? :any))) '{x {:type :number}}]

  ;; a test meets the declared keys only, and a chain trims once, at its start
  (let [schema  (union-of [:string {:a :number}])
        trimmed (fn [ptn] ((-> (check-pattern! ptn schema seq?) (nth 2) (nth 2)) {:a 1 :z 0}))]
    [(map trimmed '[(? :val {:a 1 :z 0}) (? :pred f) (? :-> (? :any) (? :pred f))])
     (nth (check-pattern! '(? :-> (? :any) (? :pred f)) schema seq?) 3)])
  ;=> '[({:a 1} {:a 1} {:a 1}) (? :-> (? :any) (? :pred f))]

  ;; a map or seq to compare fits a schema of its kind only
  (map #(second (check-pattern! '(? :val {:a 1}) % seq?)) [{:a :number} :any]) ;=> [:-> :val]
  (check-pattern! '(? :val {:a 1}) (seq-of :number) seq?)
  ;throws=>> {:error/message #"Schema violation: pattern :val vs schema :seq.*"}

  ;; refuses an undeclared key, and a pattern of a kind the schema does not accept
  (check-pattern! '(? :map :b (? :any)) {:a :number} seq?)
  ;throws=>> {:error/message "Key :b not in schema"}
  (check-pattern! '(? :map :a (? :any)) :string seq?)
  ;throws=>> {:error/message "Schema violation: pattern :map vs schema :string"}

  ;; refuses a :sub of a keyword, which reads a key no part of the union declares
  (check-pattern! '(? :sub :secret) (union-of [:string {:name :string}]) seq?)
  ;throws=>> {:error/message "(? :sub :secret) needs a function under a schema"}

  ;; with a hint for a seq schema
  (check-pattern! '(? :map :a (? :any)) (seq-of :number) seq?)
  ;throws=>> {:error/message "Schema violation: pattern :map vs schema :seq (the schema declares a list, no lookup by key)"}

  ;; each element against the schema at its position, none past the end
  (var-schemas (flatten (check-pattern! '(? :seq (? :one (? :var x (? :any))) (? :term)) (tuple :number) seq?)))
  ;=>> '{x :number}
  (check-pattern! '(? :seq (? :one (? :any)) (? :one (? :any)) (? :term)) (tuple :number) seq?)
  ;throws=>> {:error/message "Position 1 not in schema"}

  ;; after a variable-length element, the value is trimmed before it matches,
  ;; and each element meets the union of the positions it may hold
  (let [ptn (check-pattern! '(? :seq (? :one (? :var x (? :any)))
                                  (? :repeat (? :any) :min 0 :as mid)
                                  (? :one (? :var y (? :any)))
                                  (? :term))
                            (tuple {:a :number} {:b :number} {:c :number})
                            seq?)
        trim (-> ptn (nth 2) (nth 2))]
    [(second ptn) (trim [{:a 1 :z 0} {:b 1 :z 0}])
     (into {} (map (fn [[k s]] [k (:valid-keys (get-schema-info s))]))
           (update (var-schemas (flatten ptn)) 'mid #((:child-schema (get-schema-info %)) 0)))])
  ;=> [:-> [{:a 1} {:b 1}] '{x #{:a} mid #{:b :c} y #{:b :c}}]
  )
