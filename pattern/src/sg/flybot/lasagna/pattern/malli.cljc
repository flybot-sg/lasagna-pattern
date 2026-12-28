(ns sg.flybot.lasagna.pattern.malli
  "Malli schemas for the :schema option. Requires metosin/malli.

     (require '[sg.flybot.lasagna.pattern.malli :as pm])
     (match-fn {:name ?n} ?n {:schema (pm/schema [:map [:name :string]])})"
  (:require [clojure.walk :as walk]
            [malli.core :as m]
            [malli.error :as me]
            [malli.registry :as mr]
            [sg.flybot.lasagna.pattern.schema :as schema]
            [sg.flybot.lasagna.pattern.util :refer [regex?]]))

(def ^:private type-mapping
  "The info `:type` of a Malli type that `make-info` has no clause for. A type
   not listed is a :leaf."
  {:string :string, :int :number, :double :number, :number :number
   :pos-int :number, :neg-int :number, :nat-int :number, :float :number
   :keyword :keyword, :qualified-keyword :keyword
   :symbol :symbol, :qualified-symbol :symbol
   :boolean :boolean, :true :boolean, :false :boolean
   :re :string
   'map? :map, 'vector? :seq, 'sequential? :seq, 'seq? :seq, 'list? :seq, 'set? :seq, 'indexed? :seq
   :any :any, :some :any, :not :any, :not= :any, :fn :any, :=> :any, :-> :any, :function :any
   'any? :any, 'some? :any, 'coll? :any, 'seqable? :any, 'associative? :any, 'ifn? :any})

(defn- value-schema
  "The schema of value `v` of an :enum: the keys or elements that `v` has, and
   no other."
  [v]
  (cond
    (map? v)     (into {} (map (fn [[k x]] [k (value-schema x)])) v)
    (coll? v)    (let [element (schema/union-of (map value-schema v))]
                   (schema/info {:type :seq :positional? true :child-schema #(when (< % (count v)) element)}))
    (string? v)  :string
    (keyword? v) :keyword
    (symbol? v)  :symbol
    (number? v)  :number
    (boolean? v) :boolean
    :else        (schema/info {:type :leaf})))

(defn- form-error?
  "Whether `error` is about the form of `k` and not about a value in it: `k` has
   another type, or vector `k` has a nil where the schema has none, or the
   reverse."
  [k {:keys [in value schema]}]
  (or (empty? in)
      (and (vector? k)
           (= 1 (count in))
           (or (nil? value) (= :nil (m/type schema))))))

(defn- key-error-fn
  "The :key-error of Malli schema `key-schema`. A key of another form is
   undeclared, and so is one with a map key that `key-schema` does not declare,
   or one that a function of `key-schema` throws for, as pos? does for \"a\"."
  [key-schema]
  (let [explainer (delay (m/explainer key-schema))]
    (fn [k]
      (let [explain     @explainer
            explanation (try (explain k) (catch #?(:cljs :default :default Exception) _ ::thrown))
            errors      (:errors explanation)
            extra       (filter #(= ::m/extra-key (:type %)) errors)]
        (cond
          (nil? explanation)               nil
          (seq extra)                      {::schema/undeclared (me/humanize (assoc explanation :errors extra))}
          (or (= ::thrown explanation)
              (some #(form-error? k %) errors)) {::schema/undeclared nil}
          :else                            (me/humanize explanation))))))

(defn- alternatives
  "The schemas under `s`, without the names of an :orn, :andn, :catn, :altn or
   :multi."
  [s]
  (cond->> (m/children s) (m/entries s) (map last)))

(defn- flatten-schema
  "The schemas under `s`, nested ones included, that are not `nested?`, or `s`
   when it is not."
  [nested? s]
  (if (nested? s) (mapcat #(flatten-schema nested? %) (alternatives (m/deref-all s))) [s]))

(defn- picker
  "(fn [value]) -> the info of the branch of :multi `s` that describes
   `value`, or nil."
  [->info s]
  (let [branches (into {} (map (fn [e] [(first e) (delay (->info (second e)))])) (m/entries s))
        dispatch (m/eval (:dispatch (m/properties s)) (m/options s))]
    (fn [v]
      (some-> (try (get branches (dispatch v) (::m/default branches))
                   (catch #?(:cljs :default :default Exception) _ nil))
              deref))))

(defn- each
  "A :child-schema that gives the info of `s` for any key or position."
  [->info s]
  (let [child (delay (->info s))]
    (fn [_] @child)))

(defn- make-info
  "The info of Malli schema `s`, which is no reference. The first call of
   `:child-schema` for a child makes its info with `->info`, so `s` can be
   recursive. `(key-schema k)` replaces the key schema `k` of a :map-of."
  [->info key-schema s]
  (let [t (m/type s)]
    (case t
      :map
      (let [entries  (into {} (map (fn [e] [(first e) (delay (->info (last e)))])) (m/entries s))
            children (dissoc entries ::m/default)
            info     (schema/info (cond-> {:type :map}
                                    (or (seq entries) (:closed (m/properties s)))
                                    (assoc :child-schema #(some-> (get children %) deref) :valid-keys (set (keys children)))))]
        (if-let [others (get entries ::m/default)]
          (schema/with-other-keys info @others)
          info))
      :tuple
      (let [children (mapv #(delay (->info %)) (m/children s))]
        (schema/info {:type :seq :positional? true :child-schema #(some-> (get children %) deref)}))
      (:vector :sequential :set :seqable :every)
      (schema/info {:type :seq :child-schema (each ->info (first (m/children s)))})
      :map-of
      (let [[k v]  (m/children s)
            union? #(#{:or :orn} (m/type (m/deref-all %)))]
        (schema/info {:type :map
                      :child-schema (each ->info v)
                      :key-schema (each ->info k)
                      :key-error (schema/any-key-error (map key-error-fn (flatten-schema union? (key-schema k))))}))
      :maybe (->info (first (m/children s)))
      (:or :orn) (schema/union-of (map ->info (alternatives s)))
      :multi (schema/tagged-info s (map ->info (alternatives s)) (picker ->info s))
      (:and :andn) (schema/all-of (map ->info (alternatives s)))
      (:enum :=) (schema/union-of (map value-schema (m/children s)))
      empty? (schema/union-of (map value-schema [nil {} []]))
      ;; a :schema or a :ref in a sequence schema is one element
      (if (m/-regex-op? s)
        (let [element (delay (schema/union-of (map ->info (flatten-schema m/-regex-op? s))))]
          (schema/info {:type :seq :child-schema (fn [_] @element)}))
        (schema/info {:type (get type-mapping t :leaf)})))))

(defn- ->info
  "The info of Malli schema `s`. Atom `named` keeps those of the schemas that a
   name refers to, by the name and the registry where it has its meaning.
   `key-schema` is the one of `make-info`."
  [named key-schema s]
  (if (m/-ref-schema? s)
    (let [id   (when-let [ref (m/-ref s)] [ref (mr/-schemas (m/-registry (m/options s)))])
          info (or (get @named id) (->info named key-schema (m/deref s)))]
      (if id (get (swap! named #(merge {id info} %)) id) info))
    (make-info #(->info named key-schema %) key-schema s)))

(defn- function?
  "Whether `v` is a function or a var, and not data that can be called."
  [v]
  (and (ifn? v) (not (ident? v)) (not (coll? v))))

(defn- plain-form
  "Schema `s` as plain data: an :orn for each :multi that dispatches with a
   function, the source string of each regex, `fn` for any other function, and
   the name of a var that holds none, such as a schema."
  [s]
  (walk/prewalk (fn [v]
                  (let [v (if (m/schema? v) (m/form v) v)]
                    (cond
                      (and (vector? v) (= :multi (first v)) (function? (:dispatch (second v))))
                      (into [:orn (dissoc (second v) :dispatch)] (drop 2 v))
                      (and (var? v) (not (function? @v))) (symbol v)
                      (function? v) 'fn
                      (regex? v) #?(:cljs (.-source v) :default (str v))
                      :else v)))
                s))

(defn ^:no-doc schema-with
  "The `schema` of `?schema`, where `(key-schema k)` replaces each key schema
   `k` of a :map-of."
  [key-schema ?schema]
  (let [s (m/schema ?schema)]
    (schema/->Schema (assoc (->info (atom {}) key-schema s) :form (plain-form s) ::schema s))))

(defn schema
  "Makes the `:schema` option from `?schema`, a Malli form such as
   [:map [:name :string]] or an m/schema. Throws for an invalid form. Its info
   holds the m/schema under ::schema.

   List the fields of a map that is the key of a :map-of, as in
   [:map-of [:map [:id :int]] post]. Under :map or :any, a client can guess a
   hidden field of a value by a lookup with that field."
  [?schema]
  (schema-with identity ?schema))
