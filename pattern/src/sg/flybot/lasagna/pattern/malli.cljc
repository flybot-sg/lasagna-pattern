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
   'map? :map, 'vector? :seq, 'sequential? :seq, 'seq? :seq, 'list? :seq, 'set? :seq
   :any :any, :some :any, :not :any, :fn :any, :=> :any, :-> :any
   'any? :any, 'some? :any, 'coll? :any, 'seqable? :any})

(defn- values-type
  "The info `:type` that all of `vs` have, or :leaf when they differ."
  [vs]
  (let [ts (set (map #(cond (map? %) :map, (sequential? %) :seq, (string? %) :string
                            (keyword? %) :keyword, (symbol? %) :symbol, (number? %) :number
                            (boolean? %) :boolean, :else :leaf)
                     vs))]
    (if (= 1 (count ts)) (first ts) :leaf)))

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
   undeclared, and so is one with a map key that `key-schema` does not declare."
  [key-schema]
  (let [explain (delay (m/explainer key-schema))]
    (fn [k]
      (when-let [{:keys [errors] :as explanation} (@explain k)]
        (let [extra (filter #(= ::m/extra-key (:type %)) errors)]
          (cond
            (seq extra)                      {::schema/undeclared (me/humanize (assoc explanation :errors extra))}
            (some #(form-error? k %) errors) {::schema/undeclared nil}
            :else                            (me/humanize explanation)))))))

(defn- alternatives
  "The schemas under `s`, without the names of an :orn, :catn, :altn or :multi."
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
      (let [children (into {} (map (fn [e] [(first e) (delay (->info (last e)))])) (m/entries s))]
        (schema/info (cond-> {:type :map}
                       (or (seq children) (:closed (m/properties s)))
                       (assoc :child-schema #(some-> (get children %) deref) :valid-keys (set (keys children))))))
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
                      :key-error (schema/any-key-error (map key-error-fn (flatten-schema union? (key-schema k))))}))
      :maybe (->info (first (m/children s)))
      (:or :orn) (schema/union-of (map ->info (alternatives s)))
      :multi (schema/tagged-info s (map ->info (alternatives s)) (picker ->info s))
      :and (schema/all-of (map ->info (m/children s)))
      (:enum :=) (schema/info {:type (values-type (m/children s))})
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

(defn- plain-form
  "Schema `s` as plain data: an :orn for each :multi that dispatches with a
   function, the source string of each regex, and `fn` for any other function."
  [s]
  (walk/prewalk (fn [v]
                  (let [v (if (m/schema? v) (m/form v) v)]
                    (cond
                      (and (vector? v) (= :multi (first v)) (fn? (:dispatch (second v))))
                      (into [:orn (dissoc (second v) :dispatch)] (drop 2 v))
                      (fn? v) 'fn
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
   holds the m/schema under ::schema."
  [?schema]
  (schema-with identity ?schema))
