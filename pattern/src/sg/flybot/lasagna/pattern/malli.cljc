(ns sg.flybot.lasagna.pattern.malli
  "Malli schemas for the :schema option. Requires metosin/malli.

     (require '[sg.flybot.lasagna.pattern.malli :as pm])
     (match-fn {:name ?n} ?n {:schema (pm/schema [:map [:name :string]])})"
  (:require [clojure.walk :as walk]
            [malli.core :as m]
            [malli.error :as me]
            [sg.flybot.lasagna.pattern.schema :as schema]
            [sg.flybot.lasagna.pattern.util :refer [regex?]]))

(def ^:private type-mapping
  "The info `:type` of a Malli type that `->info` has no clause for. A type not
   listed is a :leaf."
  {:string :string, :int :number, :double :number, :number :number
   :pos-int :number, :neg-int :number, :nat-int :number, :float :number
   :keyword :keyword, :qualified-keyword :keyword
   :symbol :symbol, :qualified-symbol :symbol
   :boolean :boolean, :true :boolean, :false :boolean
   :re :string
   'map? :map, 'vector? :seq, 'sequential? :seq, 'seq? :seq, 'list? :seq, 'set? :seq
   :any :any, :some :any, :not :any, :fn :any, :=> :any, :-> :any
   'any? :any, 'some? :any, 'coll? :any, 'seqable? :any})

(def ^:private regex-types
  "Sequence schemas whose children are elements of the same seq."
  #{:cat :catn :alt :altn :* :+ :? :repeat})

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
  (if-let [es (m/entries s)] (map second es) (m/children s)))

(defn- flatten-types
  "The schemas under `s`, nested ones included, that are not of `types`, or `s`
   when it is not of `types`."
  [types s]
  (let [s (m/deref-all s)]
    (if (types (m/type s)) (mapcat #(flatten-types types %) (alternatives s)) [s])))

(declare ->info)

(defn- picker
  "(fn [value]) -> the info of the branch of :multi `s` that describes
   `value`, or nil."
  [s]
  (let [branches (into {} (map (fn [e] [(first e) (delay (->info (second e)))])) (m/entries s))
        dispatch (m/eval (:dispatch (m/properties s)) (m/options s))]
    (fn [v]
      (some-> (try (get branches (dispatch v) (::m/default branches))
                   (catch #?(:cljs :default :default Exception) _ nil))
              deref))))

(defn- each
  "A :child-schema that gives the info of `s` for any key or position."
  [s]
  (let [child (delay (->info s))]
    (fn [_] @child)))

(defn- ->info
  "The info of Malli schema `s`. The first call of `:child-schema` for a child
   makes its info, so `s` can be recursive."
  [s]
  (let [s (m/deref-all s)
        t (m/type s)]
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
      (schema/info {:type :seq :child-schema (each (first (m/children s)))})
      :map-of
      (let [[k v] (m/children s)]
        (schema/info {:type :map
                      :child-schema (each v)
                      :key-error (schema/any-key-error (map key-error-fn (flatten-types #{:or :orn} k)))}))
      :maybe (->info (first (m/children s)))
      (:or :orn) (schema/union-of (map ->info (alternatives s)))
      :multi (schema/tagged-info s (map ->info (alternatives s)) (picker s))
      ;; a child that declares no keys, such as [:fn ...], would accept them all
      :and (let [infos     (remove #(= :any (:type %)) (map ->info (m/children s)))
                 declaring (filter #(some % [:valid-keys :child-schema :key-error]) infos)]
             (or (schema/union-of (or (seq declaring) infos)) (schema/info {:type :any})))
      (:enum :=) (schema/info {:type (values-type (m/children s))})
      (if (regex-types t)
        (let [element (delay (schema/union-of (map ->info (distinct (flatten-types regex-types s)))))]
          (schema/info {:type :seq :child-schema (fn [_] @element)}))
        (schema/info {:type (get type-mapping t :leaf)})))))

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

(defn schema
  "Makes the `:schema` option from `?schema`, a Malli form such as
   [:map [:name :string]] or an m/schema. Throws for an invalid form."
  [?schema]
  (let [s (m/schema ?schema)]
    (schema/->Schema (assoc (->info s) :form (plain-form s)))))
