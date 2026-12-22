(ns ^:no-doc sg.flybot.pullable.malli
  "Optional Malli schema integration. Require this namespace to enable.

   CLJ: Malli detected at runtime - works if malli is on classpath.
   CLJS: Requires malli in deps - add metosin/malli to your project.

   Usage:
     (require '[malli.core :as m])
     (require '[sg.flybot.pullable.malli])
     (compile-pattern '{:name ?n} {:schema (m/schema [:map [:name :string]])})"
  (:require [clojure.walk :as walk]
            [sg.flybot.pullable.schema :as schema]
            #?(:cljs [malli.core :as m])
            #?(:cljs [malli.error :as me])
            #?(:cljs [malli.util :as mu])))

(def ^:private type-mapping
  {:string :string, :int :number, :double :number, :number :number
   :pos-int :number, :neg-int :number, :nat-int :number, :float :number
   :keyword :keyword, :qualified-keyword :keyword
   :symbol :symbol, :qualified-symbol :symbol
   :boolean :boolean, :true :boolean, :false :boolean
   :any :any, :some :any
   :map :map, :vector :seq, :sequential :seq, :set :seq
   :tuple :seq, :seqable :seq, :every :seq
   :not :any, :re :string, :fn :any, :=> :any, :-> :any
   'any? :any, 'some? :any, 'coll? :any, 'seqable? :any
   'map? :map, 'vector? :seq, 'sequential? :seq, 'seq? :seq, 'list? :seq, 'set? :seq})

(def ^:private regex-types
  "Sequence schemas whose children are elements of the same seq."
  #{:cat :catn :alt :altn :* :+ :? :repeat})

(defn- fitting-errors
  "The `errors` of each branch of `schema`, at path depth `d`, that fits key
   `k`, in order. A branch fits `k` when its :key-shape, if it has one,
   accepts `k`, and no error is about `k` itself."
  [m-type m-get fits? schema errors d k]
  (if (#{:or :orn} (m-type schema))
    (mapcat (fn [[bk es]] (fitting-errors m-type m-get fits? (m-get schema bk nil) es (inc d) k))
            (group-by #(get (:path %) d) errors))
    (when (and (fits? schema k) (not-any? (comp empty? :in) errors))
      [errors])))

(defn- extra-key? [error] (= :malli.core/extra-key (:type error)))

(defn- key-error-fn
  "The :key-error of `key-schema`, (fn [k]) ->
   - nil when `k` passes `key-schema`;
   - {::schema/undeclared why} when no branch fits `k` with every map key
     declared, `why` naming the map keys it does not declare, or nil;
   - else the humanized errors of the branch that fits `k`."
  [m-explainer humanize m-type m-get m-properties key-schema]
  (let [explain (delay (m-explainer key-schema))
        shape-explainer (memoize m-explainer)
        fits? (fn [schema k]
                (let [shape (some-> schema m-properties :key-shape)]
                  (or (nil? shape) (nil? ((shape-explainer shape) k)))))
        why (fn [explanation es] (humanize (assoc explanation :errors es)))]
    (fn [k]
      (when-let [{:keys [schema errors] :as explanation} (@explain k)]
        (let [fitting (fitting-errors m-type m-get fits? schema errors 0 k)]
          (if-let [es (first (remove #(some extra-key? %) fitting))]
            (why explanation es)
            {::schema/undeclared (some->> (first fitting) (filter extra-key?) (why explanation))}))))))

(defn- make-malli-rule
  "Create a schema rule for Malli schemas."
  [m-schema? m-type m-children m-entries m-properties m-explainer humanize m-deref-all m-get]
  (letfn [(alternatives [s] (if-let [es (m-entries s)] (map second es) (m-children s)))
          (elements [s] (let [s (m-deref-all s)]
                          (if (regex-types (m-type s)) (mapcat elements (alternatives s)) [s])))]
    (fn malli-rule [s]
      (when (m-schema? s)
        (let [s (m-deref-all s)
              t (m-type s)
              props (m-properties s)]
          (case t
            ;; Map entries are [k schema] - extract key and schema (last element)
            :map (let [em (into {} (map (fn [e] [(first e) (last e)]) (m-entries s)))]
                   (cond-> {:type :map}
                     (or (seq em) (:closed props))
                     (assoc :child-schema #(get em %) :valid-keys (set (keys em)))))
            :tuple {:type :seq :positional? true :child-schema #(nth (m-children s) % nil)}
            (:vector :sequential :set :seqable :every)
            (let [cs (m-children s)
                  ilookup (:ilookup props)]
              (cond-> {:type :seq
                       :child-schema (when (seq cs) (constantly (first cs)))
                       :indexed-lookup? ilookup}
                (and ilookup (not (true? ilookup)))
                (assoc :key-error (key-error-fn m-explainer humanize m-type m-get m-properties ilookup))))
            :map-of (let [[k v] (m-children s)]
                      {:type :map
                       :child-schema (constantly v)
                       :key-error (key-error-fn m-explainer humanize m-type m-get m-properties k)})
            :maybe (when-let [inner (first (m-children s))] (malli-rule inner))
            (:or :orn :multi) (schema/union-info (alternatives s))
            ;; A child that declares no keys or elements, such as [:fn ...], adds none
            :and (let [cs (remove #(= :any (schema/infer-schema-type %)) (m-children s))
                       declaring (filter #(some (schema/get-schema-info %) [:valid-keys :child-schema :key-error]) cs)]
                   (if (seq cs) (schema/union-info (or (seq declaring) cs)) {:type :any}))
            :enum {:type (let [ts (set (map schema/infer-value-type (m-children s)))]
                           (if (= 1 (count ts)) (first ts) :leaf))}
            := {:type (schema/infer-value-type (first (m-children s)))}
            (if (regex-types t)
              {:type :seq :child-schema (constantly (schema/union-of (distinct (elements s))))}
              {:type (get type-mapping t :unknown)})))))))

(defn- wire-form
  "Schema `form` as data: `fn` for each function, and the source string of
   each regex, which :re takes too."
  [form]
  (walk/prewalk #(cond
                   (fn? %) 'fn
                   (instance? #?(:cljs js/RegExp :default (class #"")) %) #?(:cljs (.-source %) :default (str %))
                   :else %)
                form))

^:rct/test
(comment
  (wire-form [:map [:a [:fn {:error/message "odd"} odd?]] [:b [:re #"a+"]]])
  ;=> '[:map [:a [:fn {:error/message "odd"} fn]] [:b [:re "a+"]]]
  )

;; CLJ: runtime detection (optional dependency)
#?(:clj
   (let [malli-available? (try (require 'malli.core) true (catch Exception _ false))]
     (when malli-available?
       (let [m-schema? @(requiring-resolve 'malli.core/schema?)
             m-form @(requiring-resolve 'malli.core/form)
             schema-class (Class/forName "malli.core.Schema")]
         ;; Register schema rule for pattern matching
         (schema/register-schema-rule!
          (make-malli-rule
           m-schema?
           @(requiring-resolve 'malli.core/type)
           @(requiring-resolve 'malli.core/children)
           @(requiring-resolve 'malli.core/entries)
           @(requiring-resolve 'malli.core/properties)
           @(requiring-resolve 'malli.core/explainer)
           @(requiring-resolve 'malli.error/humanize)
           @(requiring-resolve 'malli.core/deref-all)
           @(requiring-resolve 'malli.util/get)))
         ;; Extend Wireable for serialization if collection is available
         (when (try (require 'sg.flybot.pullable.collection) true (catch Exception _ false))
           (let [wireable-protocol @(requiring-resolve 'sg.flybot.pullable.collection/Wireable)]
             (extend schema-class
               wireable-protocol
               {:->wire (comp wire-form m-form)})))))))

;; CLJS: malli required at compile time via ns :require
;; Note: Wireable extension for CLJS should be done in the consuming project
;; that has both malli and collection as dependencies
#?(:cljs
   (schema/register-schema-rule!
    (make-malli-rule m/schema? m/type m/children m/entries m/properties
                     m/explainer me/humanize m/deref-all mu/get)))
