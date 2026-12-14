(ns ^:no-doc sg.flybot.pullable.malli
  "Optional Malli schema integration. Require this namespace to enable.

   CLJ: Malli detected at runtime - works if malli is on classpath.
   CLJS: Requires malli in deps - add metosin/malli to your project.

   Usage:
     (require '[malli.core :as m])
     (require '[sg.flybot.pullable.malli])
     (compile-pattern '{:name ?n} {:schema (m/schema [:map [:name :string]])})

   {:ilookup key-form} and [:map-of key-schema _] check lookup keys."
  (:require [sg.flybot.pullable.schema :as schema]
            #?(:cljs [malli.core :as m])
            #?(:cljs [malli.error :as me])))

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

(defn- key-error-fn
  "(fn [k]) -> why `k` fails `key-schema`, or nil."
  [m-explainer humanize key-schema]
  (let [explain (delay (m-explainer key-schema))]
    (fn [k] (some-> (@explain k) humanize))))

(defn- make-malli-rule
  "Create a schema rule for Malli schemas."
  [m-schema? m-type m-children m-entries m-properties m-explainer humanize m-deref-all]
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
                (assoc :key-error (key-error-fn m-explainer humanize ilookup))))
            :map-of (let [[k v] (m-children s)]
                      {:type :map
                       :child-schema (constantly v)
                       :key-error (key-error-fn m-explainer humanize k)})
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
           @(requiring-resolve 'malli.core/deref-all)))
         ;; Extend Wireable for serialization if collection is available
         (when (try (require 'sg.flybot.pullable.collection) true (catch Exception _ false))
           (let [wireable-protocol @(requiring-resolve 'sg.flybot.pullable.collection/Wireable)]
             (extend schema-class
               wireable-protocol
               {:->wire (fn [this] (m-form this))})))))))

;; CLJS: malli required at compile time via ns :require
;; Note: Wireable extension for CLJS should be done in the consuming project
;; that has both malli and collection as dependencies
#?(:cljs
   (schema/register-schema-rule!
    (make-malli-rule m/schema? m/type m/children m/entries m/properties
                     m/explainer me/humanize m/deref-all)))
