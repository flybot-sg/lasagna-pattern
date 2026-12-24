(ns ^:no-doc sg.flybot.lasagna.pattern.malli
  "Optional Malli schema integration. Require this namespace to enable.

   CLJ: Malli detected at runtime - works if malli is on classpath.
   CLJS: Requires malli in deps - add metosin/malli to your project.

   Usage:
     (require '[malli.core :as m])
     (require '[sg.flybot.lasagna.pattern.malli])
     (compile-pattern '{:name ?n} {:schema (m/schema [:map [:name :string]])})"
  (:require [sg.flybot.lasagna.pattern.schema :as schema]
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
  "The :key-error of `key-schema`, (fn [k]) ->
   - nil when `k` passes;
   - {::schema/undeclared why} when `key-schema` takes no key of this form or
     does not declare a map key in it, `why` naming those map keys, or nil;
   - else the humanized errors."
  [m-explainer humanize key-schema]
  (let [explain (delay (m-explainer key-schema))]
    (fn [k]
      (when-let [{:keys [errors] :as explanation} (@explain k)]
        (let [extra (filter #(= :malli.core/extra-key (:type %)) errors)]
          (cond
            (seq extra)                      {::schema/undeclared (humanize (assoc explanation :errors extra))}
            (some (comp empty? :in) errors)  {::schema/undeclared nil}
            :else                            (humanize explanation)))))))

(defn- make-malli-rule
  "Create a schema rule for Malli schemas."
  [m-schema? m-type m-children m-entries m-properties m-explainer humanize m-deref-all m-eval m-options]
  (letfn [(alternatives [s] (if-let [es (m-entries s)] (map second es) (m-children s)))
          (elements [s] (let [s (m-deref-all s)]
                          (if (regex-types (m-type s)) (mapcat elements (alternatives s)) [s])))
          (picker [s] (let [branches (into {} (map (juxt first second)) (m-entries s))
                            dispatch (m-eval (:dispatch (m-properties s)) (m-options s))]
                        (fn [v]
                          (try (get branches (dispatch v) (:malli.core/default branches))
                               (catch #?(:cljs :default :default Exception) _ nil)))))]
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
                ilookup (assoc :key-error (key-error-fn m-explainer humanize (if (true? ilookup) :map ilookup)))))
            :map-of (let [[k v] (m-children s)]
                      {:type :map
                       :child-schema (constantly v)
                       :key-error (key-error-fn m-explainer humanize k)})
            :maybe (when-let [inner (first (m-children s))] (malli-rule inner))
            (:or :orn) (schema/union-info (alternatives s))
            :multi (schema/tagged-info s (alternatives s) (picker s))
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
       (schema/register-schema-rule!
        (make-malli-rule
         @(requiring-resolve 'malli.core/schema?)
         @(requiring-resolve 'malli.core/type)
         @(requiring-resolve 'malli.core/children)
         @(requiring-resolve 'malli.core/entries)
         @(requiring-resolve 'malli.core/properties)
         @(requiring-resolve 'malli.core/explainer)
         @(requiring-resolve 'malli.error/humanize)
         @(requiring-resolve 'malli.core/deref-all)
         @(requiring-resolve 'malli.core/eval)
         @(requiring-resolve 'malli.core/options))))))

;; CLJS: malli required at compile time via ns :require
#?(:cljs
   (schema/register-schema-rule!
    (make-malli-rule m/schema? m/type m/children m/entries m/properties
                     m/explainer me/humanize m/deref-all m/eval m/options)))
