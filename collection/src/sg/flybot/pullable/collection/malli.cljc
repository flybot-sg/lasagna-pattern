(ns ^:no-doc sg.flybot.pullable.collection.malli
  "Malli schemas of lookup keys and writes, and Malli schemas as wire data.
   Requires metosin/malli."
  (:require [clojure.walk :as walk]
            [malli.core :as m]
            [malli.error :as me]
            [sg.flybot.pullable.collection :as coll]))

(defn- key-op
  "The operation lookup key `k` makes: a `coll/write-op`, or :read."
  [k]
  (if (coll/write-key? k) (apply coll/write-op k) :read))

(defn- key-schema
  "Malli schema of lookup keys, with `branches`, [op schema] pairs, and one
   for each write `writes` allows. Throws when it allows none."
  [branches {:keys [query create update delete] :as writes}]
  (let [allowed (cond-> []
                  create             (conj [:create [:tuple :nil create]])
                  (and query update) (conj [:update [:tuple query update]])
                  (and query delete) (conj [:delete [:tuple query :nil]]))]
    (when (empty? allowed)
      (throw (ex-info "No write allowed: give :create, :query and :update, or :query and :delete true"
                      {:writes writes})))
    (m/schema (-> [:multi {:dispatch key-op :error/message "not allowed"}]
                  (into branches)
                  (into allowed)))))

(defn lookup-key-schema
  "Malli schema of the keys `coll/lookup-key` takes: a read key `read-key`
   allows, or a write `writes` allows. `:create` allows a create. `:query`
   with `:update` allows an update. `:query` with `:delete true` allows a
   delete. Use it as the :ilookup of a collection schema, or as the key of a
   :map-of."
  [read-key writes]
  (key-schema [[:read read-key]] writes))

(defn validated
  "Wrap `target` to run only the writes `writes` allows, as in
   `lookup-key-schema`. Any other write returns
   `(coll/error :invalid-mutation <humanized>)`. Wrap outermost, so the
   check sees the raw client input."
  [target writes]
  (let [explain (m/explainer (key-schema [] writes))]
    (coll/wrap-mutable target
                       (fn [inner q value]
                         (if-let [explanation (explain [q value])]
                           (coll/error :invalid-mutation (pr-str (me/humanize explanation)))
                           (coll/mutate! inner q value))))))

(defn wire-form
  "`x`, a schema or data that holds schemas, as data a client can compile: an
   :orn for each :multi that dispatches with a function, the source string of
   each regex, and `fn` for any other function."
  [x]
  (walk/prewalk (fn [v]
                  (let [v (if (m/schema? v) (m/form v) v)]
                    (cond
                      (and (vector? v) (= :multi (first v)) (fn? (:dispatch (second v))))
                      (into [:orn (dissoc (second v) :dispatch)] (drop 2 v))
                      (fn? v) 'fn
                      (instance? #?(:cljs js/RegExp :default java.util.regex.Pattern) v)
                      #?(:cljs (.-source v) :default (str v))
                      :else v)))
                x))

;; CLJS has no class for every schema: call wire-form there
#?(:clj (extend-type malli.core.Schema
          coll/Wireable
          (->wire [schema] (wire-form schema))))
