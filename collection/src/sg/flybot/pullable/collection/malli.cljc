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

(defn lookup-key-schema
  "Malli schema of the keys `coll/lookup-key` takes. `schemas` has a key per
   operation, and refuses an operation it leaves out:

   - `:read`   schema of the query
   - `:create` schema of the value
   - `:update` [query value], a schema of each
   - `:delete` schema of the query

   Use it as the :ilookup of a collection schema, or as the key of a :map-of."
  [{:keys [read create update delete] :as schemas}]
  (let [branches (cond-> []
                   read   (conj [:read read])
                   create (conj [:create [:tuple :nil create]])
                   update (conj [:update (into [:tuple] update)])
                   delete (conj [:delete [:tuple delete :nil]]))]
    (when (empty? branches)
      (throw (ex-info "No operation allowed: give :read, :create, :update or :delete"
                      {:schemas schemas})))
    (m/schema (into [:multi {:dispatch key-op :error/message "not allowed"}] branches))))

(defn validated
  "Wrap `target` to run only the writes `schemas` allows, as in
   `lookup-key-schema`. Any other write returns
   `(coll/error :invalid-mutation <humanized>)`. Reads are not checked. Wrap
   outermost, so the check sees the raw client input."
  [target schemas]
  (let [explain (m/explainer (lookup-key-schema (dissoc schemas :read)))]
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
