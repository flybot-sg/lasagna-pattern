(ns ^:no-doc sg.flybot.pullable.collection.malli
  "Malli validation of mutation input. Requires metosin/malli."
  (:require [malli.core :as m]
            [malli.error :as me]
            [sg.flybot.pullable.collection :as coll]))

(def ^:private write-shapes
  "The [query value] shape of each write `coll/write-op` names."
  {:create (m/schema [:tuple :nil :map])
   :update (m/schema [:tuple :map :map])
   :delete (m/schema [:tuple :map :nil])})

(defn write-key-schema
  "Malli schema of the [query value] writes `schemas` allow. `:create`
   allows a create. `:query` with `:update` allows an update. `:query` with
   `:delete true` allows a delete. Each allowed write is an :orn branch
   named after its op, with the shape of its write as :key-shape. Throws
   when `schemas` allows no write."
  [{:keys [query create update delete] :as schemas}]
  (let [branch (fn [op q v] [op [:tuple {:key-shape (write-shapes op)} q v]])
        branches (cond-> []
                   create             (conj (branch :create :nil create))
                   (and query update) (conj (branch :update query update))
                   (and query delete) (conj (branch :delete query :nil)))]
    (when (empty? branches)
      (throw (ex-info "No write allowed: give :create, :query and :update, or :query and :delete true"
                      {:schemas schemas})))
    (m/schema (into [:orn] branches))))

(defn lookup-key-schema
  "Malli schema of the keys `coll/lookup-key` takes: a read key `read-key`
   allows, or a write `schemas` allows, as in `write-key-schema`. The read
   branch refuses any key with the shape of a write. Use it as the :ilookup
   of a collection schema, or as the key of a :map-of."
  [read-key schemas]
  (m/schema [:or
             [:and read-key [:not (into [:or] (vals write-shapes))]]
             (write-key-schema schemas)]))

(defn- refusal
  "Why `explainers` refuse the write [q value], or nil."
  [explainers q value]
  (let [op (coll/write-op q value)]
    (if-let [explain (explainers op)]
      (some-> (explain [q value]) me/humanize pr-str)
      (str (name op) " is not allowed"))))

(defn validated
  "Wrap `target` to check each write with `(write-key-schema schemas)`.
   `target` runs only the writes the schema allows. Any other write returns
   `(coll/error :invalid-mutation <humanized>)`. Wrap outermost, so the
   check sees the raw client input."
  [target schemas]
  (let [explainers (into {}
                         (map (fn [[op _ schema]] [op (m/explainer schema)]))
                         (m/children (write-key-schema schemas)))]
    (coll/wrap-mutable target
                       (fn [inner q value]
                         (if-let [message (refusal explainers q value)]
                           (coll/error :invalid-mutation message)
                           (coll/mutate! inner q value))))))
