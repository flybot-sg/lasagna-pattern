(ns ^:no-doc sg.flybot.pullable.collection.malli
  "Malli validation of mutation input. Requires metosin/malli."
  (:require [malli.core :as m]
            [malli.error :as me]
            [sg.flybot.pullable.collection :as coll]))

(def ^:private write-shapes
  "The [query value] shape of each write `coll/write-op` names."
  {:create [:tuple :nil :map]
   :update [:tuple :map :map]
   :delete [:tuple :map :nil]})

(defn write-key-schema
  "Malli schema of the [query value] writes `schemas` allow: a create with
   `:create`, an update with `:query` and `:update`, a delete with `:query`
   and `:delete true`. One branch per allowed write, named :create, :update
   and :delete, each with the shape of its write as :key-shape.
   `lookup-key-schema` puts it next to a read key."
  [{:keys [query create update delete] :as schemas}]
  (let [branch (fn [op q v] [op [:tuple {:key-shape (write-shapes op)} q v]])
        branches (cond-> []
                   create             (conj (branch :create :nil create))
                   (and query update) (conj (branch :update query update))
                   (and query delete) (conj (branch :delete query :nil)))]
    (when (empty? branches)
      (throw (ex-info "No write allowed: give :create, :query and :update, or :query and :delete true"
                      {:schemas schemas})))
    (into [:orn] branches)))

(defn lookup-key-schema
  "Malli key schema of the keys `coll/lookup-key` takes: a read by
   `read-key`, or a write `schemas` allows, as in `write-key-schema`. Give
   it as the :ilookup of a collection schema, or as the key of a :map-of, to
   check reads and writes before they run."
  [read-key schemas]
  [:or read-key (write-key-schema schemas)])

(defn validated
  "Wrap `target` so a write reaches it only when `(write-key-schema schemas)`
   allows [query value], on the branch `coll/write-op` picks. Otherwise returns
   {:error {:type :invalid-mutation :message <humanized>}}. Wrap outermost so
   it sees the raw client input."
  [target schemas]
  (let [explainers (into {}
                         (map (fn [[op _ schema]] [op (m/explainer schema)]))
                         (m/children (m/schema (write-key-schema schemas))))]
    (coll/wrap-mutable target
                       (fn [inner q value]
                         (let [op (coll/write-op q value)]
                           (if-let [message (if-let [explain (explainers op)]
                                              (some-> (explain [q value]) me/humanize pr-str)
                                              (str (name op) " is not allowed"))]
                             {:error {:type :invalid-mutation :message message}}
                             (coll/mutate! inner q value)))))))
