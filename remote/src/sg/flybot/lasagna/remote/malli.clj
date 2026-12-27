(ns sg.flybot.lasagna.remote.malli
  "What a Malli schema lets a client do. Requires metosin/malli."
  (:require [clojure.set :as set]
            [clojure.walk :as walk]
            [malli.core :as m]
            [malli.util :as mu]
            [sg.flybot.lasagna.pattern.malli :as pm]
            [sg.flybot.lasagna.pattern.schema :as ps])
  (:import (sg.flybot.lasagna.pattern.schema Schema)))

(def ^:private registry
  "The served form has the symbol `fn` for a function, so a :fn takes any value."
  (merge (m/default-schemas) (mu/schemas)
         {:fn (m/-simple-schema {:type :fn :pred any? :min 1 :max 1})}))

(def ^:private unions #{:or :orn :maybe :multi :and})

(defn- info
  "The info of Malli schema `s`."
  [s]
  (ps/get-schema-info (pm/schema s)))

(defn- open?
  "Whether `s` declares no fields or items, so any pass."
  [s]
  (let [{:keys [type child-schema]} (info s)]
    (and (not (unions (m/type s))) (#{:any :map :seq} type) (not child-schema))))

(defn- children
  "[step schema] of each schema under `s`. `step` is a key, :* for an item, or
   nil for the same data."
  [s]
  (let [t  (m/type s)
        cs (or (seq (map val (m/entries s))) (filter m/schema? (m/children s)))]
    (cond
      (= :map t)    (m/entries s)
      (= :map-of t) [[:* (second cs)]]
      (unions t)    (map #(vector nil %) cs)
      (open? s)     nil
      :else         (map #(vector :* %) cs))))

(defn- tree
  "{:path :schema :writes? :nodes} of `s`, where `:nodes` has the same for each
   schema under it. `:writes?` is false under a list or a :multi, where no write
   runs. Enters a recursive schema once."
  ([s] (tree s [] true #{}))
  ([s path writes? seen]
   (let [s (m/deref-all s), t (m/type s), form (m/form s)]
     (when-not (seen form)
       {:path path :schema s :writes? writes?
        :nodes (keep (fn [[step child]]
                       (tree child
                             (cond-> path (some? step) (conj step))
                             (and writes? (contains? #{:map :map-of :or :orn :maybe :and} t))
                             (conj seen form)))
                     (children s))}))))

(defn- nodes
  "The nodes of the `tree` of `s`. Of an :and, those that are not open, or the
   first one when all are."
  [s]
  (tree-seq :nodes
            (fn [{:keys [schema nodes]}]
              (if (= :and (m/type schema))
                (or (seq (remove (comp open? :schema) nodes)) (take 1 nodes))
                nodes))
            (tree s)))

(defn- allowed
  "{path ops} of tree `node`, where `(ops node)` is what a client can do at a
   node. An :and allows only what each of its schemas does."
  [ops {:keys [path schema nodes] :as node}]
  (let [t (m/type schema)]
    (apply merge-with
           (if (= :and t) set/intersection set/union)
           (when-not (unions t) {path (ops node)})
           (map #(allowed ops %) nodes))))

(defn- loosen
  "Key schema `s` where the schema of a map takes any map, so that the
   `sample-keys` tell what it takes."
  [s]
  (m/walk s
          (fn [s _ children _]
            (case (m/type s)
              (:map :map-of map?) (m/schema :map)
              :not                (m/schema :any)
              :multi              (m/schema (into [:or] (map last) children))
              (:enum :=)          (m/schema (into [:enum nil] (map #(walk/postwalk (fn [v] (if (map? v) {} v)) %)) children))
              (if (m/-ref-schema? s) (first children) (m/-set-children s children))))
          {::m/walk-refs true ::m/walk-schema-refs true}))

(def ^:private sample-keys
  "A key of each operation, for a key schema that `loosen` returned."
  {:read {} :create [nil {}] :update [{} {}] :delete [{} nil]})

(defn- key-ops
  "What a client can do with the keys of a :map-of with key schema `s`."
  [s]
  (get (allowed (fn [{:keys [schema]}]
                  (let [valid? (m/validator (loosen schema))]
                    (or (not-empty (set (keep (fn [[op k]] (when (valid? k) op)) sample-keys)))
                        #{:read})))
                (tree s))
       []))

(defn- ops
  "What a client can do at a node."
  [{:keys [schema writes?]}]
  (let [found (cond
                (= :map-of (m/type schema))    (key-ops (first (m/children schema)))
                (= :any (:type (info schema))) (conj (set (keys sample-keys)) :list)
                (= :seq (:type (info schema))) #{:list}
                (open? schema)                 (keys sample-keys))]
    (into #{} (if writes? identity (filter #{:list :read})) found)))

(defn- takes-more?
  "Whether a value of `s` can have a key that `s` does not name."
  [s]
  (or (open? s)
      (= :map-of (m/type s))
      (and (= :map (m/type s)) (not (:closed (m/properties s))))))

(defn- mixed-paths
  "The paths with a :map-of in a branch of :multi `s`, where another branch has
   something else."
  [s]
  (let [branches (for [[_ branch] (children s)]
                   (update-vals (group-by :path (nodes branch)) #(set (map :schema %))))]
    (for [path (distinct (mapcat keys branches))
          :let [found (keep #(get % path) branches)]
          :when (and (apply not= (map #(set (map m/form %)) found))
                     (some #(= :map-of (m/type %)) (mapcat seq found)))]
      path)))

(defn- warnings
  "{:path :form :problem} of each thing that is too open at a node."
  [{:keys [path schema]}]
  (concat
   (when (open? schema)
     [{:path path :form (m/form schema) :problem "every field passes"}])
   (case (m/type schema)
     :map-of (for [{s :schema} (nodes (first (m/children schema))) :when (takes-more? s)]
               {:path path :form (m/form s) :problem "a client can send fields that this schema does not declare, and the collection receives them"})
     :multi  (for [p (mixed-paths schema)]
               {:path (into path p) :form (m/form schema) :problem "the branches of the :multi differ here: a lookup reads the fields of all"})
     nil)))

(defn scan
  "What `schema`, a sg.flybot.lasagna.pattern.malli/schema, lets a client do.
   For the REPL or a test:
   - `:allowed` {path ops}, for each path where a client can send a key. `ops`
     is a set of :list, :read, :create, :update and :delete.
   - `:warnings` [{:path :form :problem}], what is too open. A correct schema
     can have some.
   A path holds the keys of the maps, and :* for an item of a collection. A
   recursive schema has its first path only. A :map-of has no :list, but a
   client reads the whole of a plain map or a `coll/lookup` under it.

   This test fails when a change of the schema allows a new delete:
     (is (= {[:posts] #{:list :read :create}} (:allowed (scan schema))))"
  [schema]
  (when-not (instance? Schema schema)
    (throw (ex-info "scan takes one pm/schema (sg.flybot.lasagna.pattern.malli/schema) around the whole API" {:schema schema})))
  (let [s (m/schema (ps/form schema) {:registry registry})]
    {:allowed  (into {} (remove (comp #{#{} #{:list}} val)) (allowed ops (tree s)))
     :warnings (into [] (comp (mapcat warnings) (distinct)) (nodes s))}))

^:rct/test
(comment
  (def by-id [:map {:closed true} [:id :int]])
  (def input [:map {:closed true} [:title :string]])
  (def post [:map [:id :int] [:title :string] [:tags [:vector :string]]])
  (defn posts [k] [:map [:posts [:or [:vector post] [:map-of k post]]]])
  (defn found [s] (map (juxt :path :form) (:warnings (scan (pm/schema s)))))

  ;; a list and its keys. A list alone has no entry
  (scan (pm/schema (conj (posts [:or by-id [:tuple :nil input]]) [:users [:vector post]])))
  ;=> {:allowed {[:posts] #{:list :read :create}} :warnings []}

  ;; an open item is apart from its collection, and nothing under a list takes a write
  (:allowed (scan (pm/schema [:map [:a [:map-of by-id :map]] [:b [:vector [:map [:c :any]]]]])))
  ;=> {[:a] #{:read} [:a :*] #{:read :create :update :delete} [:b :* :c] #{:list :read}}

  ;; what a key schema takes, whatever its form
  (map #(get-in (scan (pm/schema [:map-of % post])) [:allowed []])
       [[:vector [:maybe by-id]] [:enum [nil {:title "a"}] {:id 1}] [:not :int] [:tuple :int :int]
        [:and [:tuple by-id [:multi {:dispatch :title} ["a" input]]] [:fn some?]]
        [:schema {:registry {::id by-id}} [:tuple [:ref ::id] :nil]]])
  ;=> [#{:create :update :delete} #{:read :create} #{:read :create :update :delete} #{:read} #{:update} #{:delete}]

  ;; a recursive schema
  (scan (pm/schema [:schema {:registry {::node [:map [:kids [:map-of by-id [:ref ::node]]]]}} ::node]))
  ;=> {:allowed {[:kids] #{:read}} :warnings []}

  ;; every field passes
  (found [:map [:a [:or :map post]] [:b [:maybe 'any?]] [:c [:and :map [:fn map?]]] [:d 'vector?]
          [:e [:and post [:fn map?]]] [:f [:map {:closed true}]]])
  ;=> '[[[:a] :map] [[:b] any?] [[:c] :map] [[:d] vector?]]

  ;; a sent map that is not closed, a check of no field, a map of any key, at any depth
  (map (comp #(map second %) found posts)
       [by-id [:map [:id :int]] [:tuple :nil [:map {:close true} [:title :string]]] [:tuple by-id [:and input [:fn some?]]]
        [:tuple :nil [:map {:closed true} [:meta [:vector :any]] [:extra [:map-of :keyword :string]]]]])
  ;=> [[] [[:map [:id :int]]] [[:map {:close true} [:title :string]]] [] [:any [:map-of :keyword :string]]]

  ;; a :map-of in a :multi, when another branch has something else there
  (defn org [b] [:map [:org [:multi {:dispatch :type} [:a [:map [:posts [:map-of by-id post]]]] [:b b]]]])
  (map (comp #(map first %) found org)
       [[:map [:posts [:map-of by-id input]]] [:map [:posts [:vector input]]] [:map [:posts [:map-of by-id post]]] [:map [:n :int]]])
  ;=> [[[:org :posts]] [[:org :posts]] [] []]

  (scan {:posts (pm/schema (posts by-id))}) ;throws=>> {:error/message #"scan takes one pm/schema.*"}
  )
