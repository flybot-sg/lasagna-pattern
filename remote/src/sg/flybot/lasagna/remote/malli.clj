(ns sg.flybot.lasagna.remote.malli
  "What a Malli schema lets a client do. Requires metosin/malli."
  (:require [clojure.walk :as walk]
            [malli.core :as m]
            [sg.flybot.lasagna.pattern.malli :as pm]
            [sg.flybot.lasagna.pattern.schema :as ps]))

(def ^:private intersections #{:and :andn})

(def ^:private unions
  "The types whose schemas describe the same data."
  (into intersections [:or :orn :maybe :multi]))

(defn- open?
  "Whether `s` declares no fields or items, so any pass."
  [s]
  (let [{:keys [type child-schema]} (ps/get-schema-info (pm/schema s))]
    (and (not (unions (m/type s))) (#{:any :map :seq} type) (not child-schema))))

(defn- children
  "[steps schema] of each schema under `s`. `steps` is [key], [:*] for an item,
   or [] for the same data, as for the other keys of a :map."
  [s]
  (let [t  (m/type s)
        cs (or (seq (map val (m/entries s))) (filter m/schema? (m/children s)))]
    (cond
      (= :map t)    (map (fn [[k child]] [(if (= ::m/default k) [] [k]) child]) (m/entries s))
      (= :map-of t) [[[:*] (second cs)]]
      (unions t)    (map #(vector [] %) cs)
      (open? s)     nil
      :else         (map #(vector [:*] %) cs))))

(defn- tree
  "{:path :schema :nodes} of `s`, where `:nodes` has the same for each schema
   under it. Enters a recursive schema once."
  ([s] (tree s [] #{}))
  ([s path seen]
   (let [s (m/deref-all s), form (m/form s)]
     (when-not (seen form)
       {:path path :schema s
        :nodes (keep (fn [[steps child]]
                       (tree child (into path steps) (conj seen form)))
                     (children s))}))))

(defn- nodes
  "The nodes of the `tree` of `s`. Of an :and or :andn, those that are not
   open, or the first one when all are."
  [s]
  (tree-seq :nodes
            (fn [{:keys [schema nodes]}]
              (if (intersections (m/type schema))
                (or (seq (remove (comp open? :schema) nodes)) (take 1 nodes))
                nodes))
            (tree s)))

(def ^:private sample-keys
  "A key of each operation, for a key schema that `loosen-key` returned."
  {:read {} :create [nil {}] :update [{} {}] :delete [{} nil]})

(defn- loosen
  "Schema `s` of a part of a key, where the schema of a map takes any map. One
   that may call a function on the map takes any value, and so does a reference
   inside itself."
  [s]
  (m/walk s
          (fn step [s _ children {::keys [seen] :as options}]
            (let [t (m/type s)]
              (cond
                (m/-ref-schema? s)
                (let [target (m/deref-all s), form (m/form target)]
                  (m/schema (if (seen form) :any [:schema (m/walk target step (update options ::seen conj form))])))
                (#{:map :map-of 'map?} t) (m/schema :map)
                (= :multi t)              (m/schema (into [:or] (map last) children))
                (#{:enum :=} t)           (m/schema (into [:enum nil] (map #(walk/postwalk (fn [v] (if (map? v) {} v)) %)) children))
                (#{'pos? 'neg? 'zero?} t) (m/schema :int)
                (or (#{:fn :not} t)
                    (not (contains? (m/default-schemas) t))) (m/schema :any)
                :else                     (m/-set-children s children))))
          {::seen #{}}))

(defn- loosen-key
  "Key schema `s`, so that the `sample-keys` tell what it takes. A schema that
   takes none of them, such as :keyword, takes the one of a read."
  [s]
  (let [s     (m/deref-all s)
        loose (if (unions (m/type s))
                (m/schema (into [(if (intersections (m/type s)) :and :or)] (map (comp loosen-key second)) (children s)))
                (loosen s))]
    (if (some (m/validator loose) (vals sample-keys))
      loose
      (m/schema [:or loose :map]))))

(defn- part
  "The part of `info` that a value of `kind`, :map or :seq, meets, or nil."
  [info kind]
  (let [part (ps/narrow info kind)]
    (when (#{kind :any} (:type part)) part)))

(defn- place
  "Where a pattern meets `schema`. No write runs under a list, nor under a key
   whose schema depends on the value."
  [schema writes?]
  {:info (ps/get-schema-info schema) :writes? writes?})

(defn- places-under
  "The places that `step`, a key or :*, leads to from a place. A write can go
   below the key of a read only."
  [step {:keys [info writes?]}]
  (let [child-of #(or (:child-schema %) (constantly :any))
        m        (part info :map)
        l        (part info :seq)]
    (for [[schema writes?]
          (concat
           (when m
             (for [[op k] (if (= :* step) sample-keys {:read step})
                   :when (not (ps/key-problem m k))]
               [((child-of m) k) (and writes? (= :read op) (not (ps/by-value? info k)))]))
           (when (and l (= :* step))
             (map #(vector ((child-of l) %) false)
                  (if (:positional? l) (take-while (child-of l) (range)) [0]))))
          :when schema]
      (place schema writes?))))

(defn- ops
  "What a client can do at a place."
  [{:keys [info writes?]}]
  (let [m   (part info :map)
        ran (when m (remove (fn [[_ k]] (ps/key-problem m k)) sample-keys))]
    (concat (when (part info :seq) [:list])
            (if (and (empty? ran) (:key-error m))
              [:read]
              (for [[op k] ran :when (or (= :read op) (and writes? (not (ps/by-value? info k))))] op)))))

(defn- allowed
  "{path ops} of `s`, as the info that `remote` checks a pattern with tells."
  [s]
  (let [root (place (pm/schema-with loosen-key s) true)]
    (into {}
          (for [path (distinct (map :path (tree-seq :nodes :nodes (tree s))))
                :let [found (reduce (fn [places step] (distinct (mapcat #(places-under step %) places))) [root] path)
                      ops   (into #{} (mapcat ops) found)]
                :when (seq ops)]
            [path ops]))))

(defn- takes-more?
  "Whether a value of `s`, in the key of an item, can have a key that `s` does
   not name. When the item hides something, as `hidden` tells, a :map takes
   no such key. Of a :map with a schema for its other keys, that schema tells."
  [s hidden]
  (or (open? s)
      (= :map-of (m/type s))
      (and (= :map (m/type s)) (not hidden) (not (:closed (m/properties s))) (not (m/default-schema s)))))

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

(defn- form
  "Malli schema `s` as plain data."
  [s]
  (ps/form (pm/schema s)))

(defn- warnings
  "{:path :form :problem} of each thing that is too open at a node."
  [{:keys [path schema]}]
  (concat
   (when (open? schema)
     [{:path path :form (form schema) :problem "every field passes"}])
   (case (m/type schema)
     :map-of (for [[k item] [(m/children schema)]
                   :let [hidden (ps/hides? (pm/schema item))]
                   {s :schema} (nodes k)
                   :when (takes-more? s hidden)]
               {:path path :form (form s) :problem "a client can send fields that this schema does not declare, and the collection receives them"})
     :multi  (for [p (mixed-paths schema)]
               {:path (into path p) :form (form schema) :problem "the branches of the :multi differ here: a lookup reads the fields of all"})
     nil)))

(defn scan
  "What `schema`, a sg.flybot.lasagna.pattern.malli/schema, lets a client do.
   For the REPL or a test:
   - `:allowed` {path ops}, `ops` a set of :list, :read, :create, :update and
     :delete. It leaves out the fields of a plain map, which a client reads.
   - `:warnings` [{:path :form :problem}], what is too open. A correct schema
     can have some.
   A path holds the keys of the maps, and :* for an item of a collection. A
   recursive schema is entered once: its deeper paths are not listed. A :map-of
   has no :list, but a client reads the whole of a plain map or a `coll/lookup`
   under it.

   This test fails when a change of the schema allows a new list or delete:
     (is (= {[:posts] #{:list :read :create}} (:allowed (scan schema))))"
  [schema]
  (let [s (::pm/schema (ps/get-schema-info schema))]
    (when-not s
      (throw (ex-info "scan takes one pm/schema (sg.flybot.lasagna.pattern.malli/schema) around the whole API" {:schema schema})))
    {:allowed  (allowed s)
     :warnings (into [] (comp (mapcat warnings) (distinct)) (nodes s))}))

^:rct/test
(comment
  (require '[malli.util :as mu])

  (def by-id [:map {:closed true} [:id :int]])
  (def input [:map {:closed true} [:title :string]])
  (def post [:map [:id :int] [:title :string] [:tags [:vector :string]]])
  (defn posts [k] [:map [:posts [:or [:vector post] [:map-of k post]]]])
  (defn found [s] (map (juxt :path :form) (:warnings (scan (pm/schema s)))))

  ;; a list and its keys, and each list in an item
  (scan (pm/schema (conj (posts [:or by-id [:tuple :nil input]]) [:users [:vector post]])))
  ;=>
  {:allowed  {[:posts] #{:list :read :create} [:posts :* :tags] #{:list}
              [:users] #{:list} [:users :* :tags] #{:list}}
   :warnings []}

  ;; an open item is apart from its collection, and nothing under a list takes a write
  (:allowed (scan (pm/schema [:map [:a [:map-of by-id :map]] [:b [:vector [:map [:c :any]]]]])))
  ;=> {[:a] #{:read} [:a :*] #{:read :create :update :delete} [:b] #{:list} [:b :* :c] #{:list :read}}

  ;; a write goes below the key of a read only, each position of a tuple is an item
  (:allowed (scan (pm/schema [:map [:a [:map-of [:tuple by-id :nil] [:map [:b [:map-of :any post]]]]]
                              [:t [:tuple :int [:vector :int]]]])))
  ;=> {[:a] #{:delete} [:a :* :b] #{:read} [:a :* :b :* :tags] #{:list} [:t] #{:list} [:t :*] #{:list}}

  ;; a list in a list, not one list
  (:allowed (scan (pm/schema [:* [:schema [:cat :int [:map-of by-id :int]]]])))
  ;=> {[] #{:list} [:*] #{:list} [:* :*] #{:read}}

  ;; the fields of each map of a :merge, and a recursive one
  (:allowed (scan (pm/schema (m/schema [:schema {:registry {::node [:merge
                                                                    [:map [:a [:map-of by-id :int]]]
                                                                    [:map [:kids [:map-of [:tuple by-id :nil] [:ref ::node]]]]]}}
                                        ::node]
                                       {:registry (merge (m/default-schemas) (mu/schemas))}))))
  ;=> {[:a] #{:read} [:kids] #{:delete}}

  ;; a key that two schemas refuse in turn: another key may pass both
  (:allowed (scan (pm/schema [:and [:map-of [:tuple :int :int] :int] [:map-of [:vector :any] :int]])))
  ;=> {[] #{:read}}

  ;; the other keys of a map are at its path, and an :andn is an :and
  (:allowed (scan (pm/schema [:map [:a [:map [:n [:vector :int]] [::m/default [:map-of by-id post]]]]
                              [:b [:andn [:x [:map-of [:andn [:k by-id]] :int]] [:y :map]]]])))
  ;=> {[:a] #{:read} [:a :n] #{:list} [:a :* :tags] #{:list} [:b] #{:read}}

  ;; a write runs under a key that the map declares, not under one that a :multi does
  (let [others [::m/default [:multi {:dispatch :type} [:org [:map [:b [:map-of [:tuple :nil input] :int]]]]]]
        api    [:map [:a [:map-of [:tuple :nil input] :int]] others]]
    (map (comp :allowed scan pm/schema) [api [:maybe api] [:multi {:dispatch :type} [:org api]]]))
  ;=> [{[:a] #{:create}} {[:a] #{:create}} {}]

  ;; nil is a key too
  (:allowed (scan (pm/schema [:map [nil [:vector :int]]]))) ;=> {[nil] #{:list}}

  ;; what a key schema takes, whatever its form
  (map #(get-in (scan (pm/schema [:map-of % post])) [:allowed []])
       [[:vector [:maybe by-id]] [:enum [nil {:title "a"}] {:id 1}] [:not :int] [:tuple :int :int]
        [:and [:tuple by-id [:multi {:dispatch :title} ["a" input]]] [:fn some?]]
        [:schema {:registry {::id by-id}} [:tuple [:ref ::id] :nil]] 'pos?])
  ;=> [#{:create :update :delete} #{:read :create} #{:read :create :update :delete} #{:read} #{:update} #{:delete} #{:read}]

  ;; a recursive schema
  (scan (pm/schema [:schema {:registry {::node [:map [:kids [:map-of by-id [:ref ::node]]]]}} ::node]))
  ;=> {:allowed {[:kids] #{:read}} :warnings []}

  ;; one that goes on where another branch has the same path
  (:allowed (scan (pm/schema [:schema {:registry {::node [:or
                                                          [:map-of [:or by-id [:tuple by-id :nil]] [:ref ::node]]
                                                          [:map-of by-id [:map-of by-id :int]]]}}
                              ::node])))
  ;=> {[] #{:read :delete} [:*] #{:read :delete} [:* :*] #{:read :delete}}

  ;; every field passes
  (found [:map [:a [:or :map post]] [:b [:maybe 'any?]] [:c [:and :map [:fn map?]]] [:d 'vector?]
          [:e [:and post [:fn map?]]] [:f [:map {:closed true}]] [:g [:andn [:x post] [:y [:fn map?]]]]
          [:h [:map [:id :int] [::m/default :any]]]])
  ;=> '[[[:a] :map] [[:b] any?] [[:c] :map] [[:d] vector?] [[:h] :any]]

  ;; a sent map that is not closed, when the item hides nothing
  (for [item [:map post]]
    (map #(map second (found [:map-of % item]))
         [by-id [:map [:id :int]] [:tuple :nil [:map {:close true} [:title :string]]] [:map [:id :int] [::m/default by-id]]]))
  ;=>
  [[[:map] [[:map [:id :int]] :map] [[:map {:close true} [:title :string]] :map] [:map]]
   [[] [] [] []]]

  ;; a check of no field, a map of any key, at any depth
  (map (comp #(map second %) found posts)
       [[:tuple by-id [:and input [:fn some?]]]
        [:tuple :nil [:map {:closed true} [:meta [:vector :any]] [:extra [:map-of :keyword :string]]]]
        [:map {:closed true} [:id :int] [::m/default :map]]])
  ;=> [[] [:any [:map-of :keyword :string]] [:map]]

  ;; a :map-of in a :multi, when another branch has something else there
  (defn org [b] [:map [:org [:multi {:dispatch :type} [:a [:map [:posts [:map-of by-id post]]]] [:b b]]]])
  (map (comp #(map first %) found org)
       [[:map [:posts [:map-of by-id input]]] [:map [:posts [:vector input]]] [:map [:posts [:map-of by-id post]]] [:map [:n :int]]])
  ;=> [[[:org :posts]] [[:org :posts]] [] []]

  ;; a :form is plain data
  (map (comp first second) (found [:map [:org [:multi {:dispatch #(:type %)}
                                               [:a [:map [:posts [:map-of by-id post]]]]
                                               [:b [:map [:posts [:map-of by-id input]]]]]]]))
  ;=> [:orn]

  (scan {:posts (pm/schema (posts by-id))}) ;throws=>> {:error/message #"scan takes one pm/schema.*"}
  )
