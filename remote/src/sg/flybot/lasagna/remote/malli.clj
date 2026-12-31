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
