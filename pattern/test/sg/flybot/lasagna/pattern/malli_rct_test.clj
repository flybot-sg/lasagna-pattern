(ns sg.flybot.lasagna.pattern.malli-rct-test
  "RCT blocks that need Malli. Outside src so rct-clr skips them."
  (:require [malli.core :as m]
            [malli.util :as mu]
            [sg.flybot.lasagna.pattern.impl :refer [compile-pattern vmr]]
            [sg.flybot.lasagna.pattern.malli :as pm]
            [sg.flybot.lasagna.pattern.schema :as schema]))

(defn- items
  "Schema of a list of `item`, and of an item for each key `k` takes."
  [k item]
  [:or [:vector item] [:map-of k item]])

^:rct/test
(comment
  ;; [:map-of K X] allows lookup patterns like {{:id 1} ?u}
  (def user [:map [:id :int] [:name :string]])

  ;; a :vector alone takes no lookup key
  ((juxt :matcher-type :reason)
   ((compile-pattern '{:users {{:id 1} ?u}} {:schema (pm/schema [:map [:users [:vector user]]])})
    (vmr {:users {{:id 1} {:id 1 :name "Alice"}}})))
  ;=> [:pattern "Schema violation: pattern :map vs schema :seq (the schema declares a list, no lookup by key)"]

  ;; With a :map-of - a lookup pattern compiles
  (compile-pattern '{:users {{:id 1} ?u}} {:schema (pm/schema [:map [:users (items :map user)]])})
  ;=>> fn?

  ;; Invalid field in the value pattern of a lookup returns failing matcher
  (let [m (compile-pattern '{:users {{:id 1} {:invalid ?x}}} {:schema (pm/schema [:map [:users (items :map user)]])})]
    m ;=>> fn?
    (:matcher-type (m (vmr {})))) ;=> :schema

  ;; Valid field in the value pattern of a lookup
  (compile-pattern '{:users {{:id 1} {:name ?n}}} {:schema (pm/schema [:map [:users (items :map user)]])})
  ;=>> fn?

  ;; Deeply nested: a lookup inside a lookup
  (compile-pattern '{:depts {{:id "eng"} {:members {{:id 1} ?member}}}}
                   {:schema (pm/schema [:map [:depts (items :map [:map [:id :string] [:members (items :map user)]])]])})
  ;=>> fn?
  )

^:rct/test
(comment
  (def keyed (pm/schema [:map [:users (items [:map {:closed true} [:id :int]] [:map [:id :int] [:name :string]])]]))

  (:vars ((compile-pattern '{:users {{:id 1} ?u}} {:schema keyed})
          (vmr {:users {{:id 1} {:id 1 :name "Alice"}}})))
  ;=> {'u {:id 1 :name "Alice"}}

  (:reason ((compile-pattern '{:users {{:id "1"} ?u}} {:schema keyed}) (vmr {})))
  ;=> "Invalid key: {:id [\"should be an integer\"]}"

  (:reason ((compile-pattern '{:users {{:id 1 :x 2} ?u}} {:schema keyed}) (vmr {})))
  ;=> "Key not in schema: {:x [\"disallowed key\"]}"

  (:reason ((compile-pattern '{:users {{:id "1"} {:name (?n :when string?)}}}
                             {:schema keyed})
            (vmr {})))
  ;=> "Invalid key: {:id [\"should be an integer\"]}"

  (:vars ((compile-pattern '{:users ?all} {:schema keyed}) (vmr {:users [1 2]})))
  ;=> {'all [1 2]}
  (:vars ((compile-pattern '{:users {{:id "1"} ?u}}
                           {:schema (pm/schema [:map [:users (items :map [:map [:id :int]])]])})
          (vmr {:users {{:id "1"} {:id 1}}})))
  ;=> {'u {:id 1}}

  ;; a key schema that is no schema fails with the schema, before any pattern
  (pm/schema [:map [:xs (items 42 :any)]])
  ;throws=>> {:error/message ":malli.core/invalid-schema"}

  (def by-id (pm/schema [:map [:history [:map-of [:map {:closed true} [:id :int]]
                                        [:map [:title :string]]]]]))

  (:vars ((compile-pattern '{:history {{:id 1} ?v}} {:schema by-id})
          (vmr {:history {{:id 1} {:title "t"}}})))
  ;=> {'v {:title "t"}}
  (:reason ((compile-pattern '{:history {{:id "1"} ?v}} {:schema by-id}) (vmr {})))
  ;=> "Invalid key: {:id [\"should be an integer\"]}"
  (:reason ((compile-pattern '{:history {{:id 1} {:bogus ?x}}} {:schema by-id}) (vmr {})))
  ;=> "Key :bogus not in schema"

  ;; a key takes only the fields that its schema lists, :closed or not
  (:reason ((compile-pattern '{{:id 1 :pw "s"} ?v} {:schema (pm/schema [:map-of [:map [:id :int]] [:map [:title :string]]])}) (vmr {})))
  ;=> "Key not in schema: {:pw [\"disallowed key\"]}"

  ;; a key schema by form: a wrong value is :pattern, an undeclared map key or
  ;; a form with no branch is :schema
  (def by-form (pm/schema [:map [:xs (items [:multi {:dispatch map?} [true [:map {:closed true} [:id :int]]]] :any)]]))
  (map #((juxt :matcher-type :reason) ((compile-pattern {:xs {% '?x}} {:schema by-form}) (vmr {})))
       [{:id "1"} {:id 1 :v 2} [1]])
  ;=>
  [[:pattern "Invalid key: {:id [\"should be an integer\"]}"]
   [:schema "Key not in schema: {:v [\"disallowed key\"]}"]
   [:schema "Key not in schema"]]

  ;; an :or of keys: a wrong value is :pattern, a nil that no alternative takes
  ;; there, or a value in place of a nil, is :schema
  (def by-id-or-new
    (pm/schema [:map [:xs [:map-of [:or [:map {:closed true} [:id :int]]
                                   [:tuple :nil [:and [:map {:closed true} [:n :string]]
                                                 [:fn {:error/message "no blank"} #(not= "" (:n %))]]]]
                          :any]]]))
  (map #((juxt :matcher-type :reason) ((compile-pattern {:xs {% '?x}} {:schema by-id-or-new}) (vmr {:xs {}})))
       [{:id "1"} [nil {:n 1}] [nil {:n ""}] [nil {:n "a" :v 2}] [{:id 1} {:n "a"}] [{:id 1} nil]])
  ;=>
  [[:pattern "Invalid key: {:id [\"should be an integer\"]}"]
   [:pattern "Invalid key: [nil {:n [\"should be a string\"]}]"]
   [:pattern "Invalid key: [nil [\"no blank\"]]"]
   [:schema "Key not in schema: [nil {:v [\"disallowed key\"]}]"]
   [:schema "Key not in schema"]
   [:schema "Key not in schema"]]

  ;; a wrong value in a :tuple key
  (:reason ((compile-pattern '{:xs {["a" 1] ?x}}
                             {:schema (pm/schema [:map [:xs [:map-of [:tuple :int :int] :any]]])})
            (vmr {})))
  ;=> "Invalid key: [[\"should be an integer\"]]"

  ;; a key that a function of the schema throws for is refused
  (map #(:reason ((compile-pattern {% '?x} {:schema (pm/schema [:map-of 'pos? :any])}) (vmr {}))) [1 -1 "a"])
  ;=> [nil "Key -1 not in schema" "Key not in schema"]

  ;; a :map key schema takes a map
  (map #(:matcher-type ((compile-pattern {:users {% '?u}} {:schema (pm/schema [:map [:users (items :map :any)]])})
                        (vmr {:users {}})))
       [{:id 1} [nil {:id 1}]])
  ;=> [nil :schema]

  ;; Results are trimmed: each value of a :map-of and an element from a lookup,
  ;; each element of a :set
  ((juxt :val :vars) ((compile-pattern '{:users {{:id 1} ?u}} {:schema keyed})
                      (vmr {:users {{:id 1} {:id 1 :name "A" :age 30}}})))
  ;=> [{:users {{:id 1} {:id 1 :name "A"}}} {'u {:id 1 :name "A"}}]
  (:vars ((compile-pattern '{:history ?h} {:schema by-id})
          (vmr {:history {{:id 1} {:title "t" :draft "d"}}})))
  ;=> {'h {{:id 1} {:title "t"}}}
  (:vars ((compile-pattern '{:tags ?t}
                           {:schema (pm/schema [:map [:tags [:set [:map [:name :string]]]]])})
          (vmr {:tags #{{:name "a" :id 1}}})))
  ;=> {'t #{{:name "a"}}}

  ;; A Malli :tuple trims each element to the schema at its position
  (:vars ((compile-pattern '[?x ?rest*]
                           {:schema (pm/schema [:tuple [:map [:a :int]] [:map [:b :int]]])})
          (vmr [{:a 1 :z 0} {:b 2 :z 0}])))
  ;=> '{x {:a 1} rest ({:b 2})}

  ;; References resolve before trimming: :ref, a registry key, :merge
  (def registry (merge (m/default-schemas) (mu/schemas) {::a [:map [:a :int]]}))
  (mapv #(:val ((compile-pattern '{} {:schema (pm/schema (m/schema % {:registry registry}))})
                (vmr {:a 1 :b 2 :z 0})))
        [[:ref ::a] ::a [:merge ::a [:map [:b :int]]]])
  ;=> [{:a 1} {:a 1} {:a 1 :b 2}]

  ;; a name has the meaning of the registry around it
  (:val ((compile-pattern '?x {:schema (pm/schema [:schema {:registry {::n [:map [:a :int]] ::m [:map [:k [:ref ::n]]]}}
                                                   [:map [:out [:ref ::m]]
                                                    [:in [:schema {:registry {::n [:map [:b :int]]}} [:ref ::m]]]]])})
         (vmr {:out {:k {:a 1 :b 2}} :in {:k {:a 1 :b 2}}})))
  ;=> {:out {:k {:a 1}} :in {:k {:b 2}}}

  ;; a recursive schema has the same choices at each level
  (let [m (fn [k] [:map [:k [:maybe [:ref ::n]]] [k :int]])]
    (->> (schema/get-schema-info (pm/schema [:schema {:registry {::n [:and [:or (m :a) (m :b)] [:or (m :c) (m :d)]]}} [:ref ::n]]))
         (iterate #((:child-schema %) :k))
         (map (comp count :choices))
         (take 4)))
  ;=> [4 4 4 4]

  ;; :or and :orn keep the keys one alternative declares
  (mapv #(:val ((compile-pattern '{} {:schema (pm/schema %)}) (vmr {:a 1 :b 2 :z 0})))
        [[:or [:map [:a :int]] [:map [:b :int]]]
         [:orn [:x [:map [:a :int]]] [:y [:map [:b :int]]]]])
  ;=> [{:a 1 :b 2} {:a 1 :b 2}]

  ;; :multi keeps the keys the branch of the value declares, under a key, in
  ;; `$` and in a variable: the default branch when none has its tag, and no
  ;; key when there is no default or :dispatch throws
  (def item [:multi {:dispatch :type}
             [:pub [:map [:n :int]]]
             [:priv [:map [:n :int] [:pw :string]]]])
  (defn read-item [schema type]
    (mapv #(:vars ((compile-pattern % {:schema (pm/schema schema)}) (vmr {:type type :n 1 :pw "s"})))
          '[{:n ?n :pw ?pw} ?item]))
  (mapv #(read-item item %) [:pub :priv :other])
  ;=>
  '[[{n 1 pw nil} {item {:n 1}}]
    [{n 1 pw "s"} {item {:n 1 :pw "s"}}]
    [{n nil pw nil} {item {}}]]
  (mapv #(read-item % :other) [(conj item [::m/default [:map [:n :int]]])
                               (assoc-in item [1 :dispatch] (comp inc :type))])
  ;=> '[[{n 1 pw nil} {item {:n 1}}] [{n nil pw nil} {item {}}]]

  ;; a union that holds a :multi trims by its branch too
  (read-item [:or :string item] :pub) ;=> '[{n 1 pw nil} {item {:n 1}}]

  ;; so does an ILookup next to a :map-of, which cannot list its keys
  (let [post   {:type :pub :n 1 :pw "s"}
        lookup (reify clojure.lang.ILookup
                 (valAt [_ k] (get post k))
                 (valAt [_ k nf] (get post k nf)))]
    (:vars ((compile-pattern '{:n ?n :pw ?pw} {:schema (pm/schema [:or item [:map-of :string item]])}) (vmr lookup))))
  ;=> '{n 1 pw nil}

  ;; :and keeps what its schemas declare: an open one adds nothing, beside a
  ;; map, a list, a position or a union, and neither does one that no value or
  ;; not this value can meet
  (def by-key [:map {:closed true} [:id :int]])
  (def with-id [:map [:id :int]])
  (mapv (fn [[schema v]] (:val ((compile-pattern '?x {:schema (pm/schema schema)}) (vmr v))))
        (let [v {:id 1 :b 2 :pw "s"}]
          [[[:and with-id [:fn map?] :map] v]
           [[:and with-id [:map [:b :int]]] v]
           [[:and (items by-key with-id) 'vector?] [v]]
           [[:and [:tuple with-id] [:vector :map]] [v]]
           [[:and [:or :string :map] with-id] v]
           [[:or with-id [:and [:and :string :map] :map]] v]
           [[:or with-id [:and item [:map-of :keyword :any]]] v]]))
  ;=> [{:id 1} {:id 1 :b 2} [{:id 1}] [{:id 1}] {:id 1} {:id 1} {:id 1}]

  ;; each key schema of an :and must accept a key
  (map #(:reason ((compile-pattern {% '?x} {:schema (pm/schema [:and [:map-of :any with-id] [:map-of by-key with-id]])}) (vmr {})))
       [{:id 1} [nil {:n 1}]])
  ;=> [nil "Key not in schema"]

  ;; A sequence schema trims each element to the union of its element schemas
  (:val ((compile-pattern '[?n ?m*] {:schema (pm/schema [:cat :int [:* [:map [:a :int]]]])})
         (vmr [1 {:a 1 :z 0}])))
  ;=> [1 {:a 1}]

  ;; a :schema in it is one element, a sequence schema or an entry is not
  (mapv (fn [[schema v]] (:val ((compile-pattern '?x {:schema (pm/schema schema)}) (vmr v))))
        [[[:* [:schema [:* :int]]] [[1 2] [3]]]
         [[:catn [:x [:map [:a :int]]] [:y [:* [:map [:b :int]]]]] [{:a 1 :z 0} {:b 2 :z 0} {:b 3}]]])
  ;=> [[[1 2] [3]] [{:a 1} {:b 2} {:b 3}]]

  ;; the schema under ::m/default is the one of the other keys only
  (def with-default [:map [:id :int] [:user [:map [:name :string]]] [::m/default [:map-of :string [:map [:n :int]]]]])
  (:val ((compile-pattern '?x {:schema (pm/schema with-default)})
         (vmr {:id 1 :user {:name "A" :pw "s"} "x" {:n 1 :pw "s"} :pw "s"})))
  ;=> {:id 1 :user {:name "A"} "x" {:n 1}}

  ;; an :andn is an :and
  (:val ((compile-pattern '?x {:schema (pm/schema [:andn [:a with-id] [:b :map] [:c [:map [:b :int]]]])}) (vmr {:id 1 :b 2 :pw "s"})))
  ;=> {:id 1 :b 2}

  ;; an :enum, a := and empty? keep a collection that they hold, and open no
  ;; other in a union
  (mapv (fn [[schema v]] (:val ((compile-pattern '?x {:schema (pm/schema schema)}) (vmr v))))
        [[[:enum #{:a} #{:b}] #{:a}] [[:= [{:a 1}]] [{:a 1 :pw "s"}]] [[:enum :a {:a {:b 1}}] {:a {:b 1 :pw "s"}}]
         ['empty? []] ['empty? {}] [[:or 'empty? [:enum [1]] [:vector with-id]] [{:id 1 :pw "s"}]] [[:or 'empty? with-id] {:id 1 :pw "s"}]])
  ;=> [#{:a} [{:a 1}] {:a {:b 1}} [] {} [{:id 1}] {:id 1}]

  ;; an :enum or := has the type of its values, a leaf when they differ
  (map (comp :type schema/get-schema-info pm/schema) [[:enum :a :b] [:enum :a 1] [:= "x"] [:maybe [:= 1]]])
  ;=> [:keyword :leaf :string :number]

  ;; An empty :map keeps a map whole, unless closed
  (mapv #(:val ((compile-pattern '{} {:schema (pm/schema %)}) (vmr {:a 1})))
        [[:map] [:map {:closed true}]])
  ;=> [{:a 1} {}]
  )

^:rct/test
(comment
  ;; the :form of a schema is plain data: a function, a regex, a schema in the
  ;; properties of another
  (schema/form (pm/schema [:map {:in (m/schema :int)} [:a [:fn {:error/message "odd"} odd?]] [:b [:re #"a+"]] [:c [:fn #'odd?]]]))
  ;=> '[:map {:in :int} [:a [:fn {:error/message "odd"} fn]] [:b [:re "a+"]] [:c [:fn fn]]]

  ;; the name of a var that holds a schema
  (def UserId :int)
  (schema/form (pm/schema [:map [:id #'UserId]])) ;=> [:map [:id `UserId]]

  ;; an :orn for a :multi whose :dispatch is a function only
  (map (comp schema/form pm/schema) [[:multi {:dispatch map? :doc "d"} [true :map]] [:multi {:dispatch :type} [:a :map]]])
  ;=> [[:orn {:doc "d"} [true :map]] [:multi {:dispatch :type} [:a :map]]]
  )
