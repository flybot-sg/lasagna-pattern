(ns sg.flybot.pullable.malli-rct-test
  "RCT blocks that need Malli. Outside src so rct-clr skips them."
  (:require [malli.core :as m]
            [malli.util :as mu]
            [sg.flybot.pullable.impl :refer [compile-pattern vmr]]
            [sg.flybot.pullable.malli]))

^:rct/test
(comment
  ;; [:vector {:ilookup true} ...] allows indexed lookup patterns like {{:id 1} ?u}

  ;; Without :ilookup - indexed lookup pattern on seq schema returns failing matcher
  (let [m (compile-pattern '{:users {{:id 1} ?u}}
                           {:schema (m/schema [:map [:users [:vector [:map [:id :int] [:name :string]]]]])})]
    m ;=>> fn?
    (:matcher-type (m (vmr {})))) ;=> :pattern

  ;; With :ilookup true - indexed lookup pattern compiles
  (compile-pattern '{:users {{:id 1} ?u}}
                   {:schema (m/schema [:map [:users [:vector {:ilookup true}
                                                     [:map [:id :int] [:name :string]]]]])})
  ;=>> fn?

  ;; Invalid field in indexed lookup value pattern returns failing matcher
  (let [m (compile-pattern '{:users {{:id 1} {:invalid ?x}}}
                           {:schema (m/schema [:map [:users [:vector {:ilookup true}
                                                             [:map [:id :int] [:name :string]]]]])})]
    m ;=>> fn?
    (:matcher-type (m (vmr {})))) ;=> :schema

  ;; Valid field in indexed lookup value pattern
  (compile-pattern '{:users {{:id 1} {:name ?n}}}
                   {:schema (m/schema [:map [:users [:vector {:ilookup true}
                                                     [:map [:id :int] [:name :string]]]]])})
  ;=>> fn?

  ;; Deeply nested: indexed lookup inside indexed lookup
  (compile-pattern '{:depts {{:id "eng"} {:members {{:id 1} ?member}}}}
                   {:schema (m/schema [:map [:depts [:vector {:ilookup true}
                                                     [:map
                                                      [:id :string]
                                                      [:members [:vector {:ilookup true}
                                                                 [:map [:id :int] [:name :string]]]]]]]])})
  ;=>> fn?
  )

^:rct/test
(comment
  (def keyed (m/schema [:map [:users [:vector {:ilookup [:map {:closed true} [:id :int]]}
                                      [:map [:id :int] [:name :string]]]]]))

  (:vars ((compile-pattern '{:users {{:id 1} ?u}} {:schema keyed})
          (vmr {:users {{:id 1} {:id 1 :name "Alice"}}})))
  ;=> {'u {:id 1 :name "Alice"}}

  (:reason ((compile-pattern '{:users {{:id "1"} ?u}} {:schema keyed}) (vmr {})))
  ;=> "Invalid key {:id \"1\"}: {:id [\"should be an integer\"]}"

  (:reason ((compile-pattern '{:users {{:id 1 :x 2} ?u}} {:schema keyed}) (vmr {})))
  ;=> "Key {:id 1, :x 2} not in schema: {:x [\"disallowed key\"]}"

  (:reason ((compile-pattern '{:users {{:id "1"} {:name (?n :when string?)}}}
                             {:schema keyed})
            (vmr {})))
  ;=> "Invalid key {:id \"1\"}: {:id [\"should be an integer\"]}"

  (:vars ((compile-pattern '{:users ?all} {:schema keyed}) (vmr {:users [1 2]})))
  ;=> {'all [1 2]}
  (:vars ((compile-pattern '{:users {{:id "1"} ?u}}
                           {:schema (m/schema [:map [:users [:vector {:ilookup true}
                                                             [:map [:id :int]]]]])})
          (vmr {:users {{:id "1"} {:id 1}}})))
  ;=> {'u {:id 1}}

  (def bad-key (m/schema [:map [:a :int] [:xs [:vector {:ilookup 42} :any]]]))
  (:vars ((compile-pattern '{:a ?x} {:schema bad-key}) (vmr {:a 1 :xs [1]})))
  ;=> {'x 1}
  (:reason ((compile-pattern '{:xs {{:id 1} ?v}} {:schema bad-key}) (vmr {})))
  ;=> ":malli.core/invalid-schema"

  (def by-id (m/schema [:map [:history [:map-of [:map {:closed true} [:id :int]]
                                        [:map [:title :string]]]]]))

  (:vars ((compile-pattern '{:history {{:id 1} ?v}} {:schema by-id})
          (vmr {:history {{:id 1} {:title "t"}}})))
  ;=> {'v {:title "t"}}
  (:reason ((compile-pattern '{:history {{:id "1"} ?v}} {:schema by-id}) (vmr {})))
  ;=> "Invalid key {:id \"1\"}: {:id [\"should be an integer\"]}"
  (:reason ((compile-pattern '{:history {{:id 1} {:bogus ?x}}} {:schema by-id}) (vmr {})))
  ;=> "Key :bogus not in schema"

  ;; a key schema by form: a wrong value is :pattern, an undeclared map key or
  ;; a form with no branch is :schema
  (def by-form (m/schema [:map [:xs [:vector {:ilookup [:multi {:dispatch map?}
                                                        [true [:map {:closed true} [:id :int]]]]}
                                     :any]]]))
  (map #((juxt :matcher-type :reason) ((compile-pattern {:xs {% '?x}} {:schema by-form}) (vmr {})))
       [{:id "1"} {:id 1 :v 2} [1]])
  ;=>
  [[:pattern "Invalid key {:id \"1\"}: {:id [\"should be an integer\"]}"]
   [:schema "Key {:id 1, :v 2} not in schema: {:v [\"disallowed key\"]}"]
   [:schema "Key [1] not in schema"]]

  ;; :ilookup true takes a map
  (map #(:matcher-type ((compile-pattern {:users {% '?u}}
                                         {:schema (m/schema [:map [:users [:vector {:ilookup true} :any]]])})
                        (vmr {:users {}})))
       [{:id 1} [nil {:id 1}]])
  ;=> [nil :schema]

  ;; Results are trimmed: a map of elements by lookup key and an element from
  ;; an indexed lookup, each value of a :map-of, each element of a :set
  ((juxt :val :vars) ((compile-pattern '{:users {{:id 1} ?u}} {:schema keyed})
                      (vmr {:users {{:id 1} {:id 1 :name "A" :age 30}}})))
  ;=> [{:users {{:id 1} {:id 1 :name "A"}}} {'u {:id 1 :name "A"}}]
  (:vars ((compile-pattern '{:history ?h} {:schema by-id})
          (vmr {:history {{:id 1} {:title "t" :draft "d"}}})))
  ;=> {'h {{:id 1} {:title "t"}}}
  (:vars ((compile-pattern '{:tags ?t}
                           {:schema (m/schema [:map [:tags [:set [:map [:name :string]]]]])})
          (vmr {:tags #{{:name "a" :id 1}}})))
  ;=> {'t #{{:name "a"}}}

  ;; A Malli :tuple trims each element to the schema at its position
  (:vars ((compile-pattern '[?x ?rest*]
                           {:schema (m/schema [:tuple [:map [:a :int]] [:map [:b :int]]])})
          (vmr [{:a 1 :z 0} {:b 2 :z 0}])))
  ;=> '{x {:a 1} rest ({:b 2})}

  ;; References resolve before trimming: :ref, a registry key, :merge
  (def registry (merge (m/default-schemas) (mu/schemas) {::a [:map [:a :int]]}))
  (mapv #(:val ((compile-pattern '{} {:schema (m/schema % {:registry registry})})
                (vmr {:a 1 :b 2 :z 0})))
        [[:ref ::a] ::a [:merge ::a [:map [:b :int]]]])
  ;=> [{:a 1} {:a 1} {:a 1 :b 2}]

  ;; :or and :orn keep the keys one alternative declares
  (mapv #(:val ((compile-pattern '{} {:schema (m/schema %)}) (vmr {:a 1 :b 2 :z 0})))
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
    (mapv #(:vars ((compile-pattern % {:schema (m/schema schema)}) (vmr {:type type :n 1 :pw "s"})))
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

  ;; :and trims to the children that declare keys
  (:val ((compile-pattern '{} {:schema (m/schema [:and [:map [:a :int]] [:fn map?]])})
         (vmr {:a 1 :z 0})))
  ;=> {:a 1}

  ;; A sequence schema trims each element to the union of its element schemas
  (:val ((compile-pattern '[?n ?m*] {:schema (m/schema [:cat :int [:* [:map [:a :int]]]])})
         (vmr [1 {:a 1 :z 0}])))
  ;=> [1 {:a 1}]

  ;; An empty :map keeps a map whole, unless closed
  (mapv #(:val ((compile-pattern '{} {:schema (m/schema %)}) (vmr {:a 1})))
        [[:map] [:map {:closed true}]])
  ;=> [{:a 1} {}]
  )
