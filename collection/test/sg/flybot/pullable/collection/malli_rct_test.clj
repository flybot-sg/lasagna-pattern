(ns sg.flybot.pullable.collection.malli-rct-test
  "RCT blocks that need Malli. Outside src so rct-clr skips them."
  (:require [sg.flybot.pullable.collection :as coll]
            [sg.flybot.pullable.collection.malli :refer [lookup-key-schema validated wire-form]]
            [malli.core :as m]
            [sg.flybot.pullable.sample :refer [generate]]))

^:rct/test
(comment
  (def v-coll (coll/collection (coll/atom-source) {:indexes #{#{:id}}}))
  (def by-id [:map {:closed true} [:id :int]])
  (def schemas {:read   by-id
                :create [:map {:closed true} [:name :string]]
                :update [by-id [:map {:closed true} [:name {:optional true} :string]]]
                :delete by-id})
  (def v (validated v-coll schemas))

  ;; an allowed write reaches the collection, a refused one never does
  [(:name (coll/mutate! v nil {:name "Alice"}))
   (::coll/error (coll/mutate! v nil {:name "Bob" :admin? true}))
   (count v)]
  ;=>
  ["Alice"
   {:type :invalid-mutation :message "[nil {:admin? [\"disallowed key\"]}]"}
   1]

  ;; a write `schemas` has no schema for is refused
  (-> (validated v-coll (dissoc schemas :update))
      (coll/mutate! {:id 1} {:name "x"})
      ::coll/error
      :message)
  ;=> "[\"not allowed\"]"

  ;; one branch per operation, and none for an operation left out
  (def ks [{:id 1} [nil {:name "A"}] [{:id 1} {:name "A"}] [{:id 1} nil]])
  (map (fn [op] (mapv (partial m/validate (lookup-key-schema (select-keys schemas [op]))) ks))
       [:read :create :update :delete])
  ;=>
  [[true false false false]
   [false true false false]
   [false false true false]
   [false false false true]]

  ;; a read schema that takes any key takes no write
  (map (partial m/validate (lookup-key-schema {:read :any})) ks)
  ;=> [true false false false]

  ;; no operation: a reads-only map leaves `validated` nothing to allow
  (validated v-coll (select-keys schemas [:read]))
  ;throws=>> {:error/message #"No operation allowed"}

  ;; wire-form: a function, a regex, a schema in the properties of another
  (wire-form [:map {:in (m/schema :int)} [:a [:fn {:error/message "odd"} odd?]] [:b [:re #"a+"]]])
  ;=> '[:map {:in :int} [:a [:fn {:error/message "odd"} fn]] [:b [:re "a+"]]]

  ;; an :orn for a :multi whose :dispatch is a function only
  (map wire-form [[:multi {:dispatch map? :doc "d"} [true :map]] [:multi {:dispatch :type} [:a :map]]])
  ;=> [[:orn {:doc "d"} [true :map]] [:multi {:dispatch :type} [:a :map]]]
  )

^:rct/test
(comment
  ;; Basic generation
  (int? (generate :int {:seed 42})) ;=> true

  ;; Map schema
  (map? (generate [:map [:id :int] [:name :string]] {:seed 42})) ;=> true

  ;; Vector with :min guarantees minimum items
  (let [result (generate [:vector :int] {:min 5 :seed 42})]
    (>= (count result) 5)) ;=> true
  )
