(ns sg.flybot.lasagna.collection.malli-rct-test
  "RCT blocks that need Malli. Outside src so rct-clr skips them."
  (:require [sg.flybot.lasagna.collection.malli :refer [key-schema wire-form]]
            [malli.core :as m]
            [sg.flybot.lasagna.collection.sample :refer [generate]]))

^:rct/test
(comment
  (def by-id [:map {:closed true} [:id :int]])
  (def schemas {:read   by-id
                :create [:map {:closed true} [:name :string]]
                :update [by-id [:map {:closed true} [:name {:optional true} :string]]]
                :delete by-id})

  ;; one branch per operation, and none for an operation left out
  (def ks [{:id 1} [nil {:name "A"}] [{:id 1} {:name "A"}] [{:id 1} nil]])
  (map (fn [op] (mapv (partial m/validate (key-schema (select-keys schemas [op]))) ks))
       [:read :create :update :delete])
  ;=>
  [[true false false false]
   [false true false false]
   [false false true false]
   [false false false true]]

  ;; a value its schema refuses
  (m/validate (key-schema schemas) [nil {:name "Bob" :admin? true}]) ;=> false

  ;; a read schema that takes any key takes no write
  (map (partial m/validate (key-schema {:read :any})) ks)
  ;=> [true false false false]

  ;; no operation
  (key-schema {})
  ;throws=>> {:error/message #"Give one or more"}

  ;; an unknown operation
  (key-schema {:read by-id :delet by-id})
  ;throws=>> {:error/message #"no other key"}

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
