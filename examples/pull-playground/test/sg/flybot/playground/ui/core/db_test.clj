(ns sg.flybot.playground.ui.core.db-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.playground.ui.core.db :refer
             [move-autocomplete-selection set-remote-init]]))

(deftest set-remote-init-test
  (is (= [[:map [:name :string]] {:users [{:name "Alice"}]} nil false]
         (let [db (set-remote-init {:schema nil
                                    :data nil
                                    :schema-error "old"
                                    :schema-loading? true}
                                   {:schema [:map [:name :string]]
                                    :sample {:users [{:name "Alice"}]}})]
           [(:schema db) (:data db) (:schema-error db)
            (:schema-loading? db)]))))

(deftest move-autocomplete-selection-test
  ;; wraps around from last to first
  (is (= 0
         (let [db {:autocomplete {:completions [:a :b :c] :selected 2}}]
           (get-in (move-autocomplete-selection db 1)
                   [:autocomplete :selected])))))
