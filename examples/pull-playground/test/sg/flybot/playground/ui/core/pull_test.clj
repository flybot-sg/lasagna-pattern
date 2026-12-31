(ns sg.flybot.playground.ui.core.pull-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.playground.ui.core.pull :refer [resolve-pull]]))

(deftest resolve-pull-test
  ;; :init sandbox — pattern includes data collections and schema
  (is (= [true true]
         (let [p (:pattern (resolve-pull :init {:mode :sandbox}))]
           [(contains? p :users) (contains? p :schema)])))
  ;; :init remote — returns :fetch spec pointing to _schema endpoint
  (is (= ["http://localhost:8081/api/_schema" true]
         (let [spec (resolve-pull :init
                                  {:mode :remote
                                   :server-url "http://localhost:8081/api"})]
           [(:fetch spec) (fn? (:then spec))])))
  ;; :pattern resolves user's text into data
  (is (= '{:config ?cfg}
         (:pattern (resolve-pull :pattern {:pattern-text "{:config ?cfg}"}))))
  ;; :pattern write in sandbox mode: :then also refreshes the data panel
  (is (= [:data nil]
         (let [write "{:users {[nil {:name \"Dave\"}] {:id ?id}}}"]
           (map #(:pull ((:then (resolve-pull :pattern
                                              (assoc % :pattern-text write)))
                          '{id 4}))
             [{:mode :sandbox} {:mode :remote}]))))
  ;; a read does not refresh it
  (is (nil? (:pull ((:then (resolve-pull :pattern
                                         {:mode :sandbox
                                          :pattern-text "{:config ?cfg}"}))
                     {}))))
  ;; :pattern empty text returns error
  (is (= "Enter a pattern to execute"
         (:error (resolve-pull :pattern {:pattern-text ""}))))
  (is (= "Enter a pattern to execute"
         (:error (resolve-pull :pattern {:pattern-text "   "}))))
  ;; :pattern parse error returns {:error ...}
  (is (true? (string? (:error (resolve-pull :pattern
                                            {:pattern-text "{invalid"})))))
  ;; :seed chains to :data fetch
  (is (= :data (:pull ((:then (resolve-pull :seed {})) nil)))))
