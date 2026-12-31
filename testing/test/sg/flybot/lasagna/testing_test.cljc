(ns sg.flybot.lasagna.testing-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.testing :as testing :refer
             [like? thrown failing like? thrown failing]]))

(defn- wrong {:examples {[1] 2 [2] odd? [3] 3}} [x] x)

(deftest thrown-test
  (is (like? {:error/message #"^no" :error/data {:type :bad}}
             (thrown (fn [] (throw (ex-info "no way" {:type :bad :more 1}))))))
  (is (nil? (thrown (fn [] 1)))))

#?(:cljs nil
   :default (deftest failing-test
              (is (like? [#"wrong of \[1\] is 1, not 2$"
                          #"wrong of \[2\] is 2$"]
                         (failing [#'wrong])))))

#?(:clj (deftest examples (is (= [] (testing/failing-in "src")))))
