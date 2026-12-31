(ns sg.flybot.lasagna.sync.path-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.sync.path :refer [affected? reads]]))

(deftest affected?-test
  (is (= #{[:posts]} (reads '{:posts ?all})))
  ;; sequence patterns depend on the whole sequence
  (is (= #{[:posts]} (reads '{:posts [{:title ?t} ?_*]})))
  ;; a pattern that is not a map reads everything
  (is (= #{[]} (reads '[?x ?y])))
  (let [rs (reads '{:posts {{:post/id 1} ?post}})]
    (is (true? (affected? rs [[:posts {:post/id 1}]])))
    (is (true? (affected? rs [[:posts {:post/id 1} :title]])))
    (is (false? (affected? rs [[:posts {:post/id 2}]])))
    (is (false? (affected? rs [[:users {:user/id 1}]])))
    ;; a change above the read covers it: the collection as a whole changed
    (is (true? (affected? rs [[:posts]])))
    ;; queries on different keys may select the same entity
    (is (true? (affected? rs [[:posts {:post/author "bob"}]])))
    ;; reading a whole collection is affected by any entity in it
    (is (true? (affected? (reads '{:posts ?all}) [[:posts {:post/id 9}]])))
    ;; ?_ matches any segment, e.g. any role
    (is (true? (affected? (reads '{:member {:posts ?all}})
                          [['?_ :posts {:post/id 1}]])))
    (is (false? (affected? (reads '{:member {:users ?all}})
                           [['?_ :posts {:post/id 1}]])))
    (is (true? (affected? rs nil)))
    (is (false? (affected? rs [])))))
