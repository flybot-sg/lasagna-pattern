(ns sg.flybot.kanban.rct-test
  "Runs the Rich Comment Tests in src/ and test/ under Kaocha."
  (:require
   [clojure.test :refer [deftest]]
   [com.mjdowney.rich-comment-tests.test-runner :as rct]))

(deftest rct-tests
  (rct/run-tests-in-file-tree! :dirs #{"src" "test"}))
