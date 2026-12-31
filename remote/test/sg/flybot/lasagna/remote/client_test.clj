(ns sg.flybot.lasagna.remote.client-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.remote.client :refer [connect url]]))

(deftest url-test
  (is (= "http://localhost/api" (url (connect "http://localhost/api")))))
