(ns sg.flybot.kanban.server.system.cfg-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.kanban.server.system.cfg :refer
             [parse-session-secret prepare-cfg]]
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(deftest parse-session-secret-test
  (is (= 16 (count (parse-session-secret "0123456789abcdef0123456789abcdef")))))

(deftest prepare-cfg-test
  (is (= :dev (:mode (prepare-cfg {:mode :dev}))))
  (is (like? {:error/message "Invalid config"}
             (thrown (fn [] (prepare-cfg {:mode :prod})))))
  (is (= :prod
         (:mode (prepare-cfg
                  {:mode :prod
                   :auth {:google-client-id "id" :google-client-secret "s"}
                   :session {:secret "0123456789abcdef0123456789abcdef"}}))))
  (is (like? {:error/message "Invalid config"}
             (thrown (fn [] (prepare-cfg {:mode :dev :db {:backend :file}})))))
  (is (= #{"a@x.test" "b@x.test"}
         (get-in (prepare-cfg {:mode :dev
                               :auth {:owner-emails "a@x.test, b@x.test"}})
                 [:auth :owner-emails]))))
