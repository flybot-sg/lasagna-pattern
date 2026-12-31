(ns sg.flybot.flybot-site.server.system.cfg-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.flybot-site.server.system.cfg :as cfg :refer
             [apply-defaults defaults parse-set prepare-cfg validator]]))

(deftest db-registry-test
  ;; DB multi-spec: s3 requires bucket+region, file requires path
  (is (false? ((validator ::cfg/config) {:mode :dev :db {:backend :s3}})))
  (is (false? ((validator ::cfg/config)
                {:mode :dev :db {:backend :s3 :bucket "b"}})))
  (is (false? ((validator ::cfg/config) {:mode :dev :db {:backend :file}})))
  (is (true? ((validator ::cfg/config)
               {:mode :dev :db {:backend :file :path "/tmp/db"}})))
  (is (true? ((validator ::cfg/config)
               {:mode :dev
                :db {:backend :s3 :bucket "b" :region "us-east-1"}}))))

(deftest config-registry-test
  ;; Mode validation - :dev allows everything optional
  (is (true? ((validator ::cfg/config) {:mode :dev})))
  (is (true? ((validator ::cfg/config) {:mode :dev :server {:port 8080}})))
  ;; Mode validation - :dev-with-oauth2 requires OAuth
  (is (false? ((validator ::cfg/config) {:mode :dev-with-oauth2})))
  (is (true? ((validator ::cfg/config)
               {:mode :dev-with-oauth2
                :auth {:google-client-id "id"
                       :google-client-secret "secret"}})))
  ;; Mode validation - :prod requires OAuth + session secret
  (is (false? ((validator ::cfg/config) {:mode :prod})))
  (is (false? ((validator ::cfg/config)
                {:mode :prod
                 :auth {:google-client-id "id"
                        :google-client-secret "secret"}})))
  (is (true? ((validator ::cfg/config)
               {:mode :prod
                :auth {:google-client-id "id" :google-client-secret "secret"}
                :session {:secret "abc123"}}))))

(deftest validate-cfg-test
  ;; Parse sets
  (is (= #{} (parse-set nil)))
  (is (= #{} (parse-set "")))
  (is (= #{"a@b.com"} (parse-set "a@b.com")))
  (is (= #{"a@b.com" "c@d.com"} (parse-set "a@b.com, c@d.com")))
  (is (= #{"already" "a-set"} (parse-set #{"already" "a-set"}))))

(deftest defaults-test
  ;; Defaults
  (is (= :prod (:mode defaults)))
  (is (= {:port 8080 :base-url "http://localhost:8080" :allowed-origins #{}}
         (:server defaults))))

(deftest apply-defaults-test
  ;; Apply defaults
  (is (= :prod (:mode (apply-defaults {}))))
  (is (= {:port 8080 :base-url "http://localhost:8080" :allowed-origins #{}}
         (:server (apply-defaults {}))))
  (is (= {:port 3000 :base-url "http://localhost:8080" :allowed-origins #{}}
         (:server (apply-defaults {:server {:port 3000}})))))

(deftest apply-defaults-test-2
  ;; Allowed origins
  (is (= #{} (get-in (prepare-cfg {:mode :dev}) [:server :allowed-origins])))
  (is (= #{"https://a.test" "https://b.test"}
         (get-in (prepare-cfg {:mode :dev
                               :server {:allowed-origins
                                          "https://a.test, https://b.test"}})
                 [:server :allowed-origins]))))
