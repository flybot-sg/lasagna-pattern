(ns sg.flybot.flybot-site.server.system.db.role-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.flybot-site.server.system.db :as db]
            [sg.flybot.flybot-site.server.system.db.role :as role :refer
             [get-user-roles get-user-roles-detailed grant-role! revoke-role!
              user-roles]]
            [sg.flybot.flybot-site.server.system.db.user :as user]
            [sg.flybot.lasagna.collection :as coll]))

(deftest revoke-role!-test
  (let [conn (db/create-conn!)]
    (db/create-user! conn
                     #:user{:id "u1" :email "a@b.com" :name "A" :picture ""})
    (is (= #{} (get-user-roles conn "u1")))
    (grant-role! conn "u1" :member)
    (is (= #{:member} (get-user-roles conn "u1")))
    ;; Idempotent
    (grant-role! conn "u1" :member)
    (is (= #{:member} (get-user-roles conn "u1")))
    (grant-role! conn "u1" :admin)
    (is (= [:member :admin]
           (map :role/name (get-user-roles-detailed conn "u1"))))
    (revoke-role! conn "u1" :admin)
    (is (= #{:member} (get-user-roles conn "u1")))
    ;; list-users includes roles
    (is (= #{:member}
           (-> (user/list-users conn)
               first
               :user/roles)))
    (db/release-conn! conn)))

(deftest user-roles-test
  (let [conn (db/create-conn!)]
    (db/create-user! conn
                     #:user{:id "u1" :email "a@b.com" :name "A" :picture ""})
    (is (= :member
           (:role/name
             (coll/mutate! (user-roles conn "u1") nil {:role/name :member}))))
    (is (= :member
           (:role/name (get (user-roles conn "u1") {:role/name :member}))))
    (is (true? (coll/mutate! (user-roles conn "u1") {:role/name :member} nil)))
    (is (false? (coll/mutate! (user-roles conn "u1") {:role/name :admin} nil)))
    (db/release-conn! conn)))
