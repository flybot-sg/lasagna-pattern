(ns sg.flybot.flybot-site.server.system.db.user-test
  (:require [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [sg.flybot.flybot-site.server.system.db :as db]
            [sg.flybot.flybot-site.server.system.db.user :as user :refer
             [count-user-posts count-user-revisions create-user!
              get-placeholder-by-name get-user get-user-by-name upsert-user!
              users]]
            [sg.flybot.lasagna.collection :as coll]))

(deftest upsert-user!-test
  (let [conn (db/create-conn!)]
    (create-user! conn
                  #:user{:id "u1" :email "a@b.com" :name "Alice" :picture ""})
    (is (= "alice" (:user/slug (get-user conn "u1"))))
    (is (= "u1" (:user/id (get-user-by-name conn "Alice"))))
    ;; Duplicate name gets suffixed slug
    (create-user! conn
                  #:user{:id "u2" :email "b@b.com" :name "Alice" :picture ""})
    (is (= "alice-2" (:user/slug (get-user conn "u2"))))
    ;; Upsert updates name but preserves slug
    (upsert-user!
      conn
      #:user{:id "u1" :email "a@b.com" :name "Alice Updated" :picture ""})
    (is (= "Alice Updated" (:user/name (get-user conn "u1"))))
    (is (= "alice" (:user/slug (get-user conn "u1"))))
    ;; Upsert claims matching placeholder
    (d/transact conn
                [{:user/id "placeholder:z"
                  :user/slug "zhang"
                  :user/name "Zhang"
                  :user/email ""
                  :user/picture ""}])
    (is (true? (some? (get-placeholder-by-name conn "Zhang"))))
    (upsert-user!
      conn
      #:user{:id "real-z" :email "z@b.com" :name "Zhang" :picture ""})
    (is (nil? (get-user conn "placeholder:z")))
    (is (= "z@b.com" (:user/email (get-user conn "real-z"))))
    (db/release-conn! conn)))

(deftest count-user-revisions-test
  (let [conn (db/create-conn!)]
    (create-user! conn #:user{:id "u1" :email "a@b.com" :name "A" :picture ""})
    (let [p (db/posts conn)]
      (coll/mutate! p
                    nil
                    {:post/title "P1" :post/content "x" :post/author "u1"})
      (coll/mutate! p
                    nil
                    {:post/title "P2" :post/content "y" :post/author "u1"})
      (is (= 2 (count-user-posts conn "u1")))
      (is (= 0 (count-user-posts conn nil)))
      ;; No edits yet
      (is (= 0 (count-user-revisions conn "u1")))
      ;; Edit content -> 1 revision
      (coll/mutate! p {:post/id 1} {:post/title "P1" :post/content "x edited"})
      (is (= 1 (count-user-revisions conn "u1")))
      ;; Edit title of other post -> 2 revisions
      (coll/mutate! p {:post/id 2} {:post/title "P2 renamed" :post/content "y"})
      (is (= 2 (count-user-revisions conn "u1")))
      (db/release-conn! conn))))

(deftest users-test
  (let [conn (db/create-conn!)]
    (create-user! conn
                  #:user{:id "u1" :email "a@b.com" :name "Alice" :picture ""})
    (create-user! conn
                  #:user{:id "u2" :email "b@b.com" :name "Bob" :picture ""})
    (let [u (users conn)]
      (is (= 2 (count (seq u))))
      (is (= "Alice" (:user/name (get u {:user/id "u1"}))))
      (db/release-conn! conn))))
