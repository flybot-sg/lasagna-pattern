(ns sg.flybot.flybot-site.server.system.backup-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [sg.flybot.flybot-site.server.system.backup :refer
             [export-all! import-all!]]
            [sg.flybot.flybot-site.server.system.db :as db]))

(deftest import-all!-test
  (let [conn (db/create-conn!)]
    (db/seed! conn)
    ;; Clean up previous test files
    (let [dir (io/file "/tmp/flybot-backup-test")]
      (when (.exists dir) (doseq [f (.listFiles dir)] (.delete f))))
    ;; Export
    (let [result (export-all! conn "/tmp/flybot-backup-test")]
      (is (= 12 (:count result)))
      ;; Check file content
      (is (true? (str/includes?
                   (slurp "/tmp/flybot-backup-test/1-Welcome-to-Flybot.md")
                   "title: Welcome")))
      ;; Import to fresh db
      (let [conn2 (db/create-conn! {:store {:backend :mem :id "test2"}
                                    :schema-flexibility :write
                                    :keep-history? true})]
        (is (= 12 (:count (import-all! conn2 "/tmp/flybot-backup-test"))))
        ;; Cleanup
        (db/release-conn! conn)
        (db/release-conn! conn2)))))

(deftest import-all!-test-2
  ;; === Import with placeholder users ===
  (let [conn (db/create-conn!)]
    ;; Create a test backup file with Chinese author (using generic test name)
    (let [dir (io/file "/tmp/flybot-import-placeholder-test")]
      (.mkdirs dir)
      (spit
        (io/file dir "1-test.md")
        "---\nid: 1\ntitle: Test Post\nauthor: 张伟\ntags:\n  - test\ncreated-at: 2024-01-01T00:00:00Z\nupdated-at: 2024-01-01T00:00:00Z\n---\n\nContent here"))
    ;; Import should create placeholder user
    (let [result (import-all! conn "/tmp/flybot-import-placeholder-test")]
      (is (= 1 (:count result)))
      (is (= 1 (:users-created result)))
      ;; Verify placeholder user was created (detected by ID prefix)
      (is (true? (str/starts-with? (:user/id (db/get-user-by-name conn "张伟"))
                                   "placeholder:")))
      (is (= "zhangwei" (:user/slug (db/get-user-by-name conn "张伟"))))
      ;; Verify post links to placeholder user
      (let [p (db/posts conn)]
        (is (= "张伟" (:user/name (:post/author (get p {:post/id 1})))))
        ;; Now simulate Google login - should claim the placeholder
        (db/upsert-user! conn
                         #:user{:id "google-zhang"
                                :email "zhang@flybot.sg"
                                :name "张伟"
                                :picture ""})
        (is (= "zhang@flybot.sg"
               (:user/email (:post/author (get p {:post/id 1})))))
        (is (false? (str/starts-with? (:user/id (db/get-user conn
                                                             "google-zhang"))
                                      "placeholder:")))
        ;; Cleanup
        (db/release-conn! conn)))))
