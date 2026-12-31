(ns sg.flybot.kanban.server.connector.github-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.kanban.server.connector :as connector]
            [sg.flybot.kanban.server.connector.github :refer
             [event-items factory issue->item issue-patch resolve-config]]
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(deftest issue-patch-test
  (let [cfg (resolve-config {:repo "o/r"} [:backlog :doing :done])]
    (is (= {:backlog "lane:backlog" :doing "lane:doing" :done "lane:done"}
           (:lane-labels cfg)))
    (let [issue {:number 7
                 :title "Fix it"
                 :body ""
                 :state "open"
                 :updated_at "2026-12-06T05:00:00Z"
                 :labels [{:name "lane:doing"} {:name "bug"} {:name "kanban"}]}]
      (is (= {:ref "o/r#7"
              :remote-at 1796533200000
              :import? true
              :fields {:card/title "Fix it"
                       :card/body nil
                       :card/lane :doing
                       :card/tags #{"bug" "kanban"}}}
             (issue->item cfg issue)))
      ;; closed is done; reopened leaves the done lane; the done label on an open issue is done
      (is (= :done
             (-> (issue->item cfg (assoc issue :state "closed"))
                 :fields
                 :card/lane)))
      (is (nil? (-> (issue->item cfg
                                 (assoc issue :labels [{:name "lane:done"}])
                                 true)
                    :fields
                    :card/lane)))
      (is (= :done
             (-> (issue->item cfg
                              (assoc issue :labels [{:name "lane:done"}])
                              true)
                 :listed
                 :card/lane)))
      (is (= :done
             (-> (issue->item cfg (assoc issue :labels [{:name "lane:done"}]))
                 :fields
                 :card/lane)))
      ;; no lane label: names none, but closed (done) or just reopened (the first lane)
      (is (true? (:no-lane? (issue->item cfg (assoc issue :labels [])))))
      (is (nil? (:no-lane? (issue->item cfg
                                        (assoc issue
                                          :labels []
                                          :state "closed")))))
      (is (nil? (:no-lane? (issue->item cfg (assoc issue :labels []) true))))
      ;; a project without the done lane: closing is not mirrored
      (is (false? (:done-closes? (resolve-config {:repo "o/r"}
                                                 [:todo :finished]))))
      ;; ... or the first: an open issue without a lane label would be closed
      (is (false? (:done-closes? (resolve-config {:repo "o/r"} [:done :todo]))))
      ;; no import label, no lane label: not imported, unless open, opened by
      ;; the repo's people, with `:import-open?`; in the first lane
      (let [bug (assoc issue
                  :labels [{:name "bug"}]
                  :author_association "COLLABORATOR")]
        (is (false? (:import? (issue->item cfg bug))))
        (is (true? (:import? (issue->item (assoc cfg :import-open? true) bug))))
        (is (= [nil true]
               ((juxt (comp :card/lane :fields) :no-lane?)
                 (issue->item (assoc cfg :import-open? true) bug))))
        (is (false? (:import? (issue->item (assoc cfg :import-open? true)
                                           (assoc bug
                                             :author_association "NONE")))))
        (is (false? (:import? (issue->item (assoc cfg :import-open? true)
                                           (assoc bug :state "closed")))))
        ;; a lane label alone imports, closed too
        (is (true? (:import? (issue->item cfg
                                          (assoc issue
                                            :labels [{:name "lane:doing"}]
                                            :state "closed")))))
        (is (= {:title "Fix it"
                :body ""
                :labels ["bug" "lane:done"]
                :state "closed"}
               (issue-patch cfg
                            {:card/title "Fix it"
                             :card/body nil
                             :card/lane :done
                             :card/tags #{"bug"}})))
        ;; the repo's name in any case
        (is (= (event-items cfg
                            {:event "issues"
                             :payload {:action "edited"
                                       :issue issue
                                       :repository {:full_name "O/R"}}})
               [(issue->item cfg issue)]))
        (is (= []
               (event-items cfg
                            {:event "issues"
                             :payload {:action "deleted"
                                       :issue issue
                                       :repository {:full_name "o/r"}}})))
        (is (= []
               (event-items cfg
                            {:event "label"
                             :payload {:action "deleted"
                                       :repository {:full_name "o/r"}}})))))))

(deftest factory-test
  ;; a config it cannot run is refused before anything starts
  (is (like? {:error/message
                "Invalid GitHub connector config: repo should be owner/repo"}
             (thrown (fn []
                       ((factory nil nil)
                         {:connector/id "k"
                          :connector/config {:repo "not a repo"}})))))
  (is (like? {:error/data {:type :invalid}}
             (thrown (fn []
                       ((factory nil nil)
                         {:connector/id "k"
                          :connector/config {:repo "o/r" :colour "red"}})))))
  ;; no `.` or `..`, which would leave the repo's API paths
  (is (like? {:error/message
                "Invalid GitHub connector config: repo should be owner/repo"}
             (thrown (fn []
                       ((factory nil nil)
                         {:connector/id "k"
                          :connector/config {:repo "../.."}})))))
  (is (like? {:error/data {:type :invalid}}
             (thrown (fn []
                       ((factory nil nil)
                         {:connector/id "k"
                          :connector/config {:repo "o/.."}})))))
  ;; the installation is never taken from the config
  (is (like? {:error/data {:type :invalid}}
             (thrown (fn []
                       ((factory nil nil)
                         {:connector/id "k"
                          :connector/config {:repo "o/r"
                                             :installation-id 1}})))))
  ;; a repo the App's config does not list
  (is
    (like?
      {:error/message
         "victim/private is not among the repos this server's GitHub App may mirror"}
      (thrown (fn []
                ((factory {:repos #{"o/r"}} nil)
                  {:connector/id "k"
                   :connector/config {:repo "victim/private"}}))))))
