(ns sg.flybot.kanban.ui.core.state-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.kanban.board :as board]
            [sg.flybot.kanban.ui.core.state :refer
             [add-lane add-toast board-result can-edit? connector-form
              current-project edits flow-replied flow-requested flow-reset
              form-config initial lane-counts lane-id-for lanes move-lane
              open-settings remove-lane remove-toast rename-lane settings-edits
              settings-problem start-editing]]))

(def ^:private s
  (board-result initial
                {'projects [{:project/id "b"
                             :project/name "Beta"
                             :project/lanes board/default-lanes}
                            {:project/id "a"
                             :project/name "Alpha"
                             :project/lanes board/default-lanes}]
                 'cards [{:card/id "c1"
                          :card/project "a"
                          :card/title "One"
                          :card/lane :todo
                          :card/rank "V"
                          :card/tags #{"ui"}}
                         {:card/id "c2"
                          :card/project "b"
                          :card/title "Two"
                          :card/lane :todo
                          :card/rank "V"}]}))

(def ^:private t
  (-> s
      (assoc-in [:board :cards 2]
                {:card/id "c3"
                 :card/project "a"
                 :card/title "Old"
                 :card/lane :old
                 :card/rank "V"
                 :card/archived? true})
      open-settings))

(deftest board-result-test
  ;; the first project by name is selected
  (is (= "a" (:project s)))
  ;; a selection that is still there is kept
  (is (= "b"
         (:project (board-result (assoc s :project "b")
                                 {'projects (get-in s [:board :projects])
                                  'cards []})))))

(deftest current-project-test
  (is (= "Alpha" (:project/name (current-project s)))))

(deftest admin?-test
  (is (false? (can-edit? (assoc s :me {:memberships {"a" :viewer}}))))
  (is (true? (can-edit? (assoc s :me {:memberships {"a" :editor}})))))

(deftest lanes-test
  (is (= [[:backlog 0] [:todo 1] [:doing 0] [:review 0] [:done 0]]
         (mapv (juxt :lane/id (comp count :cards)) (lanes s)))))

(deftest start-editing-test
  (is (= {:id "c1" :title "One" :body "" :tags "ui"}
         (:editing (start-editing s "c1")))))

(deftest edits-test
  (is (= {:card/tags #{"ui" "api"}}
         (edits (-> (start-editing s "c1")
                    (update :editing assoc :title " One " :tags "ui, api")))))
  (is (= {:card/tags nil}
         (edits (-> (start-editing s "c1")
                    (update :editing assoc :tags ""))))))

(deftest open-settings-test
  ;; settings: a draft of the name and lanes
  (is (= "Alpha" (get-in t [:settings :name]))))

(deftest lane-id-for-test
  (let [ids (map :lane/id board/default-lanes)]
    (is (= :in-qa (lane-id-for ids "In QA!")))
    (is (= :doing-2 (lane-id-for ids " Doing ")))
    (is (= :lane (lane-id-for ids "完成")))
    (is (= :lane-2nd-pass (lane-id-for ids "2nd pass")))
    ;; short enough for its label, `lane:<id>`, suffix and all
    (is (= 45 (count (name (lane-id-for [] (apply str (repeat 40 "ab")))))))
    (is (= "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-2"
           (let [long (apply str (repeat 45 "a"))]
             (name (lane-id-for [(keyword long)] long)))))))

(deftest add-lane-test
  ;; a lane removed earlier, whose archived card is still there, keeps its id
  (is (= :old-2
         (-> t
             (assoc-in [:settings :lanes] [{:lane/id :todo :lane/name "To do"}])
             (assoc-in [:settings :new-lane] "Old")
             add-lane
             (get-in [:settings :lanes 1 :lane/id])))))

(deftest lane-counts-test (is (= {:todo 1} (lane-counts t))))

(deftest settings-problem-test
  (is (nil? (settings-problem t)))
  (is (= "The project needs a lane"
         (settings-problem (assoc-in t [:settings :lanes] []))))
  (is (= "Every lane needs a name" (settings-problem (rename-lane t 0 " "))))
  (is (= "The project needs a name"
         (settings-problem (assoc-in t [:settings :name] "")))))

(deftest settings-edits-test
  (is (= {} (settings-edits t)))
  ;; a lane added, renamed, moved, moved out of bounds, and one removed
  (is (= [""
          {:project/name "Alpha 2"
           :project/lanes [{:lane/id :todo :lane/name "Next"}
                           {:lane/id :backlog :lane/name "Backlog"}
                           {:lane/id :review :lane/name "Review"}
                           {:lane/id :done :lane/name "Done"}
                           {:lane/id :qa :lane/name "QA"}]}]
         (let [t (-> t
                     (assoc-in [:settings :name] " Alpha 2 ")
                     (assoc-in [:settings :new-lane] "QA")
                     add-lane
                     (rename-lane 1 "Next ")
                     (move-lane 1 -1)
                     (move-lane 0 -1)
                     (remove-lane 2))]
           [(get-in t [:settings :new-lane]) (settings-edits t)]))))

(deftest form-config-test
  (is (= {:repo "o/r" :import-open? true}
         (form-config {:repo "o/r"}
                      (assoc (connector-form {:repo "o/r"})
                        :import-open? true)))))

(deftest flow-replied-test
  ;; two flow requests in flight: only the latest's reply counts
  (is (= [{:days [:new]} false]
         (let [[s a] (flow-requested initial)
               [s b] (flow-requested s)
               s (flow-replied s b {:days [:new]} nil)
               s (flow-replied s a {:days [:old]} nil)]
           [(:flow s) (:flow-loading? s)])))
  ;; still loading until the latest replies
  (is (true? (let [[s a] (flow-requested initial)
                   [s _] (flow-requested s)]
               (:flow-loading? (flow-replied s a {:days [:old]} nil)))))
  ;; a reply for the project selected before: dropped
  (is (nil? (let [[s a] (flow-requested initial)
                  s (flow-reset s)]
              (:flow (flow-replied s a {:days [:other-project]} nil)))))
  ;; nothing back, or a failure: an error to show, the last flow kept
  (is (= [{:days [:kept]} "Progress is not available for this project"]
         (let [[s n] (flow-requested (assoc initial :flow {:days [:kept]}))]
           ((juxt :flow :flow-error) (flow-replied s n nil nil)))))
  (is (= "Failed to fetch"
         (let [[s n] (flow-requested initial)]
           (:flow-error (flow-replied s n nil "Failed to fetch"))))))

(deftest remove-toast-test
  (is (= [{:id 2 :type :info :message "y"}]
         (-> initial
             (add-toast :error "x")
             (add-toast :info "y")
             (remove-toast 1)
             :toasts))))
