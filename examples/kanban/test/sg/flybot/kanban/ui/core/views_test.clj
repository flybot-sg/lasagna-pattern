(ns sg.flybot.kanban.ui.core.views-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.kanban.board :as board]
            [sg.flybot.kanban.ui.core.state :as state]
            [sg.flybot.kanban.ui.core.views :refer [app connector-state]]))

(deftest connector-state-test
  ;; an error since its last reconcile: failing; one before it: running
  (is (= "failing"
         (first (connector-state {:running? true
                                  :ready? true
                                  :reconciled-at 5
                                  :error {:at 9 :message "x"}}))))
  (is (= "running"
         (first (connector-state {:running? true
                                  :ready? true
                                  :reconciled-at 9
                                  :error {:at 5 :message "x"}})))))

(deftest app-test
  (let [s (-> state/initial
              (assoc :status :ready
                     :me {:name "Ann" :memberships {"a" :editor}})
              (state/board-result {'projects [{:project/id "a"
                                               :project/name "Alpha"
                                               :project/lanes
                                                 board/default-lanes}]
                                   'cards [{:card/id "c1"
                                            :card/project "a"
                                            :card/title "One"
                                            :card/lane :todo
                                            :card/rank "V"}]}))
        texts (fn texts [h] (filter string? (tree-seq coll? seq h)))]
    (is (= "One" (some #{"One"} (texts (app s)))))
    (is (= "+ Add a card" (some #{"+ Add a card"} (texts (app s)))))
    ;; a viewer cannot add cards
    (is (nil? (some #{"+ Add a card"}
                    (texts (app (assoc-in s [:me :memberships "a"] :viewer))))))
    (is (= "Log in with Google"
           (some #{"Log in with Google"}
                 (texts (app (assoc s :status :logged-out))))))
    ;; history entries in the same millisecond keep apart
    (let [keys-of (fn keys-of [h tag]
                    (keep #(when (and (vector? %) (= tag (first %)))
                             (:replicant/key (second %)))
                          (tree-seq coll? seq h)))]
      (is (= 3
             (let [h (app (assoc s
                            :editing {:id "c1" :title "" :body "" :tags ""}
                            :history
                              [{:event :created :lane :todo :at 1 :by "Ann"}
                               {:event :moved :lane :doing :at 2 :by "Ann"}
                               {:event :moved :lane :done :at 2 :by "Bob"}]))]
               (count (distinct (keys-of h :li))))))
      ;; settings: for admins; a lane with cards says so and stays
      (is (nil? (some #{"Settings"} (texts (app s)))))
      (let [a (-> s
                  (assoc-in [:me :memberships "a"] :admin))]
        (is (= "Settings" (some #{"Settings"} (texts (app a)))))
        (is (= ["1 card" "Loading…"]
               (let [h (app (state/open-settings a))]
                 [(some #{"1 card"} (texts h))
                  (some #{"Loading…"} (texts h))])))
        (is
          (=
            "This server runs no kinds of connector. GitHub needs KANBAN_GITHUB_APP."
            (some
              #{"This server runs no kinds of connector. GitHub needs KANBAN_GITHUB_APP."}
              (texts (app (-> (state/open-settings a)
                              (assoc-in [:settings :connectors] [])))))))
        (is (= ["o/r" "Running" "Add GitHub connector"]
               (let [h (app (-> (state/open-settings a)
                                (update :settings assoc
                                        :systems [:github]
                                        :connectors [{:connector/id "k1"
                                                      :connector/system :github
                                                      :connector/config
                                                        {:repo "o/r"}
                                                      :connector/status
                                                        {:running? true
                                                         :ready? true}}])))]
                 [(some #{"o/r"} (texts h)) (some #{"Running"} (texts h))
                  (some #{"Add GitHub connector"} (texts h))])))
        ;; progress: loading, then a failure to retry, the last flow kept under it
        (let [p (assoc s :view :progress)]
          (is (= "Loading…" (some #{"Loading…"} (texts (app p)))))
          (is (= [nil "Try again"]
                 (let [h (app (assoc p :flow-error "Failed to fetch"))]
                   [(some #{"Loading…"} (texts h))
                    (some #{"Try again"} (texts h))]))))))))
