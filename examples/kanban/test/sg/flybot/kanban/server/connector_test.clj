(ns sg.flybot.kanban.server.connector-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.kanban.server.connector :refer
             [inbound-changes normalize outbound-fields undo]]))

(deftest outbound-fields-test
  (let [attrs #{:card/title :card/lane :card/archived?}]
    (is (= {:card/title "T" :card/lane nil :card/archived? false}
           (normalize attrs {:card/title "T" :card/rank "a"})))
    (let [link {:link/synced
                  {:card/title "T" :card/lane :todo :card/archived? false}
                :link/seen
                  {:card/title "T" :card/lane :todo :card/archived? false}
                :link/remote-at 10}
          card {:card/id "c" :card/title "T" :card/lane :todo}]
      ;; an external rename
      (is (= {:set {:card/title "U"}
              :synced {:card/title "U" :card/lane :todo :card/archived? false}
              :seen {:card/title "U" :card/lane :todo :card/archived? false}}
             (inbound-changes attrs
                              link
                              card
                              {:remote-at 11
                               :fields {:card/title "U" :card/lane :todo}})))
      ;; late: dropped
      (is (nil? (inbound-changes attrs
                                 link
                                 card
                                 {:remote-at 9
                                  :fields {:card/title "U" :card/lane :todo}})))
      ;; as old as the last one seen, other fields: an edit within the same second, taken
      (is (= {:card/title "U"}
             (:set (inbound-changes attrs
                                    link
                                    card
                                    {:remote-at 10
                                     :fields {:card/title "U"
                                              :card/lane :todo}}))))
      ;; as old, the same fields: a repeated delivery, dropped
      (is (nil? (inbound-changes attrs
                                 link
                                 card
                                 {:remote-at 10
                                  :fields {:card/title "T" :card/lane :todo}})))
      ;; ... even once our rename has been written out: the copy predates it
      (is (nil? (inbound-changes attrs
                                 (assoc-in link [:link/synced :card/title] "V")
                                 (assoc card :card/title "V")
                                 {:remote-at 10
                                  :fields {:card/title "T" :card/lane :todo}})))
      ;; an event saying more than the state: kept as listed, so a listed copy is the same
      (is (= {:card/title "T" :card/lane :done :card/archived? false}
             (:seen (inbound-changes attrs
                                     link
                                     card
                                     {:remote-at 11
                                      :fields {:card/title "T" :card/lane nil}
                                      :listed {:card/title "T"
                                               :card/lane :done}}))))
      ;; unchanged outside, while the card moved in the app: the app's move stays
      (is (= {}
             (:set (inbound-changes attrs
                                    link
                                    (assoc card :card/lane :doing)
                                    {:remote-at 12
                                     :fields {:card/title "T"
                                              :card/lane :todo}}))))
      ;; our own write coming back
      (is (= {}
             (:set
               (inbound-changes
                 attrs
                 (assoc link
                   :link/pushing
                     {:card/title "T" :card/lane :doing :card/archived? false})
                 (assoc card :card/lane :done)
                 {:remote-at 12 :fields {:card/title "T" :card/lane :doing}}))))
      ;; changed outside to what the card already has: nothing to set, synced follows
      (is (= {:set {}
              :synced {:card/title "T" :card/lane :doing :card/archived? false}}
             (dissoc (inbound-changes attrs
                                      link
                                      (assoc card :card/lane :doing)
                                      {:remote-at 12
                                       :fields {:card/title "T"
                                                :card/lane :doing}})
               :seen)))
      ;; a blank title outside leaves the card's
      (is (= {}
             (:set (inbound-changes attrs
                                    link
                                    card
                                    {:remote-at 12
                                     :fields {:card/title " "
                                              :card/lane :todo}}))))
      ;; naming no lane leaves the card's, and the one synced
      (is (= {:set {:card/title "U"}
              :synced {:card/title "U" :card/lane :todo :card/archived? false}}
             (dissoc (inbound-changes attrs
                                      link
                                      (assoc card :card/lane :doing)
                                      {:remote-at 12
                                       :fields {:card/title "U" :card/lane nil}
                                       :no-lane? true})
               :seen)))
      (is (nil? (outbound-fields attrs link card)))
      (is (= {:card/title "T" :card/lane :doing :card/archived? false}
             (outbound-fields attrs link (assoc card :card/lane :doing))))
      ;; blank outside, the ref on the card: the blank title goes out, until renamed in the app
      (let [blank (-> link
                      (assoc :link/ref "o/r#3")
                      (assoc-in [:link/synced :card/title] ""))]
        (is (nil?
              (outbound-fields attrs blank (assoc card :card/title "o/r#3"))))
        (is (= ""
               (:card/title (outbound-fields attrs
                                             blank
                                             (assoc card
                                               :card/title "o/r#3"
                                               :card/lane :doing)))))
        (is (= "Named"
               (:card/title (outbound-fields attrs
                                             blank
                                             (assoc card
                                               :card/title "Named")))))))))

(deftest undo-test
  (let [before {:link/synced {:card/title "T" :card/lane :todo}
                :link/remote-at 10}
        after {:link/synced {:card/title "U" :card/lane :todo}
               :link/remote-at 11}]
    (is (= before (undo before after after)))
    ;; a push that finished meanwhile synced the lane: it stays
    (is (= {:link/synced {:card/title "T" :card/lane :doing}
            :link/remote-at 10
            :link/pushing nil}
           (undo before
                 after
                 {:link/synced {:card/title "U" :card/lane :doing}
                  :link/remote-at 11
                  :link/pushing nil})))
    ;; a newer item was seen meanwhile: its time stays
    (is (= 12
           (:link/remote-at
             (undo before after (assoc after :link/remote-at 12)))))
    ;; the item last seen goes back with its time
    (let [seen-before (assoc before :link/seen {:card/title "T"})
          seen-after (assoc after :link/seen {:card/title "U"})]
      (is (= [10 {:card/title "T"}]
             ((juxt :link/remote-at :link/seen)
               (undo seen-before seen-after seen-after)))))))
