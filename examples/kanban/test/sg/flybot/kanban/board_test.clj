(ns sg.flybot.kanban.board-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.kanban.board :refer
             [card-problem default-lanes lane-cards move-card rank-between]]
            [sg.flybot.lasagna.sync.lww :as lww]
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(deftest card-problem-test
  (let [p {:project/id "p1" :project/lanes default-lanes}
        c {:card/id "c1"
           :card/project "p1"
           :card/title "Write tests"
           :card/lane :todo
           :card/rank "V"}]
    (is (nil? (card-problem p c true)))
    (is (nil? (card-problem p
                            (assoc c
                              :card/tags #{"infra"}
                              :card/archived? false)
                            true)))
    (is (= "No lane :nowhere in this project"
           (card-problem p (assoc c :card/lane :nowhere) true)))
    ;; a lane removed since, and other edits: they pass
    (is (nil? (card-problem p (assoc c :card/lane :nowhere) false)))
    (is (like? #"^Invalid card"
               (card-problem p (assoc c :card/title "  ") true)))
    (is (like? #"^Invalid card"
               (card-problem p (assoc c :card/created-by "u1") true)))
    ;; a rank ending in the zero digit, before which nothing could be placed
    (is (like? #"^Invalid card"
               (card-problem p (assoc c :card/rank "V0") true)))
    (is (like? #"^Invalid card"
               (card-problem p (assoc c :card/rank "0") true)))))

(deftest rank-between-test
  (is (like? {:error/data {:before "b" :after "a"}}
             (thrown (fn [] (rank-between "b" "a")))))
  ;; inserting anywhere, again and again, keeps the order
  (is (= [true true]
         (let [ranks
                 (reduce (fn [rs i]
                           (let [k (mod (* 7 i) (inc (count rs)))
                                 r (rank-between (get rs (dec k)) (get rs k))]
                             (vec (concat (subvec rs 0 k) [r] (subvec rs k)))))
                   []
                   (range 300))]
           [(= ranks (sort ranks)) (= (count ranks) (count (set ranks)))]))))

(deftest parse-tags-test
  (let [cards [{:card/id "a" :card/project "p" :card/lane :todo :card/rank "F"}
               {:card/id "b" :card/project "p" :card/lane :todo :card/rank "V"}
               {:card/id "c" :card/project "p" :card/lane :doing :card/rank "V"}
               {:card/id "d"
                :card/project "p"
                :card/lane :todo
                :card/rank "k"
                :card/archived? true}]
        p {:project/id "p" :project/lanes default-lanes}]
    (is (= ["a" "b"] (mapv :card/id (lane-cards cards p :todo))))
    ;; a card in a lane the project no longer has shows in the first lane
    (is (= ["c"]
           (mapv :card/id
             (lane-cards
               cards
               (update p :project/lanes #(remove (comp #{:doing} :lane/id) %))
               :backlog))))
    ;; moving before a card that ties with the one before it: the tied run moves after it
    ;; replica data, as `conn/change!` gives it
    (let [data {:projects (conj (lww/entity-coll :project/id) p)
                :cards (into (lww/entity-coll :card/id)
                             [{:card/id "a"
                               :card/project "p"
                               :card/lane :todo
                               :card/rank "V"}
                              {:card/id "b"
                               :card/project "p"
                               :card/lane :todo
                               :card/rank "V"}
                              {:card/id "c"
                               :card/project "p"
                               :card/lane :todo
                               :card/rank "X"}
                              {:card/id "d"
                               :card/project "p"
                               :card/lane :doing
                               :card/rank "V"}])}
          order (fn order [data lane]
                  (mapv :card/id (lane-cards (:cards data) p lane)))]
      (is (= ["a" "d" "b" "c"] (order (move-card data "d" :todo "b") :todo)))
      (is (= ["d" "a" "b" "c"] (order (move-card data "d" :todo "a") :todo)))
      (is (= ["a" "b" "c" "d"] (order (move-card data "d" :todo nil) :todo)))
      (is (= ["b" "a" "c"] (order (move-card data "a" :todo "c") :todo))))))
