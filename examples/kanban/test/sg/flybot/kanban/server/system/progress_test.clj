(ns sg.flybot.kanban.server.system.progress-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.kanban.board :as board]
            [sg.flybot.kanban.server.system.progress :refer
             [day-ends events flow state-at timelines]]))

(deftest events-test
  (let [tl (get (timelines [["c" :card/lane :todo true 1 100 "ann"]
                            ["c" :card/lane :todo false 2 200 "bob"]
                            ["c" :card/lane :doing true 2 200 "bob"]
                            ["c" :card/archived? true true 3 300 "ann"]
                            ["c" :card/archived? true false 4 400 "ann"]
                            ["c" :card/archived? false true 4 400 "ann"]
                            ;; another transaction in the same millisecond
                            ["c" :card/lane :doing false 5 400 "bob"]
                            ["c" :card/lane :done true 5 400 "bob"]])
                "c")]
    (is (= [{:at 100 :by "ann" :event :created :lane :todo}
            {:at 200 :by "bob" :event :moved :lane :doing}
            {:at 300 :by "ann" :event :archived}
            {:at 400 :by "ann" :event :restored}
            {:at 400 :by "bob" :event :moved :lane :done}]
           (events tl)))
    (is (nil? (state-at tl 50)))
    (is (= {:archived? false :lane :doing} (state-at tl 250)))
    (is (= {:archived? true :lane :doing} (state-at tl 350)))
    (is (= {:archived? false :lane :done} (state-at tl 400)))))

(deftest flow-test
  (let [day (* 24 60 60 1000)
        now (+ (* 10 day) (* 12 60 60 1000))]
    ; noon UTC, day 10
    (is (= [["1970-01-09" 777599999] ["1970-01-10" 863999999]
            ["1970-01-11" 907200000]]
           (day-ends now 3 0)))
    ;; at +08:00, noon UTC is 20:00 the same day
    (is (= ["1970-01-10" "1970-01-11"] (mapv first (day-ends now 2 480))))
    (let [p {:project/id "p" :project/lanes board/default-lanes}
          tls {"a" [{:at (* 8 day) :lane :todo}
                    {:at (+ (* 9 day) 5) :lane :doing}
                    {:at (+ (* 10 day) 5) :lane :done}]
               "b" [{:at (* 9 day) :lane :backlog}]
               "c" [{:at (* 8 day) :lane :review}
                    {:at (+ (* 10 day) 9) :archived? true}]
               "d" [{:at (* 8 day) :lane :gone}]}
          ; a lane the project no longer has
          f (flow p tls (day-ends now 3 0))]
      (is (= [["1970-01-09" {:todo 1 :review 1 :backlog 1}]
              ["1970-01-10" {:doing 1 :review 1 :backlog 2}]
              ["1970-01-11" {:done 1 :backlog 2}]]
             (mapv (juxt :date #(into {} (remove (comp zero? val)) (:counts %)))
               (:days f))))
      (is (= 1 (:done-recently f)))
      (is (= 172800005 (:lead-time-ms f)))
      (is (= 0 (:in-progress f))))))
