(ns sg.flybot.lasagna.sync.editscript-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.client-view :as client-view]
            [sg.flybot.lasagna.sync.editscript :refer [delta]]))

(deftest delta-test
  (let [d (delta)]
    ;; scripts are minimal by editscript's size measure: inserting an element
    ;; is one :+ ...
    (is (= [[['posts 1] :+ {:id 2 :t "b"}]]
           (sync/diff d
                      '{posts [{:id 1 :t "a"} {:id 3 :t "c"}]}
                      '{posts [{:id 1 :t "a"} {:id 2 :t "b"} {:id 3 :t "c"}]})))
    ;; ... unless editing in place is smaller, as with tiny elements
    (is (= [[[1 :id] :r 2] [[2] :+ {:id 3}]]
           (sync/diff d [{:id 1} {:id 3}] [{:id 1} {:id 2} {:id 3}])))
    ;; removal is explicit, so it is never confused with a nil value
    (is (= [[[:b] :-]] (sync/diff d {:a 1 :b nil} {:a 1})))
    (is (true? (let [old '{posts [{:id 1 :title "a"}]}
                     new '{posts [{:id 1 :title "b"} {:id 2}]}]
                 (= new (sync/patch d old (sync/diff d old new))))))
    ;; combined deltas apply as one
    (is (true? (let [a {:x 1}
                     b {:x 2 :y 1}
                     c {:y 2}]
                 (= c
                    (sync/patch
                      d
                      a
                      (sync/combine d (sync/diff d a b) (sync/diff d b c)))))))
    ;; end to end through the registry and client
    (let [db (atom {:posts [{:id 1}]})
          s1 (sync/subscribe (sync/registry {:delta d})
                             :s
                             {:pattern '{:posts ?posts} :data #(deref db)})]
      (swap! db update :posts conj {:id 2})
      (let [s2 (sync/notify (first s1))]
        (is (= [[['posts 1] :+ {:id 2}]] (:delta (first (second s2)))))
        (is (= '{posts [{:id 1} {:id 2}]}
               (:result (client-view/view (reduce sync/receive
                                            (sync/client {:delta d})
                                            (concat (second s1) (second s2)))
                                          :s))))))))
