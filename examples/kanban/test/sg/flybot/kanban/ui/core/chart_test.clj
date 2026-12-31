(ns sg.flybot.kanban.ui.core.chart-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.kanban.ui.core.chart :refer
             [bands chart gap layout legend]]))

(def ^:private lanes
  [{:lane/id :a :lane/name "A"} {:lane/id :b :lane/name "B"}
   {:lane/id :c :lane/name "C"}])

(deftest bands-test
  (is (= [["A" 1] ["B" 3] ["C" 5]] (mapv (juxt :name :slot) (bands lanes))))
  (let [seven (mapv #(hash-map :lane/id % :lane/name (name %))
                [:a :b :c :d :e :f :g])]
    (is (= [["a" #{:a} 1] ["In progress (5 lanes)" #{:b :c :d :e :f} 3]
            ["g" #{:g} 5]]
           (mapv (juxt :name :lanes :slot) (bands seven))))))

(deftest layout-test
  (let [l (layout {:lanes lanes
                   :days [{:date "d1" :counts {:a 2 :b 0 :c 0}}
                          {:date "d2" :counts {:a 1 :b 1 :c 2}}]})]
    (is (= [0 1 2 3 4] (mapv :value (:ticks l))))
    ;; the last lane at the bottom; the topmost segment rounds; gaps between
    (is (= [["C" 2 nil] ["B" 1 nil] ["A" 1 true]]
           (mapv (juxt :name :n :top?) (:segments (second (:columns l))))))
    (is (= [104.0 true]
           (let [[c b] (:segments (second (:columns l)))]
             [(:h c) (== (:y c) (+ (:y b) (:h b) gap))])))
    ;; widths: at most 24px, centred in the day
    (is (= 24 (:w (first (:columns l)))))))

(deftest chart-test
  ;; one day is a tab stop: the last, or the hovered one
  (let [stops (fn stops [h]
                (keep #(when (and (vector? %) (= :rect.hit (first %)))
                         (:tabindex (second %)))
                      (tree-seq coll? seq h)))
        f {:lanes lanes
           :days [{:date "d1" :counts {}} {:date "d2" :counts {}}
                  {:date "d3" :counts {}}]}]
    (is (= [-1 -1 0] (stops (chart f nil))))
    (is (= [0 -1 -1] (stops (chart f 0))))))

(deftest legend-test
  ;; keys stay apart when two lanes share a name
  (is (= [1 5]
         (let [h (legend [{:lane/id :a :lane/name "Same"}
                          {:lane/id :b :lane/name "Same"}])]
           (map (comp :replicant/key second) (nth h 1))))))
