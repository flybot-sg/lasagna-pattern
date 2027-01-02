(ns sg.flybot.lasagna.sync.client-view-test
  (:require [clojure.test :as t]
            [sg.flybot.lasagna.sync.client-view :refer [with-pending view]]))

#?(:clj
     (t/deftest with-pending-kept-1
       (t/is
         (= (let [c (reduce (fn [c i]
                              (first (with-pending c :s i {[:posts i] 1})))
                      {:sg.flybot.lasagna.sync/views
                         {:s {:mode :replica :version 1 :state {} :pending {}}}}
                      (range 9))]
              (vec (sort (keys (view c :s)))))
            [:mode :order :pending :state :version]))))

#?(:clj (t/deftest with-pending-kept-2
          (t/is
            (= (let [made (fn [ids]
                            (reduce (fn [c i]
                                      (first
                                        (with-pending c :s i {[:posts i] 1})))
                              {:sg.flybot.lasagna.sync/views {:s {:mode :replica
                                                                  :version 1
                                                                  :state {}
                                                                  :pending {}}}}
                              ids))]
                 (= (view (made (range 9)) :s)
                    (view (made (reverse (range 9))) :s)))
               false))))
