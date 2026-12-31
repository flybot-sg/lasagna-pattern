(ns sg.flybot.playground.ui.core.sandbox-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.testing :refer [like?]]
            [sg.flybot.playground.common.data :as data]
            [sg.flybot.playground.ui.core.sandbox :refer
             [execute! make-sources make-store store-schema]]))

(deftest make-store-test
  ;; schema is pull-able data in the store
  (is (like? vector?
             (let [srcs (make-sources data/default-data)
                   store (make-store srcs)]
               (get-in (execute! store store-schema '{:schema ?s})
                       [:result 's :schema]))))
  ;; seed mutation restores initial data with correct IDs
  (is (= [1 2 3]
         (let [srcs (make-sources data/default-data)
               store (make-store srcs)]
           (execute! store
                     store-schema
                     '{:users {[nil {:name "Dave" :email "d@e" :role :user}]
                                 ?_}})
           (execute! store store-schema '{:seed {[nil {}] ?_}})
           (let [users (-> (execute! store store-schema '{:users ?all})
                           :result
                           (get 'all))]
             (sort (mapv :id users))))))
  ;; a partial success holds its errors next to the vars
  (is (= '{v "1.0.0"
           :errors [{:code :forbidden :reason "Admin only" :path [:admin]}]}
         (let [store (make-store (make-sources data/default-data))]
           (:result (execute! store
                              store-schema
                              '{:config {:version ?v} :admin {:stats ?s}}))))))

(deftest execute!-test
  ;; read a scalar
  (is (like? {'cfg map?}
             (let [srcs (make-sources data/default-data)
                   store (make-store srcs)]
               (:result (execute! store store-schema '{:config ?cfg})))))
  ;; read a collection (ILookup-backed)
  (is (like? vector?
             (let [srcs (make-sources data/default-data)
                   store (make-store srcs)]
               (get-in (execute! store store-schema '{:users ?all})
                       [:result 'all])))))
