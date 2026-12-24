(ns sg.flybot.pullable.collection-test
  "The CLJS branches of collection. The RCT blocks test the rest, on CLJ and
   CLR."
  (:require
   [clojure.test :refer [deftest is testing]]
   [sg.flybot.pullable.collection :as coll]
   [sg.flybot.pullable.collection.malli :refer [wire-form]]))

(def alice {:id 1 :name "Alice"})
(def bob {:id 2 :name "Bob"})

(defn- users []
  (coll/collection (coll/atom-source {:initial [alice bob]})))

(deftest collection-read-test
  (doseq [[label c] {"collection"   (users)
                     "read-only"    (coll/read-only (users))
                     "wrap-mutable" (coll/wrap-mutable (users) coll/mutate!)}]
    (testing label
      (is (= alice (get c {:id 1})))
      (is (= :none (get c {:id 9} :none)))
      (is (= [alice bob] (seq c)))
      (is (= 2 (count c)))
      (is (= {:users [alice bob]} (coll/realize {:users c}))))))

(deftest lookup-read-test
  (doseq [wrap [identity coll/read-only #(coll/wrap-mutable % coll/mutate!)]
          :let [c (wrap (coll/lookup {:id 1 :slug (delay "alice")}))]]
    (is (= "alice" (:slug c)))
    (is (= :none (get c :email :none)))
    (is (not (seqable? c)))
    (is (= {:id 1 :slug "alice"} (coll/realize c)))))

(deftest write-test
  (let [c (users)]
    (is (= {:id 3 :name "Carol"} (coll/run-key c [nil {:name "Carol"}])))
    (is (= {:id 1 :name "Al"} (coll/run-key c [{:id 1} {:name "Al"}])))
    (is (true? (coll/run-key c [{:id 2} nil])))
    (is (= [1 3] (map :id c))))
  (testing "a read-only collection refuses a write"
    (is (coll/error? (coll/run-key (coll/read-only (users)) [nil {:name "Eve"}]))))
  (testing "a wrapper runs its own function"
    (doseq [c [(users) (coll/lookup {:id 1})]]
      (is (= [nil {:name "Eve"}]
             (coll/run-key (coll/wrap-mutable c (fn [_ q v] [q v])) [nil {:name "Eve"}]))))))

(deftest wire-form-test
  (is (= [:re "a+"] (wire-form [:re #"a+"]))))
