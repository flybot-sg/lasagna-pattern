(ns sg.flybot.lasagna.sync.store-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.lasagna.sync :as sync]
            #?(:clj [sg.flybot.lasagna.sync.store :refer
                     [file-store memory-store]]
               :default [sg.flybot.lasagna.sync.store :refer [memory-store]])
            #?(:clj clojure.java.io)))

(defn- sync-call
  [f & args]
  (let [r (atom nil)]
    (apply f (concat args [#(reset! r %)]))
    @r))

(deftest memory-store-test
  (let [m (memory-store)]
    (is (= {:result :a} (sync-call sync/save-item m :a {:x 1})))
    (is (= {:result {:x 1}} (sync-call sync/load-item m :a)))
    (is (= {:result #{:a}} (sync-call sync/item-keys m)))
    (is (= {:result :a} (sync-call sync/remove-item m :a)))
    (is (= {:result nil} (sync-call sync/load-item m :a)))))

#?(:clj (deftest memory-store-test-2
          ;; the file store survives a restart, with EDN values of any shape
          (let [path (str (System/getProperty "java.io.tmpdir")
                          "/lasagna-sync-store-test-"
                          (random-uuid)
                          ".edn")
                value {:pattern '{:posts {{:post/id 1} ?p}}
                       :state {:cells {[:a {:id 1}] 1}}
                       :id (random-uuid)}]
            (is (= {:result [:sub 1]}
                   (sync-call sync/save-item (file-store path) [:sub 1] value)))
            (is (= (:result
                     (sync-call sync/load-item (file-store path) [:sub 1]))
                   value))
            (is (= {:result #{[:sub 1]}}
                   (sync-call sync/item-keys (file-store path))))
            (is (= {:result [:sub 1]}
                   (sync-call sync/remove-item (file-store path) [:sub 1])))
            (is (= {:result #{}} (sync-call sync/item-keys (file-store path))))
            ;; concurrent saves: every one of them is in the file afterwards
            (let [fs (file-store path)]
              (run! deref
                    (doall (for [i (range 50)]
                             (future (sync-call sync/save-item fs i i)))))
              (is (= 50
                     (count (:result (sync-call sync/item-keys
                                                (file-store path))))))
              ;; a failed write is an error, not silence, and is not remembered either
              (let [bad (file-store "/dev/null/x/store.edn")]
                (is (= :store
                       (-> (sync-call sync/save-item bad :k 1)
                           :error
                           :type)))
                (is (= {:result nil} (sync-call sync/load-item bad :k)))
                (is (true? (.delete (clojure.java.io/file path)))))))))
