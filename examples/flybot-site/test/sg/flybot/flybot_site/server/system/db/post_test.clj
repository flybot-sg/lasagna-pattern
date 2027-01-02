(ns sg.flybot.flybot-site.server.system.db.post-test
  (:require [clojure.test :as t :refer [deftest is]]
            [sg.flybot.flybot-site.server.system.db :as db]
            [sg.flybot.flybot-site.server.system.db.post :as post :refer
             [post-history posts]]
            [sg.flybot.lasagna.collection :as coll]
            [datahike.api :as d]))

(deftest post-history-test
  (let [conn (db/create-conn!)]
    (db/create-user!
      conn
      #:user{:id "u1" :email "a@b.com" :name "Alice" :picture ""})
    (let [p (db/posts conn)]
      (coll/mutate! p
                    nil
                    {:post/title "V1" :post/content "first" :post/author "u1"})
      ;; Unedited post has no history
      (is (= 0 (count (post-history @conn 1))))
      ;; After one edit, history has 1 entry (the previous version)
      (coll/mutate! p {:post/id 1} {:post/title "V2" :post/content "second"})
      (is (= 1 (count (post-history @conn 1))))
      (is (= "V1" (:post/title (first (post-history @conn 1)))))
      (is (= "Alice"
             (:user/name (:post/author (first (post-history @conn 1))))))
      ;; Deleted post's ID is never reused
      (coll/mutate! p {:post/id 1} nil)
      (is (= 2
             (:post/id (coll/mutate! p
                                     nil
                                     {:post/title "New"
                                      :post/content "x"
                                      :post/author "u1"}))))
      ;; New post has no history (never edited)
      (is (= 0 (count (post-history @conn 2))))
      ;; Deleted post returns nil history
      (is (nil? (post-history @conn 1)))
      (db/release-conn! conn))))

(deftest posts-test
  (let [conn (db/create-conn!)]
    (db/create-user! conn
                     #:user{:id "u1" :email "a@b.com" :name "A" :picture ""})
    (let [p (posts conn)]
      ;; CRUD
      (is (= 1
             (:post/id (coll/mutate! p
                                     nil
                                     {:post/title "T"
                                      :post/content "x"
                                      :post/author "u1"}))))
      (is (= "T" (:post/title (get p {:post/id 1}))))
      (is (= "a" (:user/slug (:post/author (get p {:post/id 1})))))
      (is (= "Updated"
             (:post/title
               (coll/mutate! p {:post/id 1} {:post/title "Updated"}))))
      ;; Featured: only one per page
      (coll/mutate! p
                    nil
                    {:post/title "Hero"
                     :post/content "x"
                     :post/author "u1"
                     :post/featured? true
                     :post/pages ["Home"]})
      (coll/mutate! p
                    nil
                    {:post/title "New Hero"
                     :post/content "y"
                     :post/author "u1"
                     :post/featured? true
                     :post/pages ["Home"]})
      (is (false? (:post/featured? (get p {:post/id 2}))))
      (is (true? (:post/featured? (get p {:post/id 3}))))
      ;; Different page: no interference
      (coll/mutate! p
                    nil
                    {:post/title "About"
                     :post/content "z"
                     :post/author "u1"
                     :post/featured? true
                     :post/pages ["About"]})
      (is (true? (:post/featured? (get p {:post/id 3}))))
      (is (true? (:post/featured? (get p {:post/id 4}))))
      ;; An update replaces the tags and pages it names, and only these
      (is (= [{:post/tags ["a" "b"] :post/pages ["About"]}
              {:post/tags ["b"] :post/pages ["About"]}
              {:post/tags ["b"] :post/pages ["About"]} {}]
             (map #(select-keys (coll/mutate! p {:post/id 4} %)
                                [:post/tags :post/pages])
               [{:post/tags ["a" "b"]} {:post/tags ["b"]} {:post/title "T"}
                {:post/tags [] :post/pages []}])))
      ;; Delete
      (is (true? (coll/mutate! p {:post/id 1} nil)))
      (db/release-conn! conn))))

(t/deftest PostsDataSource-kept-1
  (t/is
    (= (let [f (fn [n]
                 (requiring-resolve
                   (symbol "sg.flybot.flybot-site.server.system.db" n)))
             conn ((f "create-conn!"))
             p (posts conn)]
         (try ((f "create-user!")
                conn
                #:user{:id "u1" :email "a@b.com" :name "Alice" :picture ""})
              (coll/mutate! p
                            nil
                            {:post/title "Original"
                             :post/content "text"
                             :post/author "u1"
                             :post/tags ["old"]})
              (let [orig d/transact
                    waiting (atom true)]
                (with-redefs [d/transact
                                (fn [& args]
                                  (when (compare-and-set! waiting true false)
                                    (coll/mutate! p
                                                  {:post/id 1}
                                                  {:post/tags ["from-a"]}))
                                  (apply orig args))]
                  (coll/mutate! p {:post/id 1} {:post/tags ["from-b"]}))
                (vec (sort (:post/tags (get p {:post/id 1})))))
              (finally ((f "release-conn!") conn))))
       ["from-b"])))

(t/deftest PostsDataSource-kept-2
  (t/is
    (= (let [f (fn [n]
                 (requiring-resolve
                   (symbol "sg.flybot.flybot-site.server.system.db" n)))
             conn ((f "create-conn!"))
             p (posts conn)]
         (try ((f "create-user!")
                conn
                #:user{:id "u1" :email "a@b.com" :name "Alice" :picture ""})
              (coll/mutate!
                p
                nil
                {:post/title "Original" :post/content "text" :post/author "u1"})
              (let [orig d/transact
                    waiting (atom true)]
                (with-redefs [d/transact
                                (fn [& args]
                                  (when (compare-and-set! waiting true false)
                                    (coll/mutate! p {:post/id 1} nil))
                                  (apply orig args))]
                  (try (coll/mutate! p {:post/id 1} {:post/title "Renamed"})
                       (catch Exception _ nil)))
                (mapv (fn [m]
                        {:title (:post/title m)
                         :fields-it-has (vec (sort (keys m)))})
                  (seq p)))
              (finally ((f "release-conn!") conn))))
       [])))

(t/deftest PostsDataSource-kept-3
  (t/is
    (= (let [f (fn [n]
                 (requiring-resolve
                   (symbol "sg.flybot.flybot-site.server.system.db" n)))
             conn ((f "create-conn!"))
             p (posts conn)]
         (try ((f "create-user!")
                conn
                #:user{:id "u1" :email "a@b.com" :name "Alice" :picture ""})
              (coll/mutate! p
                            nil
                            {:post/title "Original"
                             :post/content "text"
                             :post/author "u1"
                             :post/tags ["old"]})
              (let [orig d/transact
                    waiting (atom true)]
                (with-redefs [d/transact
                                (fn [& args]
                                  (when (compare-and-set! waiting true false)
                                    (coll/mutate! p {:post/id 1} nil))
                                  (apply orig args))]
                  (try (coll/mutate! p {:post/id 1} {:post/tags ["from-b"]})
                       (catch Exception _ nil)))
                {:posts-now (count (seq p))
                 :title-now (:post/title (get p {:post/id 1}))})
              (finally ((f "release-conn!") conn))))
       {:posts-now 0 :title-now nil})))

(t/deftest PostsDataSource-kept-4
  (t/is
    (= (let [f (fn [n]
                 (requiring-resolve
                   (symbol "sg.flybot.flybot-site.server.system.db" n)))
             conn ((f "create-conn!"))
             p (posts conn)]
         (try ((f "create-user!")
                conn
                #:user{:id "u1" :email "a@b.com" :name "Alice" :picture ""})
              (coll/mutate! p
                            nil
                            {:post/title "Original"
                             :post/content "text"
                             :post/author "u1"
                             :post/tags ["old"]})
              (let [orig d/transact
                    waiting (atom true)]
                (with-redefs [d/transact
                                (fn [& args]
                                  (when (compare-and-set! waiting true false)
                                    (coll/mutate! p {:post/id 1} nil))
                                  (apply orig args))]
                  (try (let [a (coll/mutate! p
                                             {:post/id 1}
                                             {:post/tags ["from-b"]})]
                         {:answer (if (map? a)
                                    (dissoc a :post/updated-at :post/created-at)
                                    a)})
                       (catch Exception _ {:answer :an-error-was-thrown}))))
              (finally ((f "release-conn!") conn))))
       {:answer
          (coll/error
            :not-found
            "The post was deleted meanwhile. Your edit was not saved.")})))
