(ns sg.flybot.flybot-site.ui.core.pull-test
  (:require [clojure.test :as t :refer [deftest is]]
            [sg.flybot.flybot-site.ui.core.db :as db]
            [sg.flybot.flybot-site.ui.core.pull :refer [resolve-pull]]))

(deftest resolve-pull-test
  ;; --- init ---
  ;; init pattern always includes :guest and :member
  (is (= '{:guest {:posts ?posts} :member {:me ?user}}
         (:pattern (resolve-pull :init {:user nil}))))
  (is (= '{:guest {:posts ?posts} :member {:me ?user}}
         (:pattern (resolve-pull :init {:user {:roles #{:member}}}))))
  ;; :then merges posts and user into db
  (is (= [false 1 "t@t.com"]
         (let [effect ((:then (resolve-pull :init {:user {:roles #{:member}}}))
                        {'posts [{:post/id 1}] 'user {:email "t@t.com"}})
               db ((:db effect) db/initial-state)]
           [(:loading? db) (count (:posts db)) (:email (:user db))])))
  ;; guest (no user in response)
  (is (nil? (let [effect ((:then (resolve-pull :init {:user nil}))
                           {'posts [{:post/id 1}]})
                  db ((:db effect) db/initial-state)]
              (:user db))))
  ;; cached + logged in → fetch history only
  (is (= '{:member {:posts/history {{:post/id 1} ?versions}}}
         (:pattern (resolve-pull :select-post
                                 {:selected-id 1
                                  :posts [{:post/id 1}]
                                  :user {:roles #{:member}}}))))
  ;; not cached + guest → fetch post only
  (is (= '{:guest {:posts {{:post/id 42} ?post}}}
         (:pattern (resolve-pull :select-post
                                 {:selected-id 42 :posts [] :user nil}))))
  ;; not cached + logged in → fetch post + history
  (is (= [true true]
         (let [p (:pattern (resolve-pull :select-post
                                         {:selected-id 42
                                          :posts []
                                          :user {:roles #{:member}}}))]
           [(some? (:guest p)) (some? (:member p))])))
  ;; --- create-post ---
  ;; pattern includes form data under :member
  (is (= "Hi"
         (let [db (assoc db/initial-state
                    :form {:title "Hi"
                           :content "x"
                           :tags ""
                           :pages #{}
                           :featured? false})
               spec (resolve-pull :create-post db)]
           (-> spec
               (get-in [:pattern :member :posts])
               ffirst
               second
               :post/title))))
  ;; :then returns history push + toast
  (is (= [:push :success]
         (let [spec (resolve-pull :create-post
                                  (assoc db/initial-state
                                    :form {:title ""
                                           :content ""
                                           :tags ""
                                           :pages #{}
                                           :featured? false}))
               effect ((:then spec) {'post {:post/id 42}})]
           [(:history effect) (get-in effect [:toast :type])])))
  ;; --- update-post ---
  ;; member user → :member role key
  (is (= #{:member}
         (let [db {:selected-id 3
                   :user {:roles #{:member}}
                   :form {:title "X"
                          :content "Y"
                          :tags ""
                          :pages #{}
                          :featured? false}}]
           (set (keys (:pattern (resolve-pull :update-post db)))))))
  ;; admin user → :admin role key
  (is (= #{:admin}
         (let [db {:selected-id 3
                   :user {:roles #{:admin}}
                   :form {:title "X"
                          :content "Y"
                          :tags ""
                          :pages #{}
                          :featured? false}}]
           (set (keys (:pattern (resolve-pull :update-post db)))))))
  ;; --- delete-post ---
  ;; member → :member role key
  (is (= '{:member {:posts {[{:post/id 5} nil] ?_}}}
         (:pattern (resolve-pull [:delete-post 5]
                                 {:user {:roles #{:member}}}))))
  ;; admin → :admin role key
  (is (= '{:admin {:posts {[{:post/id 5} nil] ?_}}}
         (:pattern (resolve-pull [:delete-post 5] {:user {:roles #{:admin}}}))))
  ;; :then removes post from list
  (is (= [1 :list]
         (let [spec (resolve-pull [:delete-post 1] {:user {:roles #{:member}}})
               effect ((:then spec) {})
               db ((:db effect)
                    {:posts [{:post/id 1} {:post/id 2}]
                     :loading? true
                     :view :detail})]
           [(count (:posts db)) (:view db)])))
  ;; --- restore-version ---
  (is (= "Old Title"
         (let [version {:post/id 7
                        :post/title "Old Title"
                        :post/content "Old Content"}
               spec (resolve-pull [:restore-version version]
                                  {:user {:roles #{:member}}})]
           (-> spec
               (get-in [:pattern :member :posts])
               ffirst
               second
               :post/title))))
  ;; --- fetch-profile ---
  ;; member: only :member branch
  (is (= '{:member {:me/profile ?profile}}
         (:pattern (resolve-pull :fetch-profile {:user {:roles #{:member}}}))))
  ;; owner: includes :owner branch
  (is (= '{:member {:me/profile ?profile} :owner {:users ?users}}
         (:pattern (resolve-pull :fetch-profile {:user {:roles #{:owner}}}))))
  ;; --- grant/revoke admin ---
  (is (= :admin
         (-> (resolve-pull [:grant-admin "u1"] {})
             (get-in [:pattern :owner :users/roles])
             ffirst
             second
             :role/name)))
  (is (= '{:owner {:users/roles {[{:user/id "u1" :role/name :admin} nil] ?_}}}
         (:pattern (resolve-pull [:revoke-admin "u1"] {})))))

(t/deftest resolve-pull-kept-1
  (t/is (= (let [{:keys [then]}
                   (resolve-pull
                     [:restore-version
                      {:post/id 1 :post/title "Old" :post/content "Old"}]
                     {:selected-id 1
                      :posts [{:post/id 1 :post/title "T" :post/content "C"}]
                      :user nil})
                 saved {'post
                          {:post/id 1 :post/title "Old" :post/content "Old"}}]
             (mapv (fn [r]
                     (= {:type :success :title "Post saved"} (:toast (then r))))
               [saved {'post nil} saved]))
           [true false true])))

(t/deftest resolve-pull-kept-2
  (t/is (= (with-redefs [db/form->post-data (constantly {:post/title "T"
                                                         :post/content
                                                           "my text"})]
             (let [state {:selected-id 1
                          :view :edit
                          :loading? true
                          :posts
                            [{:post/id 1 :post/title "Old" :post/content "Old"}]
                          :form {:title "T" :content "my text"}
                          :user nil}
                   {:keys [then]} (resolve-pull :update-post state)
                   effect (then {'post nil})]
               (:form ((or (:db effect) identity) state))))
           {:title "T" :content "my text"})))

(t/deftest resolve-pull-kept-3
  (t/is (= (with-redefs [db/form->post-data (constantly {:post/title "T"
                                                         :post/content "C"})]
             (let [{:keys [then]} (resolve-pull
                                    :update-post
                                    {:selected-id 1 :posts [] :user nil})
                   t (:toast (then {'post nil}))]
               (and
                 (map? t)
                 (not= :success (:type t))
                 (not= "Post saved" (:title t))
                 (boolean
                   (re-find
                     #"(?i)not|n['’]t|nothing|unable|fail|lost|unsaved|discard"
                     (pr-str (dissoc t :type)))))))
           true)))
