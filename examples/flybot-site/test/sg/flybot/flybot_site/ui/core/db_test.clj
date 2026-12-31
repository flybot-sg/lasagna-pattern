(ns sg.flybot.flybot-site.ui.core.db-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.flybot-site.ui.core.db :refer
             [add-toast can-edit-post? classify-error clear-form
              close-mobile-nav filter-by-author filter-by-tag form->post-data
              init-fetched initial-state post-created post-deleted post-updated
              remove-toast select-post-start set-error set-loading
              toggle-mobile-nav update-form view-profile-start]]))

(deftest classify-error-test
  (is (= "You don't have permission to do that."
         (:message (classify-error {:code :forbidden :status 403}))))
  (is (true? (:retryable? (classify-error "Failed to fetch"))))
  (is (false? (:retryable? (classify-error "Something weird")))))

(deftest can-edit-post?-test
  ;; a member edits the posts whose author has their slug
  (is (= [true false]
         (map #(can-edit-post? {:user {:roles #{:member} :slug %}}
                               {:post/author {:user/slug "a"}})
           ["a" "b"]))))

(deftest form->post-data-test
  (is (= [{:post/title "T" :post/content "c" :post/tags ["a" "b"]}
          {:post/title "T"
           :post/content "c"
           :post/tags ["a" "b"]
           :post/featured? true
           :post/pages ["Home"]}]
         (let [form {:title "T"
                     :content "c"
                     :tags "a, b"
                     :pages #{"Home"}
                     :featured? true}]
           (map #(form->post-data {:form form :user {:roles %}})
             [#{:member} #{:member :admin}])))))

(deftest set-loading-test
  (is (= {:loading? true :error nil}
         (select-keys (set-loading initial-state) [:loading? :error]))))

(deftest set-error-test
  (is (= [false false]
         (let [db (set-error (assoc initial-state :loading? true) "Oops")]
           [(:loading? db) (:retryable? (:error db))])))
  (is (true? (:retryable? (:error (set-error initial-state
                                             "Failed to fetch"))))))

(deftest init-fetched-test
  (is (= [false 1 "t@t.com"]
         (let [db (init-fetched (assoc initial-state :loading? true)
                                {'posts [{:post/id 1}]
                                 'user {:email "t@t.com"}})]
           [(:loading? db) (count (:posts db)) (:email (:user db))])))
  ;; guest (no user in response)
  (is (= [false nil]
         (let [db (init-fetched (assoc initial-state :loading? true)
                                {'posts [{:post/id 1}]})]
           [(:loading? db) (:user db)]))))

(deftest select-post-start-test
  ;; not cached — loading
  (is (= [:detail 42 true]
         (let [db (select-post-start initial-state 42)]
           [(:view db) (:selected-id db) (:loading? db)])))
  ;; cached — shows immediately, no loading
  (is (= [false "Hi"]
         (let [db (select-post-start (assoc initial-state
                                       :posts [{:post/id 42 :post/title "Hi"}])
                                     42)]
           [(:loading? db) (:post/title (:selected-post db))])))
  ;; clears stale data when ID changes
  (is (= []
         (let [db (select-post-start (assoc initial-state
                                       :selected-id 1
                                       :history [:old])
                                     42)]
           (:history db))))
  ;; preserves history when same ID
  (is (= [:old]
         (let [db (select-post-start (assoc initial-state
                                       :selected-id 42
                                       :history [:old])
                                     42)]
           (:history db)))))

(deftest update-form-test
  (is (= "Hello"
         (get-in (update-form initial-state :title "Hello") [:form :title]))))

(deftest clear-form-test
  (is (= {:title "" :content "" :tags "" :pages #{} :featured? false}
         (:form (clear-form (assoc initial-state
                              :form {:title "X"
                                     :content "Y"
                                     :tags "z"
                                     :pages #{"Home"}
                                     :featured? true}))))))

(deftest post-deleted-test
  ;; post-created adds to list
  (is (= [2 2 :list false]
         (let [db (post-created {:posts [{:post/id 1}]
                                 :loading? true
                                 :form {:title "X"}
                                 :view :new
                                 :toast-counter 0
                                 :toasts []}
                                {:post/id 2 :post/title "New"})]
           [(count (:posts db)) (:post/id (last (:posts db))) (:view db)
            (:loading? db)])))
  ;; post-updated replaces in list
  (is (= ["New" :list]
         (let [db (post-updated {:posts [{:post/id 1 :post/title "Old"}
                                         {:post/id 2}]
                                 :loading? true
                                 :form {:title "X"}
                                 :view :edit
                                 :toast-counter 0
                                 :toasts []}
                                {:post/id 1 :post/title "New"})]
           [(:post/title (first (:posts db))) (:view db)])))
  ;; post-deleted removes from list
  (is (= [1 2 :list]
         (let [db (post-deleted {:posts [{:post/id 1} {:post/id 2}]
                                 :loading? true
                                 :view :detail}
                                1)]
           [(count (:posts db)) (:post/id (first (:posts db))) (:view db)]))))

(deftest close-mobile-nav-test
  (is (true? (:mobile-nav-open? (toggle-mobile-nav {:mobile-nav-open? false}))))
  (is (false? (:mobile-nav-open? (toggle-mobile-nav {:mobile-nav-open? true}))))
  (is (false? (:mobile-nav-open? (close-mobile-nav {:mobile-nav-open? true})))))

(deftest filter-by-tag-test
  (is (= [:list "clojure"]
         (let [db (filter-by-tag {:view :detail} "clojure")]
           [(:view db) (:tag-filter db)])))
  (is (false? (:mobile-nav-open? (filter-by-tag {:mobile-nav-open? true}
                                                "Home")))))

(deftest filter-by-author-test
  (is (= [{:slug "bob" :name "Bob"} nil]
         (let [db (filter-by-author {:tag-filter "clojure"}
                                    {:slug "bob" :name "Bob"})]
           [(:author-filter db) (:tag-filter db)]))))

(deftest view-profile-start-test
  (is (= [:profile nil nil]
         (let [db (view-profile-start (assoc initial-state
                                        :profile-data {:x 1}
                                        :admin-users [:u]))]
           [(:view db) (:profile-data db) (:admin-users db)]))))

(deftest add-toast-test
  (is (= [1 1 1]
         (let [db (add-toast {:toasts [] :toast-counter 0} :success "Saved")]
           [(count (:toasts db)) (:id (first (:toasts db)))
            (:toast-counter db)]))))

(deftest remove-toast-test
  (is (= [1 3]
         (mapv :id
           (:toasts (remove-toast {:toasts [{:id 1} {:id 2} {:id 3}]} 2))))))
