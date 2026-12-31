(ns sg.flybot.flybot-site.ui.core.views-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.flybot-site.ui.core.views :as views :refer
             [app-view error-banner post-card site-footer slide-card slideshow
              tag-list]]))

(deftest tag-list-test
  (is (= :div.tags (first (tag-list ["a" "b"]))))
  (is (= :div.tags (first (tag-list ["a" "b"] identity)))))

(deftest error-banner-test
  ;; error-banner renders when error present
  (is (= :div.alert-box
         (first (error-banner
                  {:error {:message "Test" :retryable? true :type :network}}
                  identity))))
  ;; error-banner shows danger style for forbidden
  (is (= {:class "alert-danger"}
         (second (error-banner {:error {:message "Forbidden"
                                        :retryable? false
                                        :type :forbidden}}
                               identity))))
  ;; error-banner shows warning style for retryable
  (is (= {:class "alert-warning"}
         (second (error-banner {:error {:message "Network error"
                                        :retryable? true
                                        :type :network}}
                               identity)))))

(deftest site-footer-test
  ;; site-footer with version
  (is (= :footer.site-footer (first (site-footer "0.1.10"))))
  ;; site-footer without version
  (is (= :footer.site-footer (first (site-footer nil)))))

(deftest post-card-test
  ;; post-card normal mode
  (is (= :div.post-card
         (first (post-card {:post {:post/id 1
                                   :post/title "Test"
                                   :post/author {:user/name "Me"}
                                   :post/content "Hello"}
                            :dispatch! identity
                            :db {}}))))
  ;; post-card page mode
  (is (= :div.page-card
         (first (post-card
                  {:post {:post/id 1 :post/title "Test" :post/content "Hello"}
                   :dispatch! identity
                   :db {}
                   :page-mode? true})))))

(deftest slide-card-test
  ;; slide-card renders compact card
  (is (= :div.slide-card
         (first (slide-card {:post/id 1
                             :post/title "Test"
                             :post/content "Hello"
                             :post/author {:user/name "Me"}}
                            identity)))))

(deftest slideshow-test
  ;; slideshow renders container
  (is (= :div.slideshow-container
         (first (slideshow [{:post/id 1 :post/title "Test"}] identity)))))

(deftest app-view-test
  (is (= :div.app-container
         (first (app-view {::views/db {:view :list
                                       :posts []
                                       :loading? false
                                       :user nil
                                       :version "0.1.10"}
                           ::views/dispatch! identity})))))
