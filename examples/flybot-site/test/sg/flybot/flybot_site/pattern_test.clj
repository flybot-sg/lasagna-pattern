(ns sg.flybot.flybot-site.pattern-test
  "Pattern validation tests for blog API.

   Tests pattern compilation and validation against the blog schema
   without requiring HTTP transport or database.

   Uses sg.flybot.lasagna.pattern directly to test:
   - Valid patterns compile with schema
   - Invalid patterns fail at compile time
   - Patterns match expected data structures"
  (:require
   [clojure.test :refer [are deftest is testing]]
   [sg.flybot.lasagna.pattern :as p]
   [sg.flybot.lasagna.pattern.impl :as impl]
   [sg.flybot.flybot-site.server.system.api :as api]))

;;=============================================================================
;; Test Data
;;=============================================================================

(def sample-post
  {:post/id 1
   :post/title "Test Post"
   :post/content "Sample content"
   :post/author "Alice"
   :post/tags ["clojure" "testing"]
   :post/created-at #inst "2024-01-01"
   :post/updated-at #inst "2024-01-02"})

(def sample-posts [sample-post])

(def sample-api
  {:posts sample-posts
   :posts/history {}})

;;=============================================================================
;; Schema Info Tests
;;=============================================================================

(deftest schema-structure-test
  (let [{:keys [valid-keys child-schema]} (p/get-schema-info api/schema)]
    (is (= #{:guest :member :admin :owner} valid-keys))
    (are [role ks] (= ks (:valid-keys (child-schema role)))
      :guest  #{:posts}
      :member #{:posts :posts/history :me :me/profile}
      :admin  #{:posts}
      :owner  #{:users :users/roles})))

;;=============================================================================
;; Pattern Compilation Tests
;;=============================================================================

(deftest valid-patterns-compile-test
  (are [ptn] (nil? (impl/compile-failure (impl/compile-pattern ptn {:schema api/schema})))
    '{:guest {:posts ?posts}}
    '{:guest {:posts [{:post/id ?id :post/title ?title}]}}
    '{:guest {:posts [{:post/tags ?tags}]}}
    '{:guest {:posts {{:post/id 1} ?post}}}))

(deftest invalid-pattern-detection-test
  (testing "A key the post schema does not declare is refused"
    (let [m (impl/compile-pattern
             '{:guest {:posts [{:post/invalid-key ?x}]}}
             {:schema api/schema})]
      (is (= {:matcher-type :schema :reason "Key :post/invalid-key not in schema"}
             (select-keys (m (impl/vmr {:guest sample-api})) [:matcher-type :reason]))))))

;;=============================================================================
;; Pattern Matching Tests (match-fn macro)
;;=============================================================================

(deftest match-fn-list-test
  (testing "LIST: get all posts"
    (let [result ((p/match-fn {:guest {:posts ?posts}} ?posts {:schema api/schema})
                  {:guest sample-api})]
      (is (= sample-posts result))))

  (testing "Extract single post field"
    ;; Pattern [{:post/title ?title}] matches exactly one element
    (let [result ((p/match-fn {:guest {:posts [{:post/title ?title}]}} ?title
                              {:schema api/schema})
                  {:guest sample-api})]
      (is (= "Test Post" result)))))

(deftest match-fn-single-post-test
  (testing "Get single post via lookup pattern"
    (let [api-with-lookup {:guest {:posts {'{:post/id 1} sample-post}}}
          result ((p/match-fn {:guest {:posts {{:post/id 1} ?post}}} ?post
                              {:schema api/schema})
                  api-with-lookup)]
      (is (= sample-post result)))))

(deftest match-fn-nested-fields-test
  (testing "Extract nested array field"
    ;; Pattern [{:post/tags ?tags}] matches one post and extracts its tags
    (let [result ((p/match-fn {:guest {:posts [{:post/tags ?tags}]}} ?tags
                              {:schema api/schema})
                  {:guest sample-api})]
      (is (= ["clojure" "testing"] result))))

  (testing "Extract multiple fields from single post"
    ;; Pattern [{:post/id ?id :post/author ?author}] matches one post
    (let [result ((p/match-fn {:guest {:posts [{:post/id ?id :post/author ?author}]}}
                              [?id ?author]
                              {:schema api/schema})
                  {:guest sample-api})]
      (is (= [1 "Alice"] result)))))
