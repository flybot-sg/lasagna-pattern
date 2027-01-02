(ns sg.flybot.flybot-site.server.system.api-test
  (:require [clojure.test :as t :refer [deftest is]]
            [flybot.oie.core :as oie]
            [malli.core :as m]
            [malli.util :as mu]
            [sg.flybot.flybot-site.server.system.api :as api :refer
             [make-api schema]]
            [sg.flybot.flybot-site.server.system.db :as db]
            [sg.flybot.lasagna.pattern.impl :as impl]
            [sg.flybot.lasagna.pattern.schema :as schema]
            [sg.flybot.lasagna.remote :as remote]
            [sg.flybot.lasagna.testing :refer [like?]]
            [sg.flybot.lasagna.collection :as coll]))

(deftest sample-data-test
  (is (true? (m/validate (mu/select-keys (schema/form schema) [:guest :member])
                         @#'api/sample-data)))
  (is (= {'p :hit}
         (:vars ((impl/compile-pattern '{:guest {:posts {{:post/id 1} ?p}}}
                                       {:schema schema})
                  (impl/vmr {:guest {:posts {{:post/id 1} :hit}}})))))
  (is (= [:pattern :schema :schema]
         (let [check (fn [ptn]
                       (:matcher-type ((impl/compile-pattern ptn
                                                             {:schema schema})
                                        (impl/vmr {}))))]
           [(check '{:guest {:posts {{:post/id "1"} ?p}}})
            (check '{:member {:posts/history {{:bogus 1} ?v}}})
            (check '{:owner {:users/roles {{:user/id "u1" :role/name :admin}
                                             ?r}}})]))))

(deftest make-api-test
  (let [conn (db/create-conn!)]
    (db/seed! conn)
    (db/create-user! conn
                     #:user{:id "m1" :email "m@test.com" :name "M" :picture ""})
    (let [api-fn (make-api {:conn conn})
          pull (fn pull [roles pattern]
                 (remote/execute api-fn
                                 pattern
                                 {:context {::oie/identity {:user-id "m1"
                                                            :user-email
                                                              "m@test.com"
                                                            :roles roles}}}))
          code (comp :code first :errors)]
      ;; a role the session lacks is forbidden
      (is (= :forbidden (code (pull #{} '{:member {:me ?me}}))))
      ;; a guest reads no author email, by key or in the list, and writes nothing
      (is (= [#{:user/name :user/slug :user/picture}
              #{:user/name :user/slug :user/picture} :schema-violation]
             [(-> (pull #{} '{:guest {:posts {{:post/id 1} {:post/author ?a}}}})
                  (get 'a)
                  keys
                  set)
              (->> (get (pull #{} '{:guest {:posts ?all}}) 'all)
                   (mapcat (comp keys :post/author))
                   set)
              (code (pull #{}
                          '{:guest {:posts {[{:post/id 1} {:post/title "X"}]
                                              ?p}}}))]))
      ;; a member creates a post as its author, read back without the Google ID
      (let [created (get (pull #{:member}
                               '{:member {:posts {[nil
                                                   {:post/title "T"
                                                    :post/content "c"}]
                                                    ?p}}})
                         'p)]
        (is (like? {:user/email "m@test.com" :user/id nil}
                   (:post/author created)))
        ;; a member changes its own post, not one someone else wrote
        (is (= ['{t "T2"} :forbidden]
               [(pull #{:member}
                      {:member {:posts {[(select-keys created [:post/id])
                                         {:post/title "T2"}]
                                          '{:post/title ?t}}}})
                (code (pull #{:member}
                            '{:member {:posts {[{:post/id 1}
                                                {:post/title "Hacked"}]
                                                 ?p}}}))]))
        ;; the content gives tags, never an author
        (is (= ['{c "c" t ["a"] e "m@test.com"} '{c "c" t ["a"] e "m@test.com"}]
               (map #(pull
                       #{:member :admin}
                       {% {:posts
                             {[nil
                               {:post/title "T"
                                :post/content
                                  "---\nauthor: sample-bob\ntags: [a]\n---\nc"}]
                                '{:post/content ?c
                                  :post/tags ?t
                                  :post/author {:user/email ?e}}}}})
                 [:member :admin])))
        (is (= :invalid-mutation
               (code (pull #{:member}
                           '{:member {:posts {[nil
                                               {:post/title "T"
                                                :post/content
                                                  "---\ntags: [1]\n---\nc"}]
                                                ?p}}}))))
        ;; only an admin sets where a post shows, and an update by its author keeps it
        (is (= [:schema-violation :schema-violation '{p ["Home"] f true}
                '{p ["Home"] f true}]
               (let [id (select-keys created [:post/id])
                     write (fn [role value]
                             (pull #{:member :admin}
                                   {role {:posts {[id value] '{:post/pages ?p
                                                               :post/featured?
                                                                 ?f}}}}))]
                 [(code (write :member {:post/pages ["Home"]}))
                  (code (write :member {:post/featured? true}))
                  (write :admin {:post/pages ["Home"] :post/featured? true})
                  (write :member {:post/title "T3"})])))
        ;; a client cannot set a field the server sets, nor a field to a wrong value
        (is (= [:schema-violation :schema-violation :schema-violation
                :invalid-pattern :invalid-pattern :invalid-pattern]
               (map #(code (pull #{:admin}
                                 {:admin {:posts {[{:post/id 1} %] '?p}}}))
                 [{:post/author "m1"} {:post/id 9} {:post/created-at "x"}
                  {:post/title 42} {:post/tags "clj"}
                  {:post/featured? "yes"}])))
        ;; an admin changes any post
        (is (= '{t "Edited"}
               (pull #{:admin}
                     '{:admin {:posts {[{:post/id 1} {:post/title "Edited"}]
                                         {:post/title ?t}}}})))
        ;; the owner grants and revokes a role, and cannot change one or grant
        ;; one that does not exist
        (is
          (= ['{r :admin} '{ok true} :schema-violation :invalid-pattern
              :invalid-pattern]
             [(pull #{:owner}
                    '{:owner {:users/roles {[nil
                                             {:user/id "m1" :role/name :admin}]
                                              {:role/name ?r}}}})
              (pull #{:owner}
                    '{:owner {:users/roles
                                {[{:user/id "m1" :role/name :admin} nil] ?ok}}})
              (code (pull #{:owner}
                          '{:owner {:users/roles {[{:user/id "m1"
                                                    :role/name :admin}
                                                   {:role/name :owner}]
                                                    ?x}}}))
              (code (pull #{:owner}
                          '{:owner {:users/roles
                                      {[nil {:user/id "m1" :role/name :root}]
                                         ?x}}}))
              (code (pull #{:owner}
                          '{:owner {:users/roles
                                      {[nil {:user/id "m1" :role/name "admin"}]
                                         ?x}}}))]))
        ;; a write to a path the schema does not declare is forbidden
        (is (= :schema-violation
               (code (pull #{:member} '{:member {:secret {[nil {:x 1}] ?r}}}))))
        (db/release-conn! conn)))))

(t/deftest member-posts-kept-1
  (t/is (= (let [conn (db/create-conn!)
                 p (db/posts conn {:indexes #{#{:post/id} #{:post/title}}})
                 post (coll/mutate! p
                                    nil
                                    {:post/title "Only title"
                                     :post/content "old"
                                     :post/tags ["a"]})]
             (coll/mutate! p {:post/id (:post/id post)} nil)
             (boolean (coll/error? (coll/mutate! p
                                                 {:post/title "Only title"}
                                                 {:post/content "new"}))))
           true)))
