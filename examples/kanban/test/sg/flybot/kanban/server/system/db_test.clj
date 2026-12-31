(ns sg.flybot.kanban.server.system.db-test
  (:require [clojure.test :refer [deftest is]]
            [datahike.api :as d]
            [sg.flybot.kanban.server.system.db :as db :refer
             [card card-tx cards connector connectors create-conn!
              create-connector! create-project! delete-connector! link links
              members memberships release-conn! remove-member! save-link!
              set-connector-config! set-member! upsert-user! user-by-email]]
            [sg.flybot.lasagna.testing :refer [like?]]))

(deftest remove-member!-test
  (let [conn (create-conn! {:store {:backend :mem :id "db-test"}
                            :schema-flexibility :write
                            :keep-history? true})]
    (upsert-user! conn
                  {:user/id "u1" :user/email "ann@x.test" :user/name "Ann"})
    (upsert-user! conn
                  {:user/id "u2" :user/email "bob@x.test" :user/name "Bob"})
    (let [p (create-project! conn "u1" {:project/name "Kanban"})]
      (is (= "Kanban" (:project/name p)))
      (is (= [:backlog :todo :doing :review :done]
             (map :lane/id (:project/lanes p))))
      (is (= {(:project/id p) :admin} (memberships @conn "u1")))
      (set-member! conn (:project/id p) "u2" :viewer)
      (is (= [["Ann" :admin] ["Bob" :viewer]]
             (mapv (juxt :user/name :member/role)
               (members @conn (:project/id p)))))
      (remove-member! conn (:project/id p) "u2")
      (is (= {} (memberships @conn "u2")))
      (is (= "u2" (:user/id (user-by-email @conn "bob@x.test"))))
      (release-conn! conn {:store {:backend :mem :id "db-test"}}))))

(deftest card-tx-test
  (is (like? [{:card/id "c1"
               :card/title "T"
               :card/created-by "u1"
               :card/updated-by "u1"} {:db/id :db/current-tx :tx/by "u1"}]
             (card-tx "u1"
                      nil
                      {:card/id "c1" :card/title "T" :card/body nil}
                      #{:card/title})))
  (let [conn (create-conn! {:store {:backend :mem :id "card-test"}
                            :schema-flexibility :write
                            :keep-history? true})]
    (d/transact conn
                (card-tx "u1"
                         nil
                         {:card/id "c1"
                          :card/project "p"
                          :card/title "T"
                          :card/lane :todo
                          :card/rank "V"
                          :card/tags #{"a"}}
                         nil))
    (is (= {:card/id "c1"
            :card/project "p"
            :card/title "T"
            :card/lane :todo
            :card/rank "V"
            :card/tags #{"a"}}
           (card @conn "c1")))
    (is (= ["c1"] (mapv :card/id (cards @conn #{"p"}))))
    (is (= [] (cards @conn #{"other"})))
    (release-conn! conn {:store {:backend :mem :id "card-test"}})))

(deftest delete-connector!-test
  (let [conn (create-conn! {:store {:backend :mem :id "db-connector-test"}
                            :schema-flexibility :write
                            :keep-history? true})
        c (create-connector! conn
                             {:connector/project "p"
                              :connector/system :fake
                              :connector/config {:repo "o/r"}})]
    (is (= {:connector/project "p"
            :connector/system :fake
            :connector/config {:repo "o/r"}}
           (dissoc c :connector/id)))
    (is (= [(:connector/id c)] (mapv :connector/id (connectors @conn "p"))))
    (is (= {:repo "o/s"}
           (:connector/config
             (set-connector-config! conn (:connector/id c) {:repo "o/s"}))))
    (is (= [] (connectors @conn "q")))
    (let [cid (:connector/id c)]
      (save-link! conn
                  cid
                  {:link/ref "o/r#1"
                   :link/card "c1"
                   :link/synced {:card/title "T"}
                   :link/pushing {:card/title "U"}
                   :link/seen {:card/title "T"}
                   :link/remote-at 5})
      (is (= {:link/ref "o/r#1"
              :link/card "c1"
              :link/synced {:card/title "T"}
              :link/pushing {:card/title "U"}
              :link/seen {:card/title "T"}
              :link/remote-at 5}
             (dissoc (link @conn cid "o/r#1") :link/connector)))
      ;; nil clears
      (save-link!
        conn
        cid
        {:link/ref "o/r#1" :link/card "c1" :link/synced {:card/title "U"}})
      (is (= {:link/ref "o/r#1" :link/card "c1" :link/synced {:card/title "U"}}
             (dissoc (link @conn cid "o/r#1") :link/connector)))
      (is (nil? (link @conn cid "o/r#2")))
      (delete-connector! conn cid)
      (is (= [nil []] [(connector @conn cid) (links @conn cid)]))
      (release-conn! conn {:store {:backend :mem :id "db-connector-test"}}))))
