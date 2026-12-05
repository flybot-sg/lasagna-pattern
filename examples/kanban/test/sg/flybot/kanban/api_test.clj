(ns sg.flybot.kanban.api-test
  "The pull API in process, as several users at once."
  (:require
   [clojure.test :refer [deftest is testing]]
   [datahike.api :as d]
   [flybot.oie.core :as oie]
   [sg.flybot.kanban.server.system.api :as api]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.kanban.server.system.sync :as ksync]
   [sg.flybot.pullable.remote :as remote]))

(def ^:private db-cfg {:store {:backend :mem :id "api-test"} :schema-flexibility :write :keep-history? true})

(deftest admins-demoting-each-other-test
  (let [conn   (db/create-conn! db-cfg)
        api-fn (api/make-api {:conn conn :sync (ksync/start conn)})
        as     (fn [uid pattern] (remote/execute api-fn pattern {:context {::oie/identity {:user-id uid}}}))
        admins (fn [pid] (set (keep #(when (= :admin (:member/role %)) (:user/id %)) (db/members @conn pid))))]
    (try
      (run! #(db/upsert-user! conn {:user/id % :user/email (str % "@x.test") :user/name %}) ["ann" "bob"])
      (let [pid (:project/id (db/create-project! conn "ann" {:project/name "P"}))]
        (dotimes [_ 30]
          (db/set-member! conn pid "ann" :admin)
          (db/set-member! conn pid "bob" :admin)
          (let [start (promise)
                a     (future @start (as "ann" {:member {:members {{:project/id pid :user/id "bob"} {:member/role :editor}}}}))
                b     (future @start (as "bob" {:member {:members {{:project/id pid :user/id "ann"} {:member/role :editor}}}}))]
            (deliver start true)
            @a @b
            (is (= 1 (count (admins pid))) "one demotion wins, the other is refused"))))
      (finally (db/release-conn! conn db-cfg)))))

(deftest progress-test
  (let [conn   (db/create-conn! db-cfg)
        api-fn (api/make-api {:conn conn :sync (ksync/start conn)})
        as     (fn [uid pattern] (remote/execute api-fn pattern {:context {::oie/identity {:user-id uid}}}))]
    (try
      (run! #(db/upsert-user! conn {:user/id % :user/email (str % "@x.test") :user/name (str "Name of " %)})
            ["ann" "bob" "cy"])
      (let [pid  (:project/id (db/create-project! conn "ann" {:project/name "P"}))
            card {:card/id "c1" :card/project pid :card/title "T" :card/lane :todo :card/rank "V"}
            edit (fn [uid attrs]
                   (let [before (db/card @conn "c1")]
                     (d/transact conn (db/card-tx uid before (merge before attrs) (keys attrs)))))]
        (db/set-member! conn pid "bob" :editor)
        (d/transact conn (db/card-tx "ann" nil card nil))
        (edit "bob" {:card/lane :doing})
        (edit "ann" {:card/title "Renamed"})
        (edit "bob" {:card/lane :done})
        (edit "ann" {:card/archived? true})
        ;; changes from before `:tx/by` was recorded: only the card says who.
        ;; In the second, `:card/updated-by` is unchanged, so Datahike keeps
        ;; no datom of it
        (d/transact conn [[:db/add [:card/id "c1"] :card/archived? false]
                          [:db/add [:card/id "c1"] :card/updated-by "bob"]])
        (d/transact conn [[:db/add [:card/id "c1"] :card/lane :review]
                          [:db/add [:card/id "c1"] :card/updated-by "bob"]])
        (testing "a card's history: lane moves and archiving, with who made them"
          (is (= [[:created :todo "Name of ann"]
                  [:moved :doing "Name of bob"]
                  [:moved :done "Name of bob"]
                  [:archived nil "Name of ann"]
                  [:restored nil "Name of bob"]
                  [:moved :review "Name of bob"]]
                 (mapv (juxt :event :lane :by)
                       (get (as "bob" '{:member {:cards/history {{:card/id "c1"} ?h}}}) 'h)))))
        (testing "a project's flow: today's counts and the stats"
          (let [f (get (as "ann" {:member {:projects/flow {{:project/id pid :days 7 :offset 480} '?f}}}) 'f)]
            (is (= 7 (count (:days f))))
            (is (= {:backlog 0 :todo 0 :doing 0 :review 1 :done 0} (:counts (peek (:days f)))))
            (is (= 1 (:done-recently f)))
            (is (nat-int? (:lead-time-ms f)))))
        (testing "not for someone outside the project"
          (is (nil? (get (as "cy" '{:member {:cards/history {{:card/id "c1"} ?h}}}) 'h)))
          (is (nil? (get (as "cy" {:member {:projects/flow {{:project/id pid} '?f}}}) 'f)))))
      (finally (db/release-conn! conn db-cfg)))))
