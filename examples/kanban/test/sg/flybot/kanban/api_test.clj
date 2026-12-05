(ns sg.flybot.kanban.api-test
  "The pull API in process, as several users at once."
  (:require
   [clojure.test :refer [deftest is]]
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
