(ns sg.flybot.kanban.api-test
  "The pull API in process, as several users at once."
  (:require
   [clojure.test :refer [deftest is testing]]
   [datahike.api :as d]
   [flybot.oie.core :as oie]
   [sg.flybot.kanban.server.connector :as connector]
   [sg.flybot.kanban.server.system.api :as api]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.kanban.server.system.sync :as ksync]
   [sg.flybot.pullable.remote :as remote]
   [sg.flybot.pullable.remote.http :as http]))

(def ^:private db-cfg {:store {:backend :mem :id "api-test"} :schema-flexibility :write :keep-history? true})

(deftest logged-out-test
  (let [conn   (db/create-conn! db-cfg)
        api-fn (api/make-api {:conn conn :sync (ksync/start conn)})]
    (try
      (is (= [{:code :forbidden :reason "Log in first" :path [:member]}]
             (:errors (remote/execute api-fn '{:member {:me ?me}} {:context {::oie/identity {}}}))))
      (finally (db/release-conn! conn db-cfg)))))

(deftest schema-endpoint-test
  (let [handler (http/make-handler (fn [_] {:schema api/schema}))]
    (is (= 200 (:status (handler {:request-method :get :uri "/api/_schema"}))))))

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
                a     (future @start (as "ann" {:member {:members {[{:project/id pid :user/id "bob"} {:member/role :editor}] '?_}}}))
                b     (future @start (as "bob" {:member {:members {[{:project/id pid :user/id "ann"} {:member/role :editor}] '?_}}}))]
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

(defrecord Quiet [lanes]
  connector/Connector
  (mirrored [_] #{:card/title})
  (inbound [_ _] [])
  (outbound! [_ _ _ cb] (cb {:result :ok}))
  (reconcile! [_ _ cb] (cb {:result {:items [] :at 0}})))

(defn- eventually [f]
  (loop [i 0]
    (or (f) (when (< i 300) (Thread/sleep 10) (recur (inc i))))))

(deftest lanes-test
  (let [conn   (db/create-conn! db-cfg)
        api-fn (api/make-api {:conn conn :sync (ksync/start conn)})
        as     (fn [uid pattern] (remote/execute api-fn pattern {:context {::oie/identity {:user-id uid}}}))]
    (try
      (db/upsert-user! conn {:user/id "ann" :user/email "ann@x.test" :user/name "Ann"})
      (let [pid   (:project/id (db/create-project! conn "ann" {:project/name "P"}))
            lanes (fn [] (mapv (juxt :lane/id :lane/name) (:project/lanes (db/project @conn pid))))
            card  (fn [id lane & [archived?]]
                    (d/transact conn (db/card-tx "ann" nil (cond-> {:card/id id :card/project pid :card/title id
                                                                    :card/lane lane :card/rank "V"}
                                                             archived? (assoc :card/archived? true))
                                                 nil)))
            set-lanes! (fn [ls] (as "ann" {:member {:projects {[{:project/id pid}
                                                           {:project/lanes (mapv (fn [[id n]] {:lane/id id :lane/name n}) ls)}] '?_}}}))]
        (card "c1" :doing)
        (card "c2" :doing)
        (card "c3" :review true)
        (testing "renamed, reordered and added: ids stay"
          (set-lanes! [[:todo "Next"] [:backlog "Backlog"] [:doing "Doing"] [:review "Review"] [:done "Done"] [:qa "QA"]])
          (is (= [[:todo "Next"] [:backlog "Backlog"] [:doing "Doing"] [:review "Review"] [:done "Done"] [:qa "QA"]]
                 (lanes))))
        (testing "read by its id"
          (is (= "P" (get-in (as "ann" {:member {:projects {{:project/id pid} '?p}}}) ['p :project/name]))))
        (testing "a lane with cards stays, and the refusal says how many"
          (let [r (set-lanes! [[:todo "Next"] [:done "Done"]])]
            (is (re-find #"Doing has 2 cards" (:reason (first (:errors r)))))
            (is (= 6 (count (lanes))))))
        (testing "a lane only archived cards are in can go"
          (set-lanes! [[:todo "Next"] [:doing "Doing"] [:done "Done"]])
          (is (= [:todo :doing :done] (mapv first (lanes)))))
        (testing "a card left in a lane removed before does not hold the others"
          (d/transact conn [[:db/add [:card/id "c3"] :card/archived? false]])
          (set-lanes! [[:todo "Next"] [:doing "Doing"] [:done "Done"] [:later "Later"]])
          (is (= [:todo :doing :done :later] (mapv first (lanes))))))
      (finally (db/release-conn! conn db-cfg)))))

(deftest connectors-test
  (let [conn    (db/create-conn! db-cfg)
        srv     (ksync/start conn)
        made    (atom [])
        reg     (connector/registry {:conn conn :hub srv
                                     :factories {:quiet (fn [{:connector/keys [project config]}]
                                                          (when-not (:repo config)
                                                            (throw (ex-info "needs :repo" {:type :invalid})))
                                                          (let [ls (mapv :lane/id (:project/lanes (db/project @conn project)))]
                                                            (swap! made conj ls)
                                                            (->Quiet ls)))}})
        api-fn  (api/make-api {:conn conn :sync srv :connectors reg})
        as      (fn [uid pattern] (remote/execute api-fn pattern {:context {::oie/identity {:user-id uid}}}))
        code    (fn [r] (:code (first (:errors r))))]
    (try
      (run! #(db/upsert-user! conn {:user/id % :user/email (str % "@x.test") :user/name %}) ["ann" "bob"])
      (let [pid  (:project/id (db/create-project! conn "ann" {:project/name "P"}))
            list (fn [uid] (get (as uid {:member {:connectors {{:project/id pid} '?cs}}}) 'cs))]
        (db/set-member! conn pid "bob" :editor)
        (is (= [:quiet] (get (as "bob" '{:member {:connectors/systems ?ss}}) 'ss)))
        (testing "only admins"
          (is (= :forbidden (code (as "bob" {:member {:connectors {[nil {:project/id pid :connector/system :quiet
                                                                          :connector/config {:repo "o/r"}}] '?_}}}))))
          (is (nil? (list "bob"))))
        (testing "a system the server cannot run, or a config it refuses: nothing added"
          (is (= :invalid-mutation (code (as "ann" {:member {:connectors {[nil {:project/id pid :connector/system :jira
                                                                                 :connector/config {}}] '?_}}}))))
          (is (= :invalid-mutation (code (as "ann" {:member {:connectors {[nil {:project/id pid :connector/system :quiet
                                                                                 :connector/config {}}] '?_}}}))))
          (is (= [] (list "ann"))))
        (let [added (get (as "ann" {:member {:connectors {[nil {:project/id pid :connector/system :quiet
                                                                 :connector/config {:repo "o/r"}}] '?c}}}) 'c)
              cid   (:connector/id added)]
          (testing "added, running, and listed with its status"
            (is (string? cid))
            (is (connector/running reg cid))
            (is (eventually #(:reconciled-at (:connector/status (first (list "ann"))))))
            (is (= [{:repo "o/r"}] (mapv :connector/config (list "ann")))))
          (testing "a config change runs it again with it; an invalid one changes nothing"
            (let [before (connector/running reg cid)]
              (is (= :invalid-mutation (code (as "ann" {:member {:connectors {[{:connector/id cid} {:connector/config {}}] '?_}}}))))
              (is (identical? before (connector/running reg cid)))
              (as "ann" {:member {:connectors {[{:connector/id cid} {:connector/config {:repo "o/s"}}] '?_}}})
              (is (= {:repo "o/s"} (:config (connector/running reg cid))))
              (is (not (identical? before (connector/running reg cid))))))
          (testing "new lane ids run it again, with them; a rename does not"
            (let [n (count @made)]
              (as "ann" {:member {:projects {[{:project/id pid} {:project/name "Q"}] '?_}}})
              (as "ann" {:member {:projects {[{:project/id pid}
                                              {:project/lanes [{:lane/id :todo :lane/name "Next"} {:lane/id :doing :lane/name "Doing"}
                                                               {:lane/id :done :lane/name "Done"}]}] '?_}}})
              (is (eventually #(= (inc n) (count @made))) "in the background")
              (is (= [:todo :doing :done] (peek @made)))
              (testing "reordered, the first lane kept: not again"
                (as "ann" {:member {:projects {[{:project/id pid}
                                                {:project/lanes [{:lane/id :todo :lane/name "Next"} {:lane/id :done :lane/name "Done"}
                                                                 {:lane/id :doing :lane/name "Doing"}]}] '?_}}})
                (Thread/sleep 200)
                (is (= (inc n) (count @made))))
              (testing "a new first lane: again"
                (as "ann" {:member {:projects {[{:project/id pid}
                                                {:project/lanes [{:lane/id :doing :lane/name "Doing"} {:lane/id :todo :lane/name "Next"}
                                                                 {:lane/id :done :lane/name "Done"}]}] '?_}}})
                (is (eventually #(= (+ 2 n) (count @made))))
                (is (= [:doing :todo :done] (peek @made))))))
          (testing "a second connector to the same repo is refused"
            (is (= :invalid-mutation (code (as "ann" {:member {:connectors {[nil {:project/id pid :connector/system :quiet
                                                                                   :connector/config {:repo "O/S"}}] '?_}}}))))
            (is (= 1 (count (list "ann")))))
          (testing "an editor cannot change or remove it"
            (is (= :forbidden (code (as "bob" {:member {:connectors {[{:connector/id cid} nil] '?_}}}))))
            (is (connector/running reg cid)))
          (testing "removed: stopped, and its card stays"
            (d/transact conn (db/card-tx "ann" nil {:card/id "c1" :card/project pid :card/title "T"
                                                    :card/lane :todo :card/rank "V"} nil))
            (db/save-link! conn cid {:link/ref "o/s#1" :link/card "c1" :link/synced {:card/title "T"}})
            (is (true? (get (as "ann" {:member {:connectors {[{:connector/id cid} nil] '?c}}}) 'c)))
            (is (nil? (connector/running reg cid)))
            (is (= [] (list "ann")))
            (is (= [] (db/links @conn cid)))
            (is (= "T" (:card/title (db/card @conn "c1")))))
          (testing "an unknown one"
            (is (= :not-found (code (as "ann" {:member {:connectors {[{:connector/id cid} nil] '?_}}})))))))
      (finally
        (connector/stop-all! reg)
        (db/release-conn! conn db-cfg)))))

(deftest connector-status-test
  (let [conn (db/create-conn! db-cfg)
        srv  (ksync/start conn)
        reg  (connector/registry {:conn conn :hub srv :factories {}})]
    (try
      (let [c (db/create-connector! conn {:connector/project "p" :connector/system :quiet :connector/config {}})]
        (connector/start-all! reg)
        (testing "one the server cannot run says why"
          (is (= {:running? false :ready? false :step :start :message "This server cannot run quiet connectors"}
                 (-> (connector/status reg (:connector/id c))
                     (merge (select-keys (:error (connector/status reg (:connector/id c))) [:step :message]))
                     (dissoc :error))))))
      (finally
        (connector/stop-all! reg)
        (db/release-conn! conn db-cfg)))))

(defrecord Broken []
  connector/Connector
  (mirrored [_] (throw (ex-info "cannot start" {})))
  (inbound [_ _] [])
  (outbound! [_ _ _ cb] (cb {:result :ok}))
  (reconcile! [_ _ cb] (cb {:result {:items [] :at 0}})))

(deftest start-fails-test
  (let [conn (db/create-conn! db-cfg)
        srv  (ksync/start conn)
        reg  (connector/registry {:conn conn :hub srv :factories {:broken (fn [_] (->Broken))}})
        api-fn (api/make-api {:conn conn :sync srv :connectors reg})
        as   (fn [uid pattern] (remote/execute api-fn pattern {:context {::oie/identity {:user-id uid}}}))]
    (try
      (db/upsert-user! conn {:user/id "ann" :user/email "ann@x.test" :user/name "Ann"})
      (let [pid (:project/id (db/create-project! conn "ann" {:project/name "P"}))
            r   (get (as "ann" {:member {:connectors {[nil {:project/id pid :connector/system :broken
                                                            :connector/config {}}] '?c}}}) 'c)]
        (testing "a connector that fails to start is kept, its status saying why"
          (is (= {:running? false :ready? false :error {:step :start :message "cannot start"}}
                 (update (:connector/status r) :error dissoc :at)))
          (is (= 1 (count (db/connectors @conn pid)))))
        (testing "a read of the project's connectors returns it, its status as data"
          (is (= {:step :start :message "cannot start"}
                 (-> (as "ann" {:member {:connectors {{:project/id pid} '?cs}}})
                     (get 'cs) first :connector/status :error (dissoc :at))))))
      (finally
        (connector/stop-all! reg)
        (db/release-conn! conn db-cfg)))))
