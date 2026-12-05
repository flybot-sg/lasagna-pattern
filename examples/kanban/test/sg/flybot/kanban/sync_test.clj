(ns sg.flybot.kanban.sync-test
  "The board's sync server with several users, over in-memory channels:
   what each user sees, what they may write, and what reaches Datahike."
  (:require
   [clojure.test :refer [deftest is testing use-fixtures]]
   [datahike.api :as d]
   [flybot.oie.core :as oie]
   [sg.flybot.kanban.board :as board]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.kanban.server.system.sync :as ksync]
   [sg.flybot.pullable.remote.format :as format]
   [sg.flybot.pullable.remote.sync.transport :as transport]
   [sg.flybot.pullable.sync :as sync]
   [sg.flybot.pullable.sync.lww :as lww]))

(def ^:private db-cfg {:store {:backend :mem :id "sync-test"} :schema-flexibility :write :keep-history? true})

(def ^:dynamic *conn* nil)
(def ^:dynamic *srv* nil)

(use-fixtures :each
  (fn [t]
    (let [conn (db/create-conn! db-cfg)]
      (try (binding [*conn* conn *srv* (ksync/start conn)] (t))
           (finally (db/release-conn! conn db-cfg))))))

;;=============================================================================
;; Clients over in-memory channels
;;=============================================================================

(defrecord Chan [sent]
  transport/Channel
  (send! [_ msg] (swap! sent conj msg))
  (close! [_ _])
  (wire-format [_] (format/edn)))

(def ^:private pattern '{:projects ?projects :cards ?cards})

(defn- connect!
  "Connect `user-id` and subscribe to the board; returns the client."
  [user-id]
  (let [c {:cid    (str "user:" user-id "/tab")
           :ch     (->Chan (atom []))
           :client (atom (sync/client {:replica (lww/replica (assoc board/layout :actor user-id))}))}]
    (transport/opened! *srv* (:cid c) {::oie/identity {:user-id user-id}} (:ch c))
    (transport/received! *srv* (:cid c) {:type :subscribe :sub :board :mode :replica
                                         :scope [:member] :pattern pattern})
    c))

(defn- deliver!
  "Apply the messages `c` was sent; returns them."
  [{:keys [ch client]}]
  (let [[msgs _] (reset-vals! (:sent ch) [])]
    (swap! client #(reduce sync/receive % msgs))
    msgs))

(defn- data [c] (sync/replica-data @(:client c) :board))
(defn- cards [c] (vec (:cards (data c))))
(defn- card [c id] (get (:cards (data c)) {:card/id id}))

(defn- edit!
  "Make a local edit `f` on `c`'s replica and send it. Returns the change id."
  [c f]
  (let [cid        (keyword (str (gensym "ch")))
        [cl msg]   (sync/change @(:client c) :board cid (f (data c)))]
    (reset! (:client c) cl)
    (transport/received! *srv* (:cid c) msg)
    cid))

(defn- answer
  "The ack or reject of change `cid` among `msgs`."
  [msgs cid]
  (some #(when (= cid (:change-id %)) (select-keys % [:type :error])) msgs))

;;=============================================================================
;; Fixtures
;;=============================================================================

(defn- user! [id] (db/upsert-user! *conn* {:user/id id :user/email (str id "@x.test") :user/name id}))

(defn- setup!
  "Project p with ann (admin), dan (editor), bob (viewer); cy in none.
   One card, c1, in :todo."
  []
  (run! user! ["ann" "dan" "bob" "cy"])
  (let [pid (:project/id (db/create-project! *conn* "ann" {:project/name "P"}))]
    (db/set-member! *conn* pid "dan" :editor)
    (db/set-member! *conn* pid "bob" :viewer)
    (d/transact *conn* (db/card-tx "ann" nil {:card/id "c1" :card/project pid :card/title "First"
                                              :card/lane :todo :card/rank "V"} nil))
    pid))

;;=============================================================================
;; Tests
;;=============================================================================

(deftest reads-follow-membership-test
  (let [pid (setup!)
        ann (connect! "ann")
        cy  (connect! "cy")]
    (deliver! ann)
    (deliver! cy)
    (testing "a member sees the project and its cards"
      (is (= [pid] (mapv :project/id (:projects (data ann)))))
      (is (= ["c1"] (mapv :card/id (cards ann)))))
    (testing "server-kept fields are not synced"
      (is (= #{:card/id :card/project :card/title :card/lane :card/rank} (set (keys (card ann "c1"))))))
    (testing "someone else sees nothing of it"
      (is (empty? (:projects (data cy))))
      (is (empty? (cards cy))))
    (testing "until made a member: their clients get a fresh snapshot"
      (db/set-member! *conn* pid "cy" :viewer)
      (ksync/access-changed! *srv* "cy")
      (deliver! cy)
      (is (= ["c1"] (mapv :card/id (cards cy)))))))

(deftest editor-writes-test
  (let [pid (setup!)
        ann (connect! "ann")
        bob (connect! "bob")]
    (deliver! ann)
    (deliver! bob)
    (testing "adding a card: stored with who made it, pushed to other members"
      (let [cid (edit! ann #(board/add-card % "c2" pid :todo "Second"))]
        (is (= {:type :ack} (answer (deliver! ann) cid)))
        (is (= "Second" (:card/title (db/card @*conn* "c2"))))
        (is (= "ann" (:card/created-by (d/pull @*conn* [:card/created-by] [:card/id "c2"]))))
        (deliver! bob)
        (is (= ["c1" "c2"] (mapv :card/id (board/lane-cards (cards bob) pid :todo))))))
    (testing "moving a card"
      (let [cid (edit! ann #(board/move-card % "c2" :doing nil))]
        (is (= {:type :ack} (answer (deliver! ann) cid)))
        (is (= :doing (:card/lane (db/card @*conn* "c2"))))))
    (testing "archiving a card"
      (let [cid (edit! ann #(board/edit-card % "c1" {:card/archived? true}))]
        (is (= {:type :ack} (answer (deliver! ann) cid)))
        (is (true? (:card/archived? (db/card @*conn* "c1"))))))
    (testing "removing an optional attribute retracts it"
      (edit! ann #(board/edit-card % "c2" {:card/body "notes"}))
      (deliver! ann)
      (let [cid (edit! ann #(board/edit-card % "c2" {:card/body nil}))]
        (is (= {:type :ack} (answer (deliver! ann) cid)))
        (is (nil? (:card/body (db/card @*conn* "c2"))))))))

(deftest refused-writes-test
  (let [_   (setup!)
        ann (connect! "ann")
        bob (connect! "bob")]
    (deliver! ann)
    (deliver! bob)
    (testing "a viewer cannot write; the change rolls back"
      (let [cid (edit! bob #(board/edit-card % "c1" {:card/title "Mine"}))]
        (is (= "Mine" (:card/title (card bob "c1"))))
        (is (= :forbidden (get-in (answer (deliver! bob) cid) [:error :type])))
        (is (= "First" (:card/title (card bob "c1"))))
        (is (= "First" (:card/title (db/card @*conn* "c1"))))))
    (testing "a lane the project does not have"
      (let [cid (edit! ann #(board/edit-card % "c1" {:card/lane :nowhere}))]
        (is (= :invalid (get-in (answer (deliver! ann) cid) [:error :type])))
        (is (= :todo (:card/lane (card ann "c1"))))))
    (testing "a blank title"
      (let [cid (edit! ann #(board/edit-card % "c1" {:card/title " "}))]
        (is (= :invalid (get-in (answer (deliver! ann) cid) [:error :type])))))
    (testing "a field the server keeps"
      (let [cid (edit! ann #(board/edit-card % "c1" {:card/created-by "bob"}))]
        (is (= :forbidden (get-in (answer (deliver! ann) cid) [:error :type])))))
    (testing "deleting a card: archive it instead"
      (let [cid (edit! ann #(assoc-in % [:cards {:card/id "c1"}] nil))]
        (is (= :forbidden (get-in (answer (deliver! ann) cid) [:error :type])))
        (is (some? (db/card @*conn* "c1")))))
    (testing "a card in a project the user is not in"
      (let [other (:project/id (db/create-project! *conn* "bob" {:project/name "Bob's"}))
            cid   (edit! ann #(board/add-card % "c9" other :todo "Sneaky"))]
        (is (= :forbidden (get-in (answer (deliver! ann) cid) [:error :type])))
        (is (nil? (db/card @*conn* "c9")))))))

(deftest concurrent-tags-test
  (let [_   (setup!)
        ann (connect! "ann")
        dan (connect! "dan")]
    (deliver! ann)
    (deliver! dan)
    (testing "tags added at the same time both stay, in the replicas and in Datahike"
      (let [a (edit! ann #(board/edit-card % "c1" {:card/tags #{"ui"}}))
            b (edit! dan #(board/edit-card % "c1" {:card/tags #{"infra"}}))]
        (is (= {:type :ack} (answer (deliver! ann) a)))
        (is (= {:type :ack} (answer (deliver! dan) b)))
        (deliver! ann)
        (is (= #{"ui" "infra"} (:card/tags (db/card @*conn* "c1"))))
        (is (= #{"ui" "infra"} (:card/tags (card ann "c1"))))
        (is (= #{"ui" "infra"} (:card/tags (card dan "c1"))))))
    (testing "and so does a removal next to an add"
      (let [a (edit! ann #(board/edit-card % "c1" {:card/tags #{"infra"}}))
            b (edit! dan #(board/edit-card % "c1" {:card/tags #{"ui" "infra" "api"}}))]
        (deliver! ann)
        (deliver! dan)
        (is (every? some? [a b]))
        (is (= #{"infra" "api"} (:card/tags (db/card @*conn* "c1"))))))))
