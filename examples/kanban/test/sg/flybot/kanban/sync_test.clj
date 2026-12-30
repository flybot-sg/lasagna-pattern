(ns sg.flybot.kanban.sync-test
  "The board's sync server with several users, over in-memory channels:
   what each user sees, what they may write, and what reaches Datahike."
  (:require [clojure.test :refer [deftest is testing use-fixtures]]
            [datahike.api :as d]
            [flybot.oie.core :as oie]
            [sg.flybot.kanban.board :as board]
            [sg.flybot.kanban.server.system.db :as db]
            [sg.flybot.kanban.server.system.sync :as ksync]
            [sg.flybot.lasagna.remote.format :as format]
            [sg.flybot.lasagna.remote.sync.transport :as transport]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.lww :as lww]
            [sg.flybot.lasagna.sync.server :as server]
            [sg.flybot.lasagna.sync.client-view :as client-view]))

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

(defrecord Chan [sent closed]
  transport/Channel
  (send! [_ msg] (swap! sent conj msg))
  (close! [_ _] (reset! closed true))
  (wire-format [_] (format/edn)))

(defn- chan [] (->Chan (atom []) (atom false)))

(def ^:private pattern '{:projects ?projects :cards ?cards})

(defn- subscribe! [c version]
  (transport/received! *srv* (:cid c) (cond-> {:type :subscribe :sub :board :mode :replica
                                               :scope [:member] :pattern pattern}
                                        version (assoc :version version))))

(defn- connect!
  "Connect `user-id` and subscribe to the board; returns the client."
  [user-id]
  (let [c {:user   user-id
           :cid    (str "user:" user-id "/tab")
           :ch     (chan)
           :client (atom (sync/client {:replica (lww/replica (assoc board/layout :actor user-id))}))}]
    (transport/opened! *srv* (:cid c) {::oie/identity {:user-id user-id}} (:ch c))
    (subscribe! c nil)
    c))

(defn- reconnect!
  "Close `c`'s channel, run `f` while it is gone, then connect it again and
   resume its subscription from the version it holds."
  [c f]
  (transport/closed! *srv* (:cid c) (:ch c))
  (f)
  (let [c (assoc c :ch (chan))]
    (transport/opened! *srv*
                       (:cid c)
                       {::oie/identity {:user-id (:user c)}}
                       (:ch c))
    (subscribe! c (:version (client-view/view @(:client c) :board)))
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

(deftest removed-while-disconnected-test
  (let [pid (setup!)
        bob (connect! "bob")]
    (deliver! bob)
    (is (= ["c1"] (mapv :card/id (cards bob))))
    (testing "removed while not connected: resyncing skips the client"
      (let [bob (reconnect! bob
                            #(do (db/remove-member! *conn* pid "bob")
                                 (ksync/access-changed! *srv* "bob")))]
        (testing "but its resume says what it holds is stale"
          (is (= [:resumed] (mapv :type (deliver! bob))))
          (is (:stale? (client-view/view @(:client bob) :board))))
        (testing "and the resync it asks for drops it"
          (transport/received! *srv* (:cid bob) {:type :resync :sub :board})
          (deliver! bob)
          (is (empty? (cards bob)))
          (is (empty? (:projects (data bob)))))))))

(deftest logout-disconnects-test
  (setup!)
  (let [ann (connect! "ann")
        bob (connect! "bob")]
    (ksync/disconnect-user! *srv* "ann")
    (is @(:closed (:ch ann)))
    (is (not @(:closed (:ch bob))))))

(deftest removed-lane-test
  (let [pid (setup!)
        ann (connect! "ann")]
    (deliver! ann)
    (edit! ann #(board/edit-card % "c1" {:card/archived? true}))
    (deliver! ann)
    (testing "a lane removed with an archived card in it"
      (db/update-project! *conn* pid {:project/lanes (vec (remove (comp #{:todo} :lane/id) board/default-lanes))})
      (ksync/projects-changed! *srv*)
      (deliver! ann))
    (testing "the card can still be edited and unarchived"
      (let [cid (edit! ann #(board/edit-card % "c1" {:card/archived? false :card/title "Back"}))]
        (is (= {:type :ack} (answer (deliver! ann) cid)))
        (is (= "Back" (:card/title (db/card @*conn* "c1"))))))
    (testing "and shows in the first lane"
      (let [project (get (:projects (data ann)) {:project/id pid})]
        (is (= ["c1"] (mapv :card/id (board/lane-cards (cards ann) project :backlog))))))
    (testing "moving it out works; moving it back into the removed lane is refused"
      (let [out (edit! ann #(board/edit-card % "c1" {:card/lane :doing}))
            _   (is (= {:type :ack} (answer (deliver! ann) out)))
            in  (edit! ann #(board/edit-card % "c1" {:card/lane :todo}))]
        (is (= :invalid (get-in (answer (deliver! ann) in) [:error :type])))
        (is (= :doing (:card/lane (db/card @*conn* "c1"))))))))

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
        (is (= ["c1" "c2"] (mapv :card/id (board/lane-cards (cards bob) (db/project @*conn* pid) :todo))))))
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
    (testing "a rank ending in the zero digit"
      (let [cid (edit! ann #(board/edit-card % "c1" {:card/rank "V0"}))]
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

(deftest accept-failures-test
  ;; #51 review: only a failure that may pass keeps a change on the client
  (let [answer (fn [tx-fn]
                 (let [p (promise)]
                   ((ksync/make-accept *conn*)
                    {:tree {:cards (reify ksync/CardWrites (tx-for [_ _] (tx-fn)))}}
                    #(deliver p %))
                   (-> @p :error :type)))]
    (testing "the database cannot be reached: :unavailable, sent again later"
      (is (= :unavailable (answer #(throw (java.io.IOException. "disk gone")))))
      (is (= :unavailable (answer #(throw (ex-info "transact failed" {} (java.util.concurrent.TimeoutException.)))))))
    (testing "a refusal of the tree keeps its type"
      (is (= :forbidden (answer #(throw (ex-info "no" {:type :forbidden}))))))
    (testing "a change the database refuses would fail again: rolled back, not retried"
      (is (= :rejected (answer (constantly [{:card/id "x" :card/title 42}])))))))

(deftest unreadable-source-test
  ;; #52: the board's source failing stops no one's updates, and the
  ;; periodic `read-unread!` catches clients up once it reads again
  (let [pid   (setup!)
        dan   (connect! "dan")
        real  ksync/source
        down? (atom false)]
    (deliver! dan)
    (with-redefs [ksync/source (fn [conn] (if @down? (throw (ex-info "db down" {})) (real conn)))]
      (reset! down? true)
      (d/transact *conn* (db/card-tx "ann" nil {:card/id "c2" :card/project pid :card/title "Second"
                                                :card/lane :todo :card/rank "W"} nil))
      (testing "a notify while it is down: nothing thrown, nothing pushed"
        (server/notify! *srv* {})
        (is (= [] (deliver! dan)))
        (is (= ["c1"] (mapv :card/id (cards dan)))))
      (testing "while it is still down, reading again changes nothing"
        (ksync/read-unread! *srv*)
        (is (= [] (deliver! dan))))
      (testing "once it is back: read again, and pushed"
        (reset! down? false)
        (ksync/read-unread! *srv*)
        (deliver! dan)
        (is (= #{"c1" "c2"} (set (map :card/id (cards dan)))))
        (testing "then nothing is left to read"
          (ksync/read-unread! *srv*)
          (is (= [] (deliver! dan)))))
      (testing "a change made once it is back, before it is read again: read
                first, so the change is saved and acked, not taken for a no-op"
        (reset! down? true)
        (server/notify! *srv* {})
        (reset! down? false)
        (let [cid  (edit! dan #(assoc-in % [:cards {:card/id "c1"} :card/title] "Renamed"))
              msgs (deliver! dan)]
          (is (= {:type :ack} (answer msgs cid)))
          (is (= "Renamed" (:card/title (db/card @*conn* "c1")))))))))
