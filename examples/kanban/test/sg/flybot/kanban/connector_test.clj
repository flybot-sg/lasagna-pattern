(ns sg.flybot.kanban.connector-test
  "The connector framework against a fake tracker, in process: a user's
   client and a connector on the same sync server, writing to Datahike."
  (:require
   [clojure.test :refer [deftest is testing]]
   [datahike.api :as d]
   [flybot.oie.core :as oie]
   [sg.flybot.kanban.board :as board]
   [sg.flybot.kanban.server.connector :as connector]
   [sg.flybot.kanban.server.connector.local :as local]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.kanban.server.system.progress :as progress]
   [sg.flybot.kanban.server.system.sync :as ksync]
   [sg.flybot.pullable.remote.sync :as remote-sync]
   [sg.flybot.pullable.remote.sync.transport :as transport]
   [sg.flybot.pullable.sync.connection :as conn]
   [sg.flybot.pullable.sync.lww :as lww]))

(def ^:private db-cfg {:store {:backend :mem :id "connector-test"} :schema-flexibility :write :keep-history? true})

;;=============================================================================
;; A fake tracker
;;=============================================================================

(defn- tracker [items]
  (atom {:clock (count items)
         :items (into {} (map-indexed (fn [i [ref fields]] [ref {:fields fields :at (inc i)}])) items)}))

(defn- edit-outside!
  "Change item `ref` in the tracker with `f`; returns it as a webhook's item."
  [t ref f]
  (let [t (swap! t (fn [{:keys [clock] :as t}]
                     (-> t (assoc :clock (inc clock))
                         (update-in [:items ref] #(-> % (update :fields f) (assoc :at (inc clock)))))))
        {:keys [fields at]} (get-in t [:items ref])]
    {:ref ref :remote-at at :fields fields}))

(defrecord Fake [t mode]
  connector/Connector
  (mirrored [_] #{:card/title :card/lane :card/tags :card/archived?})
  (inbound [_ event] (:items event))
  (outbound! [_ ref fields cb]
    (case (:outbound @mode :ok)
      :fail  (cb {:error {:type :unavailable}})
      :throw (do (swap! mode update :thrown (fnil inc 0))
                 (throw (ex-info "tracker down" {})))
      :hang  nil
      :ok    (do (swap! t (fn [{:keys [clock] :as t}]
                            (-> t (assoc :clock (inc clock))
                                (assoc-in [:items ref] {:fields fields :at (inc clock)}))))
                 (cb {:result :ok}))))
  (reconcile! [_ since cb]
    (swap! mode update :asked (fnil conj []) since)
    (when (pos? (:reconcile-throws @mode 0))
      (swap! mode update :reconcile-throws dec)
      (throw (ex-info "tracker down" {})))
    (let [{:keys [clock items]} @t]
      (cb {:result {:items (vec (for [[ref {:keys [fields at]}] items
                                      :when (or (nil? since) (>= at since))]
                                  {:ref ref :remote-at at :fields fields}))
                    :at clock}}))))

;;=============================================================================
;; Helpers
;;=============================================================================

(defn- eventually [f]
  (loop [i 0]
    (or (f) (when (< i 300) (Thread/sleep 10) (recur (inc i))))))

(defn- settle!
  "Let the connector's queued steps, and those they queue, run."
  [e]
  (dotimes [_ 6]
    (Thread/sleep 30)
    (let [p (promise)]
      (.execute ^java.util.concurrent.Executor (:executor e) #(deliver p true))
      (deref p 2000 nil))))

(defn- user-client
  "A user's sync client, as a browser has, in process."
  [srv user-id]
  (let [c (remote-sync/connect (local/transport srv {::oie/identity {:user-id user-id}})
                               {:client-id (str "user:" user-id "/test")
                                :replica   (lww/replica (assoc board/layout :actor user-id))})
        ready (promise)]
    (conn/subscribe! c :board '{:projects ?projects :cards ?cards} {:mode :replica :scope [:member]}
                     (fn [_]) #(deliver ready %))
    (deref ready 5000 nil)
    c))

(defn- change!
  "Change `c`'s board with `f`; the server's answer: `{:result change-id}`
   or `{:error ...}`."
  [c f]
  (let [p (promise)]
    (conn/change! c :board f #(deliver p %))
    (deref p 5000 {:error :timeout})))

(defn- shown?
  "Whether `c`'s board holds card `card-id`. The server pushes a card only
   once it holds it, and drops an edit of a card it does not hold yet."
  [c card-id]
  (some? (get (:cards (conn/data c :board)) {:card/id card-id})))

(defn- updated-by [conn card-id]
  (d/q '[:find ?u . :in $ ?id :where [?c :card/id ?id] [?c :card/updated-by ?u]] @conn card-id))

;;=============================================================================
;; Test
;;=============================================================================

(deftest fake-tracker-test
  (let [conn (db/create-conn! db-cfg)
        srv  (ksync/start conn)
        t    (tracker [["o/r#1" {:card/title "Issue one" :card/lane :doing :card/tags #{"bug"}}]
                       ["o/r#2" {:card/title "Issue two"}]])
        mode (atom {})
        reg  (connector/registry {:conn conn :hub srv :factories {:fake (fn [_] (->Fake t mode))}})]
    (try
      (db/upsert-user! conn {:user/id "ann" :user/email "ann@x.test" :user/name "Ann"})
      (let [pid  (:project/id (db/create-project! conn "ann" {:project/name "P"}))
            cid  (:connector/id (connector/add! reg {:project pid :system :fake :config {:repo "o/r"}}))
            e    (connector/running reg cid)
            card-id #(:link/card (db/link @conn cid %))
            card #(db/card @conn (card-id %))
            ann  (user-client srv "ann")]

        (testing "the tracker's items become cards, in the lane they name or the first"
          (is (eventually #(= 2 (count (db/cards @conn #{pid})))))
          (is (= {:card/title "Issue one" :card/lane :doing :card/tags #{"bug"}}
                 (select-keys (card "o/r#1") [:card/title :card/lane :card/tags])))
          (is (= :backlog (:card/lane (card "o/r#2"))))
          (is (= (ksync/connector-writer cid) (updated-by conn (card-id "o/r#1"))))
          (is (eventually #(= :backlog (get-in @t [:items "o/r#2" :fields :card/lane])))
              "the lane it was given is written back"))

        (testing "a webhook changes the card"
          (connector/receive! e {:items [(edit-outside! t "o/r#1" #(assoc % :card/title "Renamed"))]})
          (is (eventually #(= "Renamed" (:card/title (card "o/r#1"))))))

        (testing "a late webhook is dropped"
          (let [stale {:ref "o/r#1" :remote-at 1 :fields {:card/title "Old" :card/lane :doing}}]
            (connector/receive! e {:items [stale]})
            (connector/receive! e {:items [(edit-outside! t "o/r#1" #(assoc % :card/tags #{"bug" "ui"}))]})
            (is (eventually #(= #{"bug" "ui"} (:card/tags (card "o/r#1")))))
            (is (= "Renamed" (:card/title (card "o/r#1"))))))

        (testing "a move in the app is written out"
          (is (uuid? (:result (change! ann #(board/edit-card % (card-id "o/r#1") {:card/lane :review})))))
          (is (eventually #(= :review (get-in @t [:items "o/r#1" :fields :card/lane]))))
          (is (eventually #(let [l (db/link @conn cid "o/r#1")]
                             (and (= :review (get-in l [:link/synced :card/lane])) (nil? (:link/pushing l)))))))

        (testing "our own write coming back changes nothing"
          (connector/reconcile-soon! e)
          (settle! e)
          (is (= "ann" (updated-by conn (card-id "o/r#1")))))

        (testing "a failed write is retried by the next reconcile"
          (swap! mode assoc :outbound :fail)
          (is (uuid? (:result (change! ann #(board/edit-card % (card-id "o/r#1") {:card/lane :done})))))
          (settle! e)
          (is (= :review (get-in @t [:items "o/r#1" :fields :card/lane])))
          (is (nil? (:link/pushing (db/link @conn cid "o/r#1"))))
          (swap! mode assoc :outbound :ok)
          (connector/reconcile-soon! e)
          (is (eventually #(= :done (get-in @t [:items "o/r#1" :fields :card/lane])))))

        (testing "a connector changes only what it mirrors"
          (let [r (change! (:client e) #(board/edit-card % (card-id "o/r#1") {:card/body "from outside"}))]
            (is (= :forbidden (get-in r [:error :type])))))

        (testing "a card made in the app is not exported"
          (let [items (count (:items @t))]
            (is (uuid? (:result (change! ann #(board/add-card % "app-card" pid :todo "App only")))))
            (settle! e)
            (is (= items (count (:items @t))))))

        (testing "history names the connector"
          (is (= "Fake connector" (:by (first (progress/card-history @conn (card-id "o/r#1")))))))

        (testing "removing the connector keeps its cards"
          (let [cards (count (db/cards @conn #{pid}))]
            (connector/remove! reg cid)
            (is (nil? (db/connector @conn cid)))
            (is (empty? (db/links @conn cid)))
            (is (= cards (count (db/cards @conn #{pid}))))
            (is (eventually #(not (contains? (remote-sync/clients srv) (ksync/connector-writer cid)))))))
        (remote-sync/close! ann))
      (finally
        (connector/stop-all! reg)
        (db/release-conn! conn db-cfg)))))

(deftest failures-test
  (let [conn (db/create-conn! db-cfg)
        srv  (ksync/start conn)
        long-title (apply str (repeat (inc board/max-title) "x"))
        t    (tracker [["o/r#1" {:card/title "One" :card/lane :todo}]
                       ["o/r#2" {:card/title long-title}]
                       ["o/r#3" {:card/title ""}]])
        mode (atom {:reconcile-throws 1})
        reg  (connector/registry {:conn conn :hub srv :reconcile-ms 100 :callback-ms 300 :retry-ms 100
                                  :factories {:fake (fn [_] (->Fake t mode))
                                              :broken (fn [_] (throw (ex-info "no credentials" {})))}})]
    (try
      (db/upsert-user! conn {:user/id "ann" :user/email "ann@x.test" :user/name "Ann"})
      (let [pid (:project/id (db/create-project! conn "ann" {:project/name "P"}))
            cid (:connector/id (connector/add! reg {:project pid :system :fake}))
            e   (connector/running reg cid)
            card #(some->> (db/link @conn cid %) :link/card (db/card @conn))
            ann (user-client srv "ann")
            move! (fn [lane] (change! ann #(board/edit-card % (:card/id (card "o/r#1")) {:card/lane lane})))]

        (testing "a reconcile that throws does not stop the next ones"
          (is (eventually #(card "o/r#1"))))

        (testing "a blank title is the ref, and is not written back"
          (is (eventually #(= "o/r#3" (:card/title (card "o/r#3")))))
          (connector/reconcile-soon! e)
          (settle! e)
          (is (= "" (get-in @t [:items "o/r#3" :fields :card/title])))
          (is (= "o/r#3" (:card/title (card "o/r#3")))))

        (testing "a refused import is asked for again, and taken once it can be"
          (is (nil? (card "o/r#2")))
          ;; reconciles keep asking for it, and each import links it until
          ;; the server refuses it: the link does not stay
          (is (eventually #(nil? (db/link @conn cid "o/r#2"))))
          (edit-outside! t "o/r#3" #(assoc % :card/tags #{"later"}))   ; moves the tracker's clock on
          (is (eventually #(= #{"later"} (:card/tags (card "o/r#3")))))
          ;; o/r#2 last changed at 2: later reconciles ask from before it
          (is (eventually #(<= 2 (count (filter (fn [since] (and since (< since 2))) (:asked @mode))))))
          (edit-outside! t "o/r#2" #(assoc % :card/title "Short now"))
          (is (eventually #(= "Short now" (:card/title (card "o/r#2"))))))

        (testing "an outbound! that throws frees the card"
          (swap! mode assoc :outbound :throw)
          (is (uuid? (:result (move! :doing))))
          ;; the push is tried, then the card freed in a later step: wait
          ;; for both, as a slow machine may check in between
          (is (eventually #(pos? (:thrown @mode 0))))
          (is (eventually #(nil? (:link/pushing (db/link @conn cid "o/r#1")))))
          (swap! mode assoc :outbound :ok)
          (is (uuid? (:result (move! :review))))
          (is (eventually #(= :review (get-in @t [:items "o/r#1" :fields :card/lane])))))

        (testing "an outbound! that never answers frees the card after a while"
          (swap! mode assoc :outbound :hang)
          (is (uuid? (:result (move! :done))))
          (is (eventually #(:link/pushing (db/link @conn cid "o/r#1"))))
          (is (eventually #(nil? (:link/pushing (db/link @conn cid "o/r#1")))))
          (swap! mode assoc :outbound :ok)
          (is (eventually #(= :done (get-in @t [:items "o/r#1" :fields :card/lane])))
              "the next reconcile writes it"))

        (testing "a connector that cannot start does not stop the others"
          (let [bad (db/create-connector! conn {:connector/project pid :connector/system :broken})
                reg2 (connector/registry {:conn conn :hub srv :factories {:fake (fn [_] (->Fake t mode))
                                                                         :broken (fn [_] (throw (ex-info "no credentials" {})))}})]
            (try
              (connector/start-all! reg2)
              (is (nil? (connector/running reg2 (:connector/id bad))))
              (is (some? (connector/running reg2 cid)))
              (finally (connector/stop-all! reg2) (db/delete-connector! conn (:connector/id bad))))))

        (testing "removing waits for the running step: no link is left"
          (connector/receive! e {:items (vec (for [i (range 20)] {:ref (str "o/r#x" i) :remote-at (+ 100 i)
                                                                  :fields {:card/title (str "X" i)}}))})
          (connector/remove! reg cid)
          (Thread/sleep 200)
          (is (empty? (db/links @conn cid))))
        (remote-sync/close! ann))
      (finally
        (connector/stop-all! reg)
        (db/release-conn! conn db-cfg)))))

(defn- first-subscribe-fails
  "`hub`, but the first subscription it receives comes with a bad scope,
   which the server refuses."
  [hub]
  (let [n (atom 0)]
    (reify transport/Hub
      (formats [_] (transport/formats hub))
      (opened! [_ cid req ch] (transport/opened! hub cid req ch))
      (received! [_ cid msg]
        (transport/received! hub cid (cond-> msg
                                       (and (= :subscribe (:type msg)) (= 1 (swap! n inc)))
                                       (assoc :scope 42))))
      (closed! [_ cid ch] (transport/closed! hub cid ch)))))

(deftest subscription-retry-test
  (let [conn (db/create-conn! db-cfg)
        srv  (ksync/start conn)
        t    (tracker [["o/r#1" {:card/title "One"}]])
        reg  (connector/registry {:conn conn :hub (first-subscribe-fails srv) :retry-ms 100
                                  :factories {:fake (fn [_] (->Fake t (atom {})))}})]
    (try
      (db/upsert-user! conn {:user/id "ann" :user/email "ann@x.test" :user/name "Ann"})
      (let [pid (:project/id (db/create-project! conn "ann" {:project/name "P"}))
            cid (:connector/id (connector/add! reg {:project pid :system :fake}))]
        (is (eventually #(db/link @conn cid "o/r#1")) "it subscribes again, then imports"))
      (finally
        (connector/stop-all! reg)
        (db/release-conn! conn db-cfg)))))

(deftest lanes-and-import-test
  ;; for the GitHub connector (#55): an item may be left out of import, and
  ;; a linked item's lane may be one the project lacks, or none
  (let [conn (db/create-conn! db-cfg)
        srv  (ksync/start conn)
        t    (tracker [["o/r#1" {:card/title "One" :card/lane :doing}]])
        mode (atom {})
        reg  (connector/registry {:conn conn :hub srv :factories {:fake (fn [_] (->Fake t mode))}})]
    (try
      (db/upsert-user! conn {:user/id "ann" :user/email "ann@x.test" :user/name "Ann"})
      (let [pid  (:project/id (db/create-project! conn "ann" {:project/name "P"}))
            cid  (:connector/id (connector/add! reg {:project pid :system :fake}))
            e    (connector/running reg cid)
            card #(some->> (db/link @conn cid %) :link/card (db/card @conn))
            ann  (user-client srv "ann")]
        (is (eventually #(= :doing (:card/lane (card "o/r#1")))))

        (testing "an item marked :import? false becomes no card"
          (connector/receive! e {:items [{:ref "o/r#9" :remote-at 100 :import? false
                                          :fields {:card/title "Not for the board"}}]})
          (settle! e)
          (is (nil? (db/link @conn cid "o/r#9"))))

        (testing "a linked item with no lane moves its card to the first lane"
          (swap! mode assoc :outbound :fail)      ; nothing goes out for now
          (connector/receive! e {:items [(edit-outside! t "o/r#1" #(dissoc % :card/lane))]})
          (is (eventually #(= :backlog (:card/lane (card "o/r#1"))))))

        (testing "a later edit outside, still with no lane, keeps a move made in the app"
          (is (uuid? (:result (change! ann #(board/edit-card % (:card/id (card "o/r#1")) {:card/lane :review})))))
          (connector/receive! e {:items [(edit-outside! t "o/r#1" #(assoc % :card/title "Renamed"))]})
          (is (eventually #(= "Renamed" (:card/title (card "o/r#1")))))
          (settle! e)
          (is (= :review (:card/lane (card "o/r#1")))))

        (testing "and the card's lane goes out once the tracker takes writes"
          (swap! mode assoc :outbound :ok)
          (connector/reconcile-soon! e)
          (is (eventually #(= :review (get-in @t [:items "o/r#1" :fields :card/lane]))))))
      (finally
        (connector/stop-all! reg)
        (db/release-conn! conn db-cfg)))))

(deftest restart-and-status-test
  (let [conn (db/create-conn! db-cfg)
        srv  (ksync/start conn)
        t    (tracker [["o/r#1" {:card/title "One"}]])
        mode (atom {})
        reg  (connector/registry {:conn conn :hub srv :callback-ms 300
                                  :factories {:fake (fn [_] (->Fake t mode))}})]
    (try
      (db/upsert-user! conn {:user/id "ann" :user/email "ann@x.test" :user/name "Ann"})
      (let [pid  (:project/id (db/create-project! conn "ann" {:project/name "P"}))
            cid  (:connector/id (connector/add! reg {:project pid :system :fake}))
            card #(some->> (db/link @conn cid %) :link/card (db/card @conn))
            ann  (user-client srv "ann")]
        (is (eventually #(card "o/r#1")))
        (testing "its status: ready, and when it last reconciled"
          (is (eventually #(:reconciled-at (connector/status reg cid))))
          (is (= {:running? true :ready? true} (dissoc (connector/status reg cid) :reconciled-at))))

        (testing "a failed write is its last error"
          (is (eventually #(shown? ann (:card/id (card "o/r#1")))))
          (is (eventually #(let [l (db/link @conn cid "o/r#1")]
                             (and (= :backlog (get-in l [:link/synced :card/lane])) (nil? (:link/pushing l)))))
              "the lane it was given is written back first")
          (swap! mode assoc :outbound :fail)
          (is (uuid? (:result (change! ann #(board/edit-card % (:card/id (card "o/r#1")) {:card/lane :doing})))))
          (is (eventually #(= {:step :outbound :message "unavailable"}
                              (select-keys (:error (connector/status reg cid)) [:step :message]))))
          (swap! mode assoc :outbound :ok))

        (testing "a write left unanswered by a stopped run is not taken for ours"
          (swap! mode assoc :outbound :hang)
          (is (uuid? (:result (change! ann #(board/edit-card % (:card/id (card "o/r#1")) {:card/title "Pushed"})))))
          (is (eventually #(:link/pushing (db/link @conn cid "o/r#1")))))

        (testing "run again, as its client id was, it still mirrors both ways"
          (let [before (connector/running reg cid)]
            (swap! mode assoc :outbound :ok)
            (connector/restart! reg pid)
            (is (eventually #(not (identical? before (connector/running reg cid)))) "in the background")
            (is (eventually #(= "Pushed" (get-in @t [:items "o/r#1" :fields :card/title])))
                "the write goes out again, its pushing cleared")
            (is (nil? (:error (connector/status reg cid))) "a fresh start")
            (is (eventually #(= :doing (get-in @t [:items "o/r#1" :fields :card/lane])))
                "the move the failed write left behind goes out")
            (connector/receive! (connector/running reg cid)
                                {:items [(edit-outside! t "o/r#1" #(assoc % :card/title "Renamed"))]})
            (is (eventually #(= "Renamed" (:card/title (card "o/r#1")))))
            (is (uuid? (:result (change! ann #(board/edit-card % (:card/id (card "o/r#1")) {:card/lane :review})))))
            (is (eventually #(= :review (get-in @t [:items "o/r#1" :fields :card/lane]))))))
        (remote-sync/close! ann))
      (finally
        (connector/stop-all! reg)
        (db/release-conn! conn db-cfg)))))
