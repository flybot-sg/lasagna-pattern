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

(defrecord Fake [t fail?]
  connector/Connector
  (mirrored [_] #{:card/title :card/lane :card/tags :card/archived?})
  (inbound [_ event] (:items event))
  (outbound! [_ ref fields cb]
    (if @fail?
      (cb {:error {:type :unavailable}})
      (do (swap! t (fn [{:keys [clock] :as t}]
                     (-> t (assoc :clock (inc clock))
                         (assoc-in [:items ref] {:fields fields :at (inc clock)}))))
          (cb {:result :ok}))))
  (reconcile! [_ since cb]
    (let [{:keys [clock items]} @t]
      (cb {:result {:items (vec (for [[ref {:keys [fields at]}] items
                                      :when (or (nil? since) (> at since))]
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
        fail? (atom false)
        reg  (connector/registry {:conn conn :hub srv :factories {:fake (fn [_] (->Fake t fail?))}})]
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
          (reset! fail? true)
          (is (uuid? (:result (change! ann #(board/edit-card % (card-id "o/r#1") {:card/lane :done})))))
          (settle! e)
          (is (= :review (get-in @t [:items "o/r#1" :fields :card/lane])))
          (is (nil? (:link/pushing (db/link @conn cid "o/r#1"))))
          (reset! fail? false)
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

