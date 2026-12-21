(ns sg.flybot.kanban.system-test
  "The dev system on Jetty: the pull API over HTTP, the board over
   Server-Sent Events, with the JVM sync client."
  (:require
   [clojure.test :refer [deftest is testing]]
   [cognitect.transit :as transit]
   [robertluo.fun-map :refer [halt!]]
   [sg.flybot.kanban.board :as board]
   [sg.flybot.kanban.server.system :as sys]
   [sg.flybot.kanban.server.system.db :as db]
   [sg.flybot.pullable.remote.sync :as remote-sync]
   [sg.flybot.pullable.remote.sync.sse :as sse]
   [sg.flybot.pullable.sync.connection :as conn]
   [sg.flybot.pullable.sync.lww :as lww])
  (:import
   [java.io ByteArrayInputStream ByteArrayOutputStream]
   [java.net URI]
   [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]))

(def ^:private dev-user {:id "dev-ann" :name "Ann" :email "ann@x.test"})

(defn- with-system [f]
  (let [s (sys/make-system {:mode :dev :server {:port 0} :db {:backend :mem :id "system-test"}
                            :init {:seed? true} :dev {:user dev-user}})]
    (try (f s (str "http://localhost:" (:port (::sys/http-server s))))
         (finally (halt! s)))))

(defn- pull
  "POST `pattern` to the pull API; `[status body]`."
  [base pattern]
  (let [out (ByteArrayOutputStream.)
        _   (transit/write (transit/writer out :json) {:pattern pattern})
        req (-> (HttpRequest/newBuilder (URI. (str base "/api")))
                (.header "Content-Type" "application/transit+json")
                (.header "Accept" "application/transit+json")
                (.POST (HttpRequest$BodyPublishers/ofByteArray (.toByteArray out)))
                .build)
        res (.send (HttpClient/newHttpClient) req (HttpResponse$BodyHandlers/ofByteArray))]
    [(.statusCode res)
     (transit/read (transit/reader (ByteArrayInputStream. (.body res)) :json))]))

(defn- eventually [f]
  (loop [n 250]
    (let [v (f)]
      (if (or v (zero? n)) v (do (Thread/sleep 20) (recur (dec n)))))))

(defn- call [f & args]
  (let [p (promise)]
    (apply f (concat args [#(deliver p %)]))
    (deref p 5000 ::timeout)))

(deftest pull-api-test
  (with-system
    (fn [s base]
      (let [conn (:conn (::sys/db s))]
        (db/upsert-user! conn {:user/id "bob" :user/email "bob@x.test" :user/name "Bob"})
        (testing "me, with the seeded demo project"
          (let [[status r] (pull base '{:member {:me ?me}})]
            (is (= 200 status))
            (is (= "Ann" (:name (get r 'me))))
            (is (= [:admin] (vals (:memberships (get r 'me))))))
          (is (= ["Demo"] (mapv :project/name (get (second (pull base '{:member {:projects ?ps}})) 'ps)))))
        (testing "create a project, add a member"
          (let [[status r] (pull base {:member {:projects {[nil {:project/name "Infra"}] '?p}}})
                pid        (:project/id (get r 'p))]
            (is (= 200 status))
            (is (string? pid))
            (is (= 200 (first (pull base {:member {:members {[nil {:project/id pid :user/email "bob@x.test"
                                                                   :member/role :viewer}] '?_}}}))))
            (is (= {"bob" :viewer "dev-ann" :admin}
                   (into {} (map (juxt :user/id :member/role))
                         (get (second (pull base {:member {:members {{:project/id pid} '?ms}}})) 'ms))))
            (testing "refused"
              (is (= 404 (first (pull base {:member {:members {[nil {:project/id pid :user/email "nobody@x.test"
                                                                     :member/role :viewer}] '?_}}}))))
              (is (= 422 (first (pull base {:member {:members {[{:project/id pid :user/id "dev-ann"} nil] '?_}}}))))
              (is (= 422 (first (pull base {:member {:projects {[{:project/id pid} {:project/lanes []}] '?_}}}))))
              (testing "leaving no admin, through either branch"
                (is (= 422 (first (pull base {:member {:members {[nil {:project/id pid :user/email "ann@x.test"
                                                                       :member/role :viewer}] '?_}}}))))
                (is (= 422 (first (pull base {:member {:members {[{:project/id pid :user/id "dev-ann"}
                                                                  {:member/role :editor}] '?_}}})))))
              (testing "a role for someone who is not a member"
                (is (= 404 (first (pull base {:member {:members {[{:project/id pid :user/id "someone"}
                                                                  {:member/role :editor}] '?_}}}))))
                (is (empty? (db/memberships @conn "someone")) "nothing written")))
            (testing "with another admin, an admin may step down"
              (is (= 200 (first (pull base {:member {:members {[{:project/id pid :user/id "bob"} {:member/role :admin}] '?_}}}))))
              (is (= 200 (first (pull base {:member {:members {[{:project/id pid :user/id "dev-ann"} {:member/role :editor}] '?_}}})))))))
        (testing "users are not listed"
          (let [[status body] (pull base '{:member {:users ?us}})]
            (is (= [403 :schema-violation] [status (:code (first (:errors body)))]))))))))

(deftest board-over-sse-test
  (with-system
    (fn [s base]
      (let [seen (atom nil)
            c    (remote-sync/connect (sse/transport (str base "/sync"))
                                      {:replica (lww/replica (assoc board/layout :actor "tab-1"))
                                       :retry-ms [50 200]})]
        (try
          (testing "the board arrives as a replica"
            (let [r (call conn/subscribe! c :board '{:projects ?projects :cards ?cards}
                          {:mode :replica :scope [:member]} #(reset! seen %))]
              (is (= ["Demo"] (mapv :project/name (get-in r [:result 'projects]))))
              (is (= 12 (count (get-in r [:result 'cards]))))))
          (testing "a card moved here is saved, and comes back as the server's"
            (let [data (conn/data c :board)
                  card (first (board/lane-cards (:cards data) (first (:projects data)) :todo))
                  r    (call conn/change! c :board #(board/move-card % (:card/id card) :doing nil))]
              (is (contains? r :result))
              (is (= :doing (:card/lane (db/card @(:conn (::sys/db s)) (:card/id card)))))
              (is (= :doing (eventually #(:card/lane (get (:cards (conn/data c :board)) {:card/id (:card/id card)})))))))
          (finally (remote-sync/close! c)))))))
