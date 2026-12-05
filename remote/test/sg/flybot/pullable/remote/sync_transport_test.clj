(ns sg.flybot.pullable.remote.sync-transport-test
  "Transport-level behaviour over real connections: format negotiation, and
   SSE on an async Ring adapter."
  (:require
   [clojure.test :refer [deftest is testing]]
   [ring.adapter.jetty :as jetty]
   [sg.flybot.pullable.remote.format :as format]
   [sg.flybot.pullable.remote.sync :as remote-sync]
   [sg.flybot.pullable.remote.sync.sse :as sse]
   [sg.flybot.pullable.remote.sync.ws :as ws]
   [sg.flybot.pullable.sync :as sync]
   [sg.flybot.pullable.sync.connection :as conn]
   [sg.flybot.pullable.sync.lww :as lww]
   [sg.flybot.pullable.sync.server :as server]
   [ring.core.protocols :as ring-protocols]))

(defn- eventually
  "Wait up to 5s for `(f)` to be truthy; returns its last value."
  [f]
  (loop [n 250]
    (let [v (f)]
      (if (or v (zero? n)) v (do (Thread/sleep 20) (recur (dec n)))))))

(defn- call
  "Run an async op and wait for its callback's argument."
  [f & args]
  (let [p (promise)]
    (apply f (concat args [#(deliver p %)]))
    (deref p 5000 ::timeout)))

(defn- with-server
  "Run `(f srv urls)` with `srv` served over both transports by Jetty."
  [start-opts jetty-opts f]
  (let [srv   (remote-sync/start (merge {:registry (sync/registry) :data (constantly {:n 1})} start-opts))
        jetty (jetty/run-jetty (-> (fn
                                     ([_] {:status 404})
                                     ([_ respond _] (respond {:status 404})))
                                   (ws/wrap-sync srv {:path "/ws"})
                                   (sse/wrap-sync srv {:path "/sse" :heartbeat-ms 100}))
                               (merge {:port 0 :join? false} jetty-opts))
        port  (.getPort (.getURI jetty))]
    (try (f srv {:ws  (str "ws://localhost:" port "/ws")
                 :sse (str "http://localhost:" port "/sse")})
         (finally (.stop jetty)))))

(deftest not-a-websocket-test
  (let [h (ws/handler (remote-sync/start {:registry (sync/registry) :data (constantly {})}))]
    (is (= 400 (:status (h {:uri "/sync" :headers {}}))))))

(deftest negotiation-test
  (with-server {:formats [(format/edn)]} {}
    (fn [_ urls]
      (testing "the client's first format the server has"
        (doseq [t [(ws/transport (:ws urls)) (sse/transport (:sse urls))]]
          (let [c (remote-sync/connect t {:formats [(format/transit-json) (format/edn)] :retry-ms [50 200]})]
            (is (= '{n 1} (:result (call conn/subscribe! c :n '{:n ?n} (fn [_])))))
            (remote-sync/close! c))))
      (testing "or none: refused, and retried"
        (doseq [t [(ws/transport (:ws urls)) (sse/transport (:sse urls))]]
          (let [c (remote-sync/connect t {:formats [(format/transit-json)] :retry-ms [50 200]})]
            (Thread/sleep 300)
            (is (not (remote-sync/open? c)))
            (remote-sync/close! c)))))))

(deftest sse-needs-a-text-format-test
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"carry text"
                        (remote-sync/connect (sse/transport "http://localhost:1/sse")
                                             {:replica (lww/replica {:actor "x"})
                                              :formats [(format/transit-msgpack)]}))))

(deftest sse-async-test
  (let [db (atom {:n 1})]
    (with-server {:data (fn [_] {:n (:n @db)})} {:async? true}
      (fn [srv urls]
        (let [seen (atom nil)
              c    (remote-sync/connect (sse/transport (:sse urls)) {:retry-ms [50 200]})
              cid  (remote-sync/client-id c)]
          (testing "an event stream holds no thread with the async arity"
            (is (= '{n 1} (:result (call conn/subscribe! c :n '{:n ?n} #(reset! seen %)))))
            (swap! db assoc :n 2)
            (server/notify! srv)
            (is (eventually #(= '{n 2} (:result @seen)))))
          (testing "closing from the server completes the response; the client reconnects"
            (remote-sync/disconnect! srv cid)
            (is (eventually #(not (remote-sync/open? c))))
            (is (eventually #(remote-sync/open? c)))
            (swap! db assoc :n 3)
            (server/notify! srv)
            (is (eventually #(= '{n 3} (:result @seen)))))
          (testing "a client gone is noticed at the next heartbeat"
            (remote-sync/close! c)
            (is (eventually #(empty? (remote-sync/clients srv))))))))))

(defn- raw-sse
  "Run `(f url)` against a server that writes `parts` of an event stream,
   flushing each, then holds it open."
  [parts f]
  (let [done  (promise)
        jetty (jetty/run-jetty
               (fn [_]
                 {:status  200
                  :headers {"Content-Type" "text/event-stream"}
                  :body    (reify ring-protocols/StreamableResponseBody
                             (write-body-to-stream [_ _ out]
                               (doseq [^String part parts]
                                 (.write out (.getBytes part "UTF-8"))
                                 (.flush out)
                                 (Thread/sleep 50))
                               (deref done 5000 nil)))})
               {:port 0 :join? false})]
    (try (f (str "http://localhost:" (.getPort (.getURI jetty)) "/sse"))
         (finally (deliver done true) (.stop jetty)))))

(defn- statuses-of
  "Connect over SSE to `url` and return the statuses seen, once `pred`
   holds of them."
  [url transport-opts pred]
  (let [statuses (atom [])
        c (remote-sync/connect (sse/transport url transport-opts)
                               {:formats   [(format/edn)]
                                :retry-ms  [60000 60000]
                                :on-status #(swap! statuses conj %)})]
    (try (eventually #(pred @statuses)) @statuses
         (finally (remote-sync/close! c)))))

(deftest sse-line-endings-test
  (testing "lines end at \\r\\n, \\r or \\n, and a \\r\\n cut between two reads is one end"
    (raw-sse [": hi\r\n" "event: format\r" "\ndata: edn\r" "\r"]
             (fn [url]
               (is (= [:open] (statuses-of url {} #(= [:open] %))))))))

(deftest sse-line-limit-test
  (testing "a stream whose line never ends is closed by the client"
    (raw-sse ["event: format\ndata: edn\n\ndata: " (apply str (repeat 10000 "x"))]
             (fn [url]
               (is (= [:open :closed] (statuses-of url {:max-size 100} #(= [:open :closed] %))))))))
