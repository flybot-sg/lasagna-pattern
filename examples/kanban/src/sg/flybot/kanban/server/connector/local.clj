(ns sg.flybot.kanban.server.connector.local
  "An in-process `remote.sync` transport: a client in the server's own
   process, such as a connector, talks to the sync server's hub without a
   socket. Messages are passed as they are, not encoded.

   Each direction has its own thread, so messages arrive in order, neither
   side runs inside the other's call, and closing runs after what was
   already sent."
  (:require
   [com.brunobonacci.mulog :as mu]
   [sg.flybot.pullable.remote.sync.transport :as transport])
  (:import
   [java.util.concurrent ExecutorService Executors]))

(defn- run-on [^ExecutorService ex f]
  (try
    (.execute ex (fn [] (try (f) (catch Throwable e (mu/log ::failed :error (ex-message e))))))
    (catch java.util.concurrent.RejectedExecutionException _ nil)))

(defn transport
  "A `transport/Transport` to `hub` in this process. The hub builds the
   client's tree from `request`."
  [hub request]
  (reify transport/Transport
    (open! [_ client-id _formats {:keys [on-open on-message on-close]}]
      (let [fmt       (first (transport/formats hub))
            closed?   (atom false)
            to-server (Executors/newSingleThreadExecutor)
            to-client (Executors/newSingleThreadExecutor)
            server-ch (promise)
            close!    (fn []
                        (when (compare-and-set! closed? false true)
                          (run-on to-server #(try (transport/closed! hub client-id @server-ch)
                                                  (finally (.shutdown to-server))))
                          (run-on to-client #(try (on-close) (finally (.shutdown to-client))))))
            channel   (fn [ex deliver!]
                        (reify transport/Channel
                          (send! [_ msg] (when-not @closed? (run-on ex #(deliver! msg))))
                          (close! [_ _] (close!))
                          (wire-format [_] fmt)))
            sch       (channel to-client on-message)
            cch       (channel to-server #(transport/received! hub client-id %))]
        (deliver server-ch sch)
        (run-on to-server (fn []
                            (transport/opened! hub client-id request sch)
                            (run-on to-client #(on-open cch))))))))

^:rct/test
(comment
  (require '[sg.flybot.pullable.remote.sync :as remote-sync]
           '[sg.flybot.pullable.sync :as sync]
           '[sg.flybot.pullable.sync.connection :as conn])
  (def db (atom {:n 1}))
  (def srv (remote-sync/start {:registry (sync/registry) :data (fn [req] {:n (:n @db) :who (:who req)})}))
  (def seen (atom []))
  (def c (remote-sync/connect (transport srv {:who "local"}) {:client-id "local-1"}))
  (defn on-x [{:keys [result]}] (swap! seen conj result))
  (conn/subscribe! c :x '{:n ?n :who ?w} on-x on-x)
  (defn wait [pred] (loop [i 0] (cond (pred) true (< i 200) (do (Thread/sleep 10) (recur (inc i))) :else false)))

  (wait #(seq @seen)) ;=> true
  (peek @seen) ;=> '{n 1 w "local"}
  (keys (remote-sync/clients srv)) ;=> ["local-1"]
  (swap! db update :n inc)
  (sg.flybot.pullable.sync.server/notify! srv)
  (wait #(= 2 ('n (peek @seen)))) ;=> true

  ;; closing reports to the hub
  (remote-sync/close! c)
  (wait #(empty? (remote-sync/clients srv))) ;=> true
  )
