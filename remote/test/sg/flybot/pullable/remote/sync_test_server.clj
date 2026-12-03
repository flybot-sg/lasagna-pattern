(ns sg.flybot.pullable.remote.sync-test-server
  "A sync server over Jetty for the ClojureScript suite (`bb cljs-test`):
   prints its URL as the first line on stdout, then serves until stdin
   closes."
  (:require
   [ring.adapter.jetty :as jetty]
   [sg.flybot.pullable.remote.sync :as remote-sync]
   [sg.flybot.pullable.sync :as sync]
   [sg.flybot.pullable.sync.lww :as lww]))

(def db
  (atom (into {} (for [id [1 2 3]]
                   [id {:post/id id :title (str "post " id) :likes 0 :secret "s"}]))))

(defn- posts [redact?]
  (let [shown #(cond-> % redact? (dissoc :secret))]
    (reify
      clojure.lang.ILookup
      (valAt [this q] (.valAt this q nil))
      (valAt [_ q nf] (if-let [p (get @db (:post/id q))] (shown p) nf))
      clojure.lang.Seqable
      (seq [_] (seq (map shown (sort-by :post/id (vals @db))))))))

(def layout
  {:collections {[:posts] :post/id}
   :types       {'[:posts ?_ :likes] :counter}})

(defn -main [& _]
  (let [srv   (remote-sync/start
               {:registry (sync/registry {:replica (lww/replica (assoc layout :actor "server"))
                                          :source  {:posts (posts false)}
                                          :history (sync/memory-history)})
                :data     (fn [_request] {:member {:posts (posts true)}})
                :accept   (fn [{:keys [paths after]} cb]
                            (doseq [[_ q attr :as p] paths]
                              (swap! db assoc-in [(:post/id q) attr] (sync/get-path after p nil)))
                            (cb {:result :ok}))})
        jetty (jetty/run-jetty (remote-sync/wrap-sync (fn [_] {:status 404}) srv)
                               {:port 0 :join? false})]
    (println (str "ws://localhost:" (.getPort (.getURI jetty)) "/sync"))
    (flush)
    (slurp *in*)
    (.stop jetty)
    (shutdown-agents)
    (System/exit 0)))
