(ns sg.flybot.lasagna.remote.sync-test-server
  "A sync server over Jetty for the ClojureScript suite (`bb cljs-test`):
   prints its URL as the first line on stdout, then serves until stdin
   closes. Post 1 has a large `:body`, so every snapshot goes in chunks.
   `GET /hide?2,3` hides posts from the member's tree (`/hide?` shows all).
   WebSockets at `/sync`, Server-Sent Events at `/sse`; CBOR too."
  (:require [clojure.string :as str]
            [ring.adapter.jetty :as jetty]
            [sg.flybot.lasagna.remote.format :as format]
            [sg.flybot.lasagna.remote.format.cbor :as cbor]
            [sg.flybot.lasagna.remote.sync :as remote-sync]
            [sg.flybot.lasagna.remote.sync.sse :as sse]
            [sg.flybot.lasagna.remote.sync.ws :as ws]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.lww :as lww]
            [sg.flybot.lasagna.sync.path :as path]))

(def big-body (apply str (repeat 30000 "é😀x")))   ; 120k chars

(def db
  (atom (-> (into {} (for [id [1 2 3]]
                       [id {:post/id id :title (str "post " id) :likes 0 :secret "s"
                            :on (java.time.LocalDate/of 2026 12 id)}]))
            (assoc-in [1 :body] big-body))))

(def hidden (atom #{}))

;; every post has a java.time.LocalDate, sent as #time/date "2026-12-03"
(def handlers
  {'time/date {:type java.time.LocalDate :write str :read #(java.time.LocalDate/parse %)}})

(defn- posts [redact?]
  (let [shown #(cond-> % redact? (dissoc :secret))]
    (reify
      clojure.lang.ILookup
      (valAt [this q] (.valAt this q nil))
      (valAt [_ q nf] (let [p (get @db (:post/id q))]
                        (if (and p (not (and redact? (@hidden (:post/id p))))) (shown p) nf)))
      clojure.lang.Seqable
      (seq [_] (seq (map shown (remove #(and redact? (@hidden (:post/id %)))
                                       (sort-by :post/id (vals @db)))))))))

(defn- date-of
  "`GET /date?3`: post 3's date, as stored."
  [{:keys [query-string]}]
  (let [d (get-in @db [(parse-long query-string) :on])]
    {:status 200 :headers {"Access-Control-Allow-Origin" "*"} :body (str (.getName (class d)) " " d)}))

(defn- hide [{:keys [query-string]}]
  (reset! hidden (set (keep parse-long (str/split (or query-string "") #","))))
  {:status 200 :headers {"Access-Control-Allow-Origin" "*"} :body "ok"})

(def layout
  {:collections {[:posts] :post/id}
   :types       {'[:posts ?_ :likes] :counter}})

(defn -main
  [& _]
  (let [srv (remote-sync/start
              {:registry (sync/registry {:replica (lww/replica (assoc layout
                                                                 :actor
                                                                   "server"))
                                         :source {:posts (posts false)}
                                         :history (sync/memory-history)
                                         :handlers handlers})
               :handlers handlers
               :formats (conj (format/formats {:handlers handlers})
                              (cbor/cbor {:handlers handlers}))
               :data (fn [_request] {:member {:posts (posts true)}})
               :accept (fn [{:keys [paths before after]} cb]
                         (doseq [[_ q attr :as p] paths
                                 :let [v (path/get-path after p nil)]]
                           (cond
                             ;; the entity was deleted
                             (nil? attr) (swap! db dissoc (:post/id q))
                             ;; a counter: store this change's difference,
                             ;; since other changes may be stored meanwhile
                             (= :likes attr) (swap! db update-in
                                               [(:post/id q) attr]
                                               +
                                               (- v (path/get-path before p 0)))
                             :else (swap! db assoc-in [(:post/id q) attr] v)))
                         (cb {:result :ok}))})
        jetty (jetty/run-jetty
                (-> (fn [req]
                      (case (:uri req)
                        "/hide" (hide req)
                        "/date" (date-of req)
                        {:status 404}))
                    (ws/wrap-sync srv)
                    (sse/wrap-sync srv {:path "/sse" :heartbeat-ms 200}))
                {:port 0 :join? false})]
    (println (str "ws://localhost:" (.getPort (.getURI jetty)) "/sync"))
    (flush)
    (slurp *in*)
    (.stop jetty)
    (shutdown-agents)
    (System/exit 0)))
