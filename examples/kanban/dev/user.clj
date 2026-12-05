(ns user
  "REPL development.

   (start!)                ; dev mode: Ann logged in, a demo project seeded
   (start! {:dev {:user {:id \"dev-bob\" :name \"Bob\" :email \"bob@x.test\"}}})
   (sys/stop!)

   Frontend: (shadow.cljs.devtools.server/start!) (shadow.cljs.devtools.api/watch :app),
   then http://localhost:3000 (proxies to the backend on 8080)."
  (:require
   [sg.flybot.kanban.server.system :as sys]))

(def dev-cfg
  {:mode :dev
   :server {:port 8080 :base-url "http://localhost:8080"}
   :db {:backend :mem :id "kanban"}
   :auth {:owner-emails "ann@x.test"}
   :init {:seed? true}
   :dev {:user {:id "dev-ann" :name "Ann" :email "ann@x.test"}}})

(defn start!
  ([] (start! {}))
  ([config] (sys/start! (merge-with merge dev-cfg config))))

(comment
  (start!)
  (sys/stop!))
