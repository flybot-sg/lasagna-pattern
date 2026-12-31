(ns sg.flybot.kanban.server.connector.local-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.kanban.server.connector.local :refer [transport]]
            [sg.flybot.lasagna.remote.sync :as remote-sync]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.connection :as conn]
            sg.flybot.lasagna.sync.server))

(deftest transport-test
  (let [db (atom {:n 1})
        srv (remote-sync/start {:registry (sync/registry)
                                :data (fn [req] {:n (:n @db) :who (:who req)})})
        seen (atom [])
        c (remote-sync/connect (transport srv {:who "local"})
                               {:client-id "local-1"})
        on-x (fn on-x [{:keys [result]}] (swap! seen conj result))]
    (conn/subscribe! c :x '{:n ?n :who ?w} on-x on-x)
    (let [wait (fn wait [pred]
                 (loop [i 0]
                   (cond (pred) true
                         (< i 200) (do (Thread/sleep 10) (recur (inc i)))
                         :else false)))]
      (is (true? (wait #(seq @seen))))
      (is (= '{n 1 w "local"} (peek @seen)))
      (is (= ["local-1"] (keys (remote-sync/clients srv))))
      (swap! db update :n inc)
      (sg.flybot.lasagna.sync.server/notify! srv)
      (is (true? (wait #(= 2 ('n (peek @seen))))))
      ;; closing reports to the hub
      (remote-sync/close! c)
      (is (true? (wait #(empty? (remote-sync/clients srv))))))))
