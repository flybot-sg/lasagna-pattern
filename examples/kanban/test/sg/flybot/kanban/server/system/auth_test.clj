(ns sg.flybot.kanban.server.system.auth-test
  (:require [clojure.test :refer [deftest is]]
            [flybot.oie.core :as oie]
            [flybot.oie.session :as oie-session]
            [sg.flybot.kanban.server.system.auth :refer
             [make-login-fn wrap-authenticate wrap-logout-route]]
            [sg.flybot.kanban.server.system.db :as db]))

(deftest make-login-fn-test
  (let [conn (db/create-conn! {:store {:backend :mem :id "auth-test"}
                               :schema-flexibility :write
                               :keep-history? true})
        login (make-login-fn {:allowed-email-pattern #".*@x\.test"
                              :owner-emails #{"boss@x.test"}
                              :conn conn})]
    (is (nil? (login {:sub "1" :email "a@y.test" :name "A"})))
    (is (= #{:member} (:roles (login {:sub "2" :email "a@x.test" :name "A"}))))
    (is (= #{:member :admin :owner}
           (:roles (login {:sub "3" :email "boss@x.test" :name "B"}))))
    (is (= "A" (:user/name (db/get-user @conn "2"))))
    (db/release-conn! conn {:store {:backend :mem :id "auth-test"}})))

(deftest wrap-authenticate-test
  (is (= {} ((wrap-authenticate oie/get-identity) {:session {}})))
  (is (= {:user-id "2"}
         ((wrap-authenticate oie/get-identity)
           {:session {oie-session/session-key {:user-id "2"}}}))))

(deftest wrap-logout-route-test
  ;; logout: POST only, and the user is told about
  (let [out (atom [])
        app (wrap-logout-route (fn [_] {:status 200}) #(swap! out conj %))]
    (is (= 405
           (:status (app {:uri "/logout"
                          :request-method :get
                          :session {oie-session/session-key {:user-id "2"}}}))))
    (is (= 302
           (:status (app {:uri "/logout"
                          :request-method :post
                          :session {oie-session/session-key {:user-id "2"}}}))))
    (is (= ["2"] @out))))
