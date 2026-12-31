(ns sg.flybot.flybot-site.server.system.auth-test
  (:require [clojure.test :refer [deftest is]]
            [flybot.oie.core :as oie]
            [flybot.oie.session :as oie-session]
            [sg.flybot.flybot-site.server.system.auth :as auth :refer
             [make-login-fn make-oauth2-profiles wrap-authenticate
              wrap-logout-route wrap-oauth2]]
            [sg.flybot.flybot-site.server.system.db :as db]))

(deftest initialize-roles!-test
  (let [conn (db/create-conn!)]
    ;; Create a regular user (not in owner-emails)
    (db/create-user!
      conn
      #:user{:id "user-1" :email "user@example.com" :name "User" :picture ""})
    ;; First login grants :member role
    (is (= #{:member}
           (#'auth/initialize-roles! conn "user-1" "user@example.com" #{})))
    (is (= #{:member} (db/get-user-roles conn "user-1")))
    ;; Subsequent logins return existing roles
    (is (= #{:member}
           (#'auth/initialize-roles! conn "user-1" "user@example.com" #{})))
    ;; Create an owner user
    (db/create-user! conn
                     #:user{:id "owner-1"
                            :email "owner@example.com"
                            :name "Owner"
                            :picture ""})
    ;; First login as owner grants all roles
    (is (= #{:member :admin :owner}
           (#'auth/initialize-roles!
            conn
            "owner-1"
            "owner@example.com"
            #{"owner@example.com"})))
    (is (= #{:member :admin :owner} (db/get-user-roles conn "owner-1")))
    ;; Subsequent logins return existing roles
    (is (= #{:member :admin :owner}
           (#'auth/initialize-roles!
            conn
            "owner-1"
            "owner@example.com"
            #{"owner@example.com"})))
    (db/release-conn! conn)))

(deftest make-login-fn-test
  (let [conn2 (db/create-conn!)]
    ;; login-fn rejects disallowed email
    (is
      (nil?
        (let [login (make-login-fn {:allowed-email-pattern #".*@allowed\.com"
                                    :owner-emails #{}
                                    :conn conn2})]
          (login
            {:sub "u1" :email "user@rejected.com" :name "User" :picture ""}))))
    ;; login-fn accepts allowed email and returns identity
    (is (= ["u2" "user@allowed.com" #{:member}]
           (let [login (make-login-fn {:allowed-email-pattern #".*@allowed\.com"
                                       :owner-emails #{}
                                       :conn conn2})
                 ident (login {:sub "u2"
                               :email "user@allowed.com"
                               :name "User"
                               :picture "/pic.png"})]
             [(:user-id ident) (:user-email ident) (:roles ident)])))
    ;; login-fn grants owner roles
    (is (= #{:member :admin :owner}
           (let [login (make-login-fn {:allowed-email-pattern #".*@allowed\.com"
                                       :owner-emails #{"boss@allowed.com"}
                                       :conn conn2})
                 ident (login {:sub "u3"
                               :email "boss@allowed.com"
                               :name "Boss"
                               :picture ""})]
             (:roles ident))))
    ;; login-fn works without conn (no DB)
    (is (= ["u4" #{:member}]
           (let [login (make-login-fn {:allowed-email-pattern #".*"
                                       :owner-emails #{}
                                       :conn nil})
                 ident
                   (login
                     {:sub "u4" :email "any@any.com" :name "Any" :picture ""})]
             [(:user-id ident) (:roles ident)])))
    (db/release-conn! conn2)))

(deftest make-oauth2-profiles-test
  ;; make-oauth2-profiles builds profile with all required keys
  (is (= [true "/oauth2/google" "http://localhost:8080/oauth2/google/callback"
          "/oauth2/google/success" "/" true true]
         (let [profiles (make-oauth2-profiles {:client-id "id"
                                               :client-secret "secret"
                                               :base-url
                                                 "http://localhost:8080"}
                                              (fn [_] {:user-id "1"}))]
           [(some? (:google profiles)) (:launch-uri (:google profiles))
            (:redirect-uri (:google profiles)) (:landing-uri (:google profiles))
            (:success-redirect-uri (:google profiles))
            (fn? (:fetch-profile-fn (:google profiles)))
            (fn? (:login-fn (:google profiles)))]))))

(deftest wrap-authenticate-test
  ;; wrap-authenticate always succeeds (anonymous fallback)
  (is (= {}
         (let [handler (wrap-authenticate (fn [req]
                                            {:identity (oie/get-identity req)}))
               resp (handler {:session {}})]
           (:identity resp))))
  ;; wrap-authenticate returns real identity for logged-in user
  (is (= {:user-id "u1" :roles #{:member}}
         (let [handler (wrap-authenticate (fn [req]
                                            {:identity (oie/get-identity req)}))
               ident {:user-id "u1" :roles #{:member}}
               resp (handler {:session {::oie-session/user ident}})]
           (:identity resp)))))

(deftest wrap-oauth2-test
  ;; wrap-oauth2 passes through when profiles is nil
  (is (= "/test"
         (let [handler (wrap-oauth2 identity nil)
               result (handler {:uri "/test"})]
           (:uri result)))))

(deftest wrap-logout-route-test
  ;; wrap-logout-route returns 405 for GET (CSRF protection)
  (is (= [405 "POST"]
         (let [handler (wrap-logout-route (fn [_] {:status 200}) {})
               response (handler {:uri "/logout" :request-method :get})]
           [(:status response) (get-in response [:headers "Allow"])])))
  ;; wrap-logout-route clears session on POST
  (is (= [302 "/" nil]
         (let [handler (wrap-logout-route (fn [_] {:status 200}) {})
               response (handler {:uri "/logout"
                                  :request-method :post
                                  :session {::oie-session/user {:user-name
                                                                  "Test"}}})]
           [(:status response) (get-in response [:headers "Location"])
            (:session response)])))
  ;; wrap-logout-route with custom redirect-uri
  (is (= "/home"
         (let [handler (wrap-logout-route (fn [_] {:status 200})
                                          {:redirect-uri "/home"})
               response (handler {:uri "/logout" :request-method :post})]
           (get-in response [:headers "Location"]))))
  ;; wrap-logout-route passes through other requests
  (is (= 200
         (let [handler (wrap-logout-route (fn [_] {:status 200 :body "ok"}) {})
               response (handler {:uri "/api" :request-method :get})]
           (:status response)))))
