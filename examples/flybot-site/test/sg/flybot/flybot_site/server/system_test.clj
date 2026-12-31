(ns sg.flybot.flybot-site.server.system-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [flybot.oie.core :as oie]
            [sg.flybot.flybot-site.server.system :as system]
            [sg.flybot.flybot-site.server.system.s3 :as s3]
            [sg.flybot.lasagna.testing :refer [like?]]))

(deftest wrap-cors-test
  (is (= {"Access-Control-Allow-Origin" "https://pattern.flybot.sg"
          "Vary" "Origin"}
         (let [cors (#'system/wrap-cors
                     (fn [_] {:status 200})
                     #{"https://pattern.flybot.sg"})
               response (cors {:request-method :post
                               :headers {"origin"
                                           "https://pattern.flybot.sg"}})]
           (select-keys (:headers response)
                        ["Access-Control-Allow-Origin" "Vary"]))))
  (is (= [nil nil]
         (let [cors (#'system/wrap-cors
                     (fn [_] {:status 200})
                     #{"https://pattern.flybot.sg"})]
           [(:headers (cors {:request-method :post
                             :headers {"origin" "https://evil.test"}}))
            (:headers (cors {:request-method :post}))])))
  (is (= [204 "GET, POST, OPTIONS"]
         (let [cors (#'system/wrap-cors
                     (fn [_] (throw (ex-info "called" {})))
                     #{"https://pattern.flybot.sg"})
               response (cors {:request-method :options
                               :headers {"origin"
                                           "https://pattern.flybot.sg"}})]
           [(:status response)
            (get-in response [:headers "Access-Control-Allow-Methods"])]))))

(deftest wrap-security-headers-test
  (is
    (=
      "base-uri 'self'; connect-src 'self'; default-src 'self'; font-src 'self' https://fonts.gstatic.com; form-action 'self'; frame-ancestors 'none'; img-src 'self' data: https:; object-src 'none'; script-src 'self'; style-src 'self' 'unsafe-inline' https://fonts.googleapis.com https://uicdn.toast.com"
      (get @#'system/prod-security-headers "Content-Security-Policy")))
  (is
    (=
      "base-uri 'self'; connect-src 'self' ws://localhost:*; default-src 'self'; font-src 'self' https://fonts.gstatic.com; form-action 'self'; frame-ancestors 'none'; img-src 'self' data: https:; object-src 'none'; script-src 'self' 'unsafe-eval'; style-src 'self' 'unsafe-inline' https://fonts.googleapis.com https://uicdn.toast.com"
      (get @#'system/dev-security-headers "Content-Security-Policy")))
  (is (= {"X-Frame-Options" "DENY" "X-Content-Type-Options" "nosniff"}
         (let [app (#'system/wrap-security-headers
                    (fn [_]
                      {:status 200 :headers {"X-Frame-Options" "SAMEORIGIN"}})
                    {"X-Frame-Options" "DENY"
                     "X-Content-Type-Options" "nosniff"})]
           (:headers (app {}))))))

(deftest wrap-upload-route-test
  (let [;; The status of an upload of `content` by a user with `roles`.
        upload-as
          (fn upload-as [roles part content]
            (let [body (str "--b\r\nContent-Disposition: form-data; name=\""
                            part
                            "\"; filename=\"a.js\"\r\n\r\n"
                            content
                            "\r\n--b--\r\n")
                  app (#'system/wrap-upload-route
                       (constantly {:status :other})
                       (s3/make-upload-handler {:type :local
                                                :dir "/tmp/test-uploads"}))]
              (app {:request-method :post
                    :uri "/api/upload"
                    ::oie/identity {:roles roles}
                    :headers {"content-type" "multipart/form-data; boundary=b"}
                    :body (io/input-stream (.getBytes body "ISO-8859-1"))})))]
    ;; a member gives an image, and the server names it
    (is (like? {:status 200 :body #"\{\"url\":\"/uploads/[-0-9a-f]+\.gif\"\}"}
               (upload-as #{:member} "image" "GIF89a")))
    ;; a guest, no image, another type and a file that is too large
    (is (= [403 400 415 413]
           (map :status
             [(upload-as nil "image" "GIF89a")
              (upload-as #{:member} "other" "GIF89a")
              (upload-as #{:member} "image" "alert(1)")
              (upload-as #{:member}
                         "image"
                         (apply str
                           "GIF89a"
                           (repeat @#'system/max-upload-bytes "a")))])))
    (is (= [:other]
           (map :status
             [((#'system/wrap-upload-route (constantly {:status :other}) nil)
                {:request-method :get :uri "/api/upload"})])))))
