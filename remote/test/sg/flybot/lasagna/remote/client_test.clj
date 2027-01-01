(ns sg.flybot.lasagna.remote.client-test
  (:require [clojure.test :as t :refer [deftest is]]
            [sg.flybot.lasagna.remote.client :refer [connect url schema]]))

(deftest url-test
  (is (= "http://localhost/api" (url (connect "http://localhost/api")))))

(t/deftest schema-kept-1
  (t/is
    (= (let [run (fn [status ctype ^bytes b f]
                   (let [^com.sun.net.httpserver.HttpServer s
                           (com.sun.net.httpserver.HttpServer/create
                             (java.net.InetSocketAddress. "127.0.0.1" 0)
                             0)]
                     (.createContext
                       s
                       "/"
                       (reify
                         com.sun.net.httpserver.HttpHandler
                           (handle [_ x]
                             (.readAllBytes (.getRequestBody x))
                             (.set (.getResponseHeaders x) "Content-Type" ctype)
                             (.sendResponseHeaders
                               x
                               (int status)
                               (long (if (zero? (alength b)) -1 (alength b))))
                             (if (zero? (alength b))
                               (.close x)
                               (with-open [o (.getResponseBody x)]
                                 (.write o b))))))
                     (.start s)
                     (try {:answer (f (str "http://127.0.0.1:"
                                           (.getPort (.getAddress s))
                                           "/api"))}
                          (catch Throwable e
                            {:thrown (.getName (class e))
                             :status (:status (ex-data e))})
                          (finally (.stop s 0)))))]
         (run 307 "text/plain" (byte-array 0) (fn [u] (schema (connect u)))))
       {:thrown "clojure.lang.ExceptionInfo" :status 307})))

(t/deftest schema-kept-2
  (t/is
    (= (let [run (fn [status ctype ^bytes b f]
                   (let [^com.sun.net.httpserver.HttpServer s
                           (com.sun.net.httpserver.HttpServer/create
                             (java.net.InetSocketAddress. "127.0.0.1" 0)
                             0)]
                     (.createContext
                       s
                       "/"
                       (reify
                         com.sun.net.httpserver.HttpHandler
                           (handle [_ x]
                             (.readAllBytes (.getRequestBody x))
                             (.set (.getResponseHeaders x) "Content-Type" ctype)
                             (.sendResponseHeaders
                               x
                               (int status)
                               (long (if (zero? (alength b)) -1 (alength b))))
                             (if (zero? (alength b))
                               (.close x)
                               (with-open [o (.getResponseBody x)]
                                 (.write o b))))))
                     (.start s)
                     (try {:answer (f (str "http://127.0.0.1:"
                                           (.getPort (.getAddress s))
                                           "/api"))}
                          (catch Throwable e
                            {:thrown (.getName (class e))
                             :status (:status (ex-data e))})
                          (finally (.stop s 0)))))]
         (run 302
              "text/html"
              (.getBytes "<html>Found</html>" "UTF-8")
              (fn [u] ((connect u) '{:a ?a}))))
       {:thrown "clojure.lang.ExceptionInfo" :status 302})))

(t/deftest schema-kept-3
  (t/is
    (= (let [run (fn [status ctype ^bytes b f]
                   (let [^com.sun.net.httpserver.HttpServer s
                           (com.sun.net.httpserver.HttpServer/create
                             (java.net.InetSocketAddress. "127.0.0.1" 0)
                             0)]
                     (.createContext
                       s
                       "/"
                       (reify
                         com.sun.net.httpserver.HttpHandler
                           (handle [_ x]
                             (.readAllBytes (.getRequestBody x))
                             (.set (.getResponseHeaders x) "Content-Type" ctype)
                             (.sendResponseHeaders
                               x
                               (int status)
                               (long (if (zero? (alength b)) -1 (alength b))))
                             (if (zero? (alength b))
                               (.close x)
                               (with-open [o (.getResponseBody x)]
                                 (.write o b))))))
                     (.start s)
                     (try {:answer (f (str "http://127.0.0.1:"
                                           (.getPort (.getAddress s))
                                           "/api"))}
                          (catch Throwable e
                            {:thrown (.getName (class e))
                             :status (:status (ex-data e))})
                          (finally (.stop s 0)))))]
         (run 503
              "text/plain"
              (byte-array 0)
              (fn [u] ((connect u {:format :transit-msgpack}) '{:a ?a}))))
       {:thrown "clojure.lang.ExceptionInfo" :status 503})))
