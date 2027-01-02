(ns sg.flybot.lasagna.remote.sync.ws-test
  (:require [clojure.test :as t :refer [deftest is]]
            [sg.flybot.lasagna.remote.format :as format]
            [sg.flybot.lasagna.remote.sync :as remote-sync]
            [sg.flybot.lasagna.remote.sync.chunk :as chunk]
            [sg.flybot.lasagna.remote.sync.ws :as ws-own :refer
             [handler transport]]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.testing :refer [like?]]
            ring.websocket.protocols
            [sg.flybot.lasagna.remote.sync.transport :as transport]))

(defrecord FakeSocket [sent]
  ring.websocket.protocols/Socket
    (-open? [_] (not (keyword? (first @sent))))
    (-send [_ m]
      (swap! sent conj
        (if (instance? java.nio.ByteBuffer m)
          (#'ws-own/frame->data m)
          (str m))))
    (-ping [_ _])
    (-pong [_ _])
    (-close [_ code _] (reset! sent [::ws-own/closed code])))

(deftest counter-test
  ;; fake sockets: anything `ring.websocket/send` accepts
  (let [socket (fn socket [] (->FakeSocket (atom [])))
        srv (remote-sync/start {:registry (sync/registry)
                                :data (constantly {:s (apply str
                                                        (repeat 50 "y"))})})
        framing (chunk/chunked {:size 16 :byte-size 40 :max-size 200})
        h (handler srv {:framing framing})
        upgrade (fn upgrade
                  ([cid] (upgrade cid nil))
                  ([cid protocols]
                   {:headers
                      (cond-> {"connection" "Upgrade" "upgrade" "websocket"}
                        protocols (assoc "sec-websocket-protocol" protocols))
                    :query-string (str "client=" cid)}))
        listen-as (fn listen-as [cid & [protocols]]
                    (:ring.websocket/listener (h (upgrade cid protocols))))
        received (fn received [fmt sent]
                   (format/decode fmt
                                  (second
                                    (reduce (fn [[st _] f]
                                              (chunk/reassemble framing st f))
                                      [nil nil]
                                      sent))))
        tj (format/transit-json)]
    ;; not an upgrade, no client id, or no format in common: 400
    (is (= 400 (:status (h {:headers {}}))))
    (is (= 400 (:status (h (assoc (upgrade "a") :query-string "")))))
    (is (= 400 (:status (h (upgrade "a" "json, xml")))))
    ;; the subprotocol names the format: the first offered that the server has
    (is (= "edn"
           (:ring.websocket/protocol (h (upgrade "a"
                                                 "json, edn, transit+json")))))
    ;; offering none, the server's first, transit+json, with no subprotocol
    (is (false? (contains? (h (upgrade "a")) :ring.websocket/protocol)))
    ;; messages both ways go in frames, here in chunks of 16
    (let [s (socket)
          l (listen-as "t")]
      ((:on-open l) s)
      (run! #((:on-message l) s %)
            (chunk/frames
              framing
              1
              (format/encode tj {:type :subscribe :sub :x :pattern '{:s ?s}})))
      (is (like? #(> % 3) (count @(:sent s))))
      (is (like? {:type :snapshot :sub :x :result {'s string?}}
                 (received tj @(:sent s))))
      (is (= ["t"] (keys (remote-sync/clients srv))))
      ;; closing the socket reports the client closed
      ((:on-close l) s 1000 "")
      (is (= {} (remote-sync/clients srv)))
      ;; a binary format, in binary frames
      (let [mp (format/transit-msgpack)
            sb (socket)
            lb (listen-as "b" "transit+msgpack")]
        ((:on-open lb) sb)
        (run! #((:on-message lb) sb (java.nio.ByteBuffer/wrap %))
              (chunk/frames framing
                            1
                            (format/encode
                              mp
                              {:type :subscribe :sub :x :pattern '{:s ?s}})))
        (is (true? (every? bytes? @(:sent sb))))
        (is (like? {:type :snapshot :sub :x :result {'s string?}}
                   (received mp @(:sent sb))))
        ;; where a text frame closes the socket with 1003
        ((:on-message lb) sb "{}")
        (is (= [::ws-own/closed 1003] @(:sent sb)))
        ;; a message that does not decode gets an error
        (let [sx (socket)
              lx (listen-as "x")]
          ((:on-open lx) sx)
          ((:on-message lx) sx "[not transit")
          (is (like? {:type :error :error {:type :bad-message}}
                     (received tj @(:sent sx))))
          ;; a client message over the size limit closes the socket with 1009
          (let [s1 (socket)]
            ((:on-message (listen-as "z")) s1 (apply str (repeat 201 "x")))
            (is (= [::ws-own/closed 1009] @(:sent s1)))
            ;; a chunk out of order with 1002
            (let [s2 (socket)]
              ((:on-message (listen-as "z"))
                s2
                (second (chunk/frames framing 1 (apply str (repeat 40 "x")))))
              (is (= [::ws-own/closed 1002] @(:sent s2)))
              (is (= {:upgraded false :refused true}
                     (let [srv (remote-sync/start
                                 {:registry (sg.flybot.lasagna.sync/registry)
                                  :data (constantly {})})
                           r ((handler srv)
                               {:headers {"connection" "Upgrade"
                                          "upgrade" "websocket"
                                          "host" "app.example"
                                          "origin" "https://evil.example"}
                                :query-string "client=x"})]
                       {:upgraded (contains? r :ring.websocket/listener)
                        :refused (boolean (some-> (:status r)
                                                  (quot 100)
                                                  (= 4)))})))
              (is (false?
                    (let [srv (remote-sync/start
                                {:registry (sg.flybot.lasagna.sync/registry)
                                 :data (constantly {})})
                          r ((handler srv
                                      {:allowed-origins #{"https://a.example"}})
                              {:headers {"connection" "Upgrade"
                                         "upgrade" "websocket"
                                         "host" "app.example"
                                         "origin" "https://a.example.evil.test"}
                               :query-string "client=x"
                               :session/key "victim"})]
                      (contains? r :ring.websocket/listener))))
              (is (= {:upgraded false :refused true}
                     (let [srv (remote-sync/start
                                 {:registry (sg.flybot.lasagna.sync/registry)
                                  :data (constantly {})})
                           r ((handler srv)
                               {:headers {"connection" "Upgrade"
                                          "upgrade" "websocket"
                                          "host" "app.example"
                                          "origin" "null"}
                                :query-string "client=x"
                                :session/key "victim"})]
                       {:upgraded (contains? r :ring.websocket/listener)
                        :refused (boolean (some-> (:status r)
                                                  (quot 100)
                                                  (= 4)))}))))))))))

(t/deftest well-formed?-kept-1
  (t/is
    (=
      (let
        [srv (java.net.ServerSocket. 0
                                     1
                                     (java.net.InetAddress/getLoopbackAddress))
         peer
           (future
             (let [s (.accept srv)
                   in (java.io.BufferedReader. (java.io.InputStreamReader.
                                                 (.getInputStream s)
                                                 "ISO-8859-1"))
                   k (loop [k nil]
                       (let [l (.readLine in)]
                         (if (empty? l)
                           k
                           (recur (or (second (re-matches
                                                #"(?i)sec-websocket-key: *(.*)"
                                                l))
                                      k)))))
                   acc (.encodeToString
                         (java.util.Base64/getEncoder)
                         (.digest
                           (java.security.MessageDigest/getInstance "SHA-1")
                           (.getBytes
                             (str k "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))))]
               (doto (.getOutputStream s)
                 (.write
                   (.getBytes
                     (str
                       "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: "
                       acc
                       "\r\nSec-WebSocket-Protocol: edn\r\n\r\n")))
                 (.flush))
               s))
         ch (promise)
         attempt (fn [f]
                   (try (f)
                        :no-exception
                        (catch Throwable e
                          [(.getName (class e))
                           (some-> (.getCause e)
                                   class
                                   str)])))]
        (try (with-redefs [format/token (constantly "edn")
                           format/by-token (fn [fs _] (first fs))
                           format/binary? (constantly false)
                           format/encode (fn [_ m] (pr-str m))]
               (transport/open!
                 (transport (str "ws://127.0.0.1:" (.getLocalPort srv) "/sync"))
                 "c"
                 [:edn]
                 {:on-open #(deliver ch %)
                  :on-message identity
                  :on-close (fn [] nil)})
               (let [c (deref ch 5000 nil)
                     before (attempt #(transport/send! c {:edit 1}))]
                 (transport/close! c "bye")
                 {:send-while-open before
                  :send-after-close-before-peer-answers
                    (attempt #(transport/send! c {:edit 2}))}))
             (finally (.close srv)
                      (when-let [s (deref peer 1000 nil)]
                        (.close ^java.net.Socket s)))))
      {:send-while-open :no-exception
       :send-after-close-before-peer-answers :no-exception})))

(t/deftest transport-kept-1
  (t/is
    (=
      (let
        [ss (java.net.ServerSocket. 0)
         conns (atom [])
         until (fn [ms f]
                 (loop [i 0]
                   (or
                     (f)
                     (when (< (* 20 i) ms) (Thread/sleep 20) (recur (inc i))))))
         serve
           (fn [^java.net.Socket s]
             (let [in (java.io.DataInputStream. (.getInputStream s))
                   out (.getOutputStream s)
                   k (some
                       #(second (re-matches #"(?i)sec-websocket-key: (.*)" %))
                       (doall (take-while seq (repeatedly #(.readLine in)))))]
               (.write
                 out
                 (.getBytes
                   (str
                     "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: "
                     (.encodeToString
                       (java.util.Base64/getEncoder)
                       (.digest
                         (java.security.MessageDigest/getInstance "SHA-1")
                         (.getBytes
                           (str k "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))))
                     "\r\n\r\n")))
               (.flush out)))
         _ (doto (Thread. (fn []
                            (try (while true
                                   (let [s (.accept ss)]
                                     (swap! conns conj s)
                                     (serve s)))
                                 (catch java.io.IOException _ nil))))
             (.setDaemon true)
             (.start))
         url (str "ws://localhost:" (.getLocalPort ss) "/")
         c (remote-sync/connect (transport url) {:retry-ms [100 100]})
         was (boolean (until 2000 #(remote-sync/open? c)))]
        (remote-sync/close! c)
        (Thread/sleep 5500)
        (let [r {:open-before was
                 :sockets-the-server-got (count @conns)
                 :open-after (boolean (remote-sync/open? c))}]
          (run! #(.close ^java.net.Socket %) @conns)
          (.close ss)
          r))
      {:open-before true :sockets-the-server-got 1 :open-after false})))

(t/deftest transport-kept-2
  (t/is
    (=
      (let
        [ss (java.net.ServerSocket. 0)
         conns (atom [])
         until (fn [ms f]
                 (loop [i 0]
                   (or
                     (f)
                     (when (< (* 20 i) ms) (Thread/sleep 20) (recur (inc i))))))
         serve
           (fn [^java.net.Socket s]
             (let [in (java.io.DataInputStream. (.getInputStream s))
                   out (.getOutputStream s)
                   k (some
                       #(second (re-matches #"(?i)sec-websocket-key: (.*)" %))
                       (doall (take-while seq (repeatedly #(.readLine in)))))]
               (.write
                 out
                 (.getBytes
                   (str
                     "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: "
                     (.encodeToString
                       (java.util.Base64/getEncoder)
                       (.digest
                         (java.security.MessageDigest/getInstance "SHA-1")
                         (.getBytes
                           (str k "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))))
                     "\r\n\r\n")))
               (.flush out)))
         _ (doto (Thread. (fn []
                            (try (while true
                                   (let [s (.accept ss)]
                                     (swap! conns conj s)
                                     (serve s)))
                                 (catch java.io.IOException _ nil))))
             (.setDaemon true)
             (.start))
         url (str "ws://localhost:" (.getLocalPort ss) "/")
         c (remote-sync/connect (transport url) {:retry-ms [100 100]})
         was (boolean (until 2000 #(remote-sync/open? c)))]
        (remote-sync/reconnect! c)
        (Thread/sleep 5500)
        (let [r {:open-before was
                 :sockets-the-server-got (count @conns)
                 :open-after (boolean (remote-sync/open? c))}]
          (remote-sync/close! c)
          (run! #(.close ^java.net.Socket %) @conns)
          (.close ss)
          r))
      {:open-before true :sockets-the-server-got 2 :open-after true})))

(t/deftest transport-kept-3
  (t/is
    (=
      (let
        [ss (java.net.ServerSocket. 0)
         conns (atom [])
         serve
           (fn [^java.net.Socket s]
             (let [in (java.io.DataInputStream. (.getInputStream s))
                   out (.getOutputStream s)
                   k (some
                       #(second (re-matches #"(?i)sec-websocket-key: (.*)" %))
                       (doall (take-while seq (repeatedly #(.readLine in)))))]
               (.write
                 out
                 (.getBytes
                   (str
                     "HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: "
                     (.encodeToString
                       (java.util.Base64/getEncoder)
                       (.digest
                         (java.security.MessageDigest/getInstance "SHA-1")
                         (.getBytes
                           (str k "258EAFA5-E914-47DA-95CA-C5AB0DC85B11"))))
                     "\r\n\r\n")))
               (.flush out)))
         _ (doto (Thread. (fn []
                            (try (while true
                                   (let [s (.accept ss)]
                                     (swap! conns conj s)
                                     (serve s)))
                                 (catch java.io.IOException _ nil))))
             (.setDaemon true)
             (.start))
         url (str "ws://localhost:" (.getLocalPort ss) "/")
         fs (let [p (promise)]
              (remote-sync/connect (reify
                                     transport/Transport
                                       (open! [_ _ f _] (deliver p f) nil))
                                   {:retry-ms [100 100]})
              (deref p 2000 nil))
         ch (promise)
         closes (atom 0)
         _ (transport/open! (transport url)
                            "c1"
                            fs
                            {:on-open (fn [& a] (deliver ch (first a)))
                             :on-message (fn [& _] nil)
                             :on-close (fn [& _] (swap! closes inc))})
         c (deref ch 2000 nil)]
        (transport/close! c "done")
        (Thread/sleep 5500)
        (let [r {:opened (some? c) :times-told-closed @closes}]
          (run! #(.close ^java.net.Socket %) @conns)
          (.close ss)
          r))
      {:opened true :times-told-closed 1})))
