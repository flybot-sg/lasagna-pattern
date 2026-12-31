(ns sg.flybot.lasagna.remote.sync.sse-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [ring.core.protocols :as ring-protocols]
            [sg.flybot.lasagna.remote.format :as format]
            [sg.flybot.lasagna.remote.sync :as remote-sync]
            [sg.flybot.lasagna.remote.sync.chunk :as chunk]
            [sg.flybot.lasagna.remote.sync.sse :as sse :refer [handler]]
            [sg.flybot.lasagna.remote.sync.transport :as transport]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.testing :refer [like? thrown]]))

(def ^:private tj (format/transit-json))

(def ^:private out (java.io.ByteArrayOutputStream.))

(deftest text-formats-test
  (is (like? #:error{:data {:type :bad-event}}
             (thrown (fn [] (#'sse/event "a\rb")))))
  (let [feed (fn feed [lines]
               (second (reduce (fn [[st out] l]
                                 (let [[st d] (#'sse/read-line* st l 100)]
                                   [st (cond-> out d (conj d))]))
                         [nil []]
                         lines)))]
    (is (= [{:event "format" :data "edn"} {:event "message" :data "a\nb"}
            {:event "message" :data "c"}]
           (feed (butlast (str/split (str (#'sse/event "format" "edn")
                                          (#'sse/event "a\nb")
                                          ":\n\n"
                                          (#'sse/event "c"))
                                     #"\n"
                                     -1)))))
    (is (= ["x" " z"]
           (map :data (feed ["data:x" "id: 1" "" "event: y" "data:  z" ""]))))
    (is (= [] (feed ["" ""])))))

(deftest text-formats-test-2
  ;; repeated, or with a + not encoded
  (is (= ["edn" "xml" "transit+json"]
         (#'sse/offered-tokens
          {:query-string "client=a&format=edn&format=xml,transit%2Bjson"})))
  (is (= ["transit+json"]
         (#'sse/offered-tokens {:query-string "client=a&format=transit+json"})))
  (is (nil? (#'sse/offered-tokens {:query-string "client=a"}))))

(deftest text-formats-test-3
  (let [srv (remote-sync/start {:registry (sync/registry)
                                :data (constantly {:n 1})})
        h (handler srv {:heartbeat-ms 50})
        req (fn req [method & {:keys [q ct body]}]
              {:request-method method
               :query-string (str "client=a" q)
               :headers (cond-> {} ct (assoc "content-type" ct))
               :body (some-> body
                             .getBytes
                             java.io.ByteArrayInputStream.)})]
    ;; no client id, another method, a binary or unknown stream format
    (is (= 400 (:status (h (assoc (req :get) :query-string "")))))
    (is (= 405 (:status (h (req :put)))))
    (is (= 406 (:status (h (req :get :q "&format=transit%2Bmsgpack")))))
    (is (= 406 (:status (h (req :get :q "&format=xml,json")))))
    ;; an event stream, in the server's first text format
    (let [res (h (req :get :q "&format=xml,transit%2Bjson,edn"))]
      (is (= [200 "text/event-stream; charset=utf-8"]
             ((juxt :status #(get-in % [:headers "Content-Type"])) res)))
      (let [writing (future (ring-protocols/write-body-to-stream (:body res)
                                                                 res
                                                                 out))]
        (Thread/sleep 100)
        (is (= ["a"] (keys (remote-sync/clients srv))))
        ;; POSTs: the format in Content-Type; the reply on the stream
        (is (= 202
               (:status (h (req :post
                                :ct "application/transit+json"
                                :body (format/encode tj
                                                     {:type :subscribe
                                                      :sub :x
                                                      :pattern '{:n ?n}}))))))
        (is (= 415 (:status (h (req :post :ct "text/plain" :body "x")))))
        (is (= 413
               (:status ((handler srv {:max-size 3})
                          (req :post :ct "application/edn" :body "{:a 1}")))))
        (Thread/sleep 100)
        (let [events (keep #(second (re-matches #"data: (.*)" %))
                           (str/split-lines (str out)))]
          ;; first, the format it took
          (is (true? (str/starts-with?
                       (str out)
                       "event: format\ndata: transit+json\n\n")))
          (is (like? {:type :snapshot :sub :x :result {'n 1}}
                     (format/decode tj (second events))))
          ;; with heartbeats between them
          (is (true? (str/includes? (str out) ":\n\n")))
          ;; a client message that does not decode gets an error
          (is (= 202
                 (:status (h (req :post :ct "application/edn" :body "{:a")))))
          (Thread/sleep 100)
          (is (like? {:type :error :error {:type :bad-message}}
                     (-> (str/split-lines (str out))
                         (->> (keep #(second (re-matches #"data: (.*)" %))))
                         last
                         (->> (format/decode tj)))))
          ;; closing from the server ends the stream (and the sync arity's wait)
          (remote-sync/disconnect! srv "a")
          (is (nil? (deref writing 1000 ::sse/timeout)))
          (is (= {} (remote-sync/clients srv)))
          ;; a POST then: 409
          (is (= 409
                 (:status (h (req :post
                                  :ct "application/edn"
                                  :body "{:type :unsubscribe :sub :x}")))))
          (is
            (= {:error-sent true}
               (let [call (fn [s & xs] (apply (requiring-resolve s) xs))
                     hub (remote-sync/start
                           {:registry (call 'sg.flybot.lasagna.sync/registry)
                            :data (fn [_] {:n (keyword "a\rb")})})
                     until (fn [f]
                             (loop [i 200]
                               (or (f)
                                   (when (pos? i)
                                     (Thread/sleep 10)
                                     (recur (dec i))))))
                     h (handler hub {:heartbeat-ms 60000})
                     sink (java.io.ByteArrayOutputStream.)
                     res (h {:request-method :get
                             :query-string "client=a&format=edn"})]
                 (future
                   (ring-protocols/write-body-to-stream (:body res) res sink))
                 (until #(str/includes? (str sink) "data: edn"))
                 (transport/received!
                   hub
                   "a"
                   {:type :subscribe :sub :s :pattern '{:n ?n}})
                 (until #(str/includes? (str sink) ":error"))
                 (let [answer {:error-sent (str/includes? (str sink) ":error")}]
                   (remote-sync/disconnect! hub "a")
                   answer))))
          (is
            (= {:more-than-5-threads-waiting-on-one-stream false}
               (let [call (fn [s & xs] (apply (requiring-resolve s) xs))
                     n (atom 1)
                     hub (remote-sync/start
                           {:registry (call 'sg.flybot.lasagna.sync/registry)
                            :data (fn [_] {:n @n})})
                     until (fn [f]
                             (loop [i 200]
                               (or (f)
                                   (when (pos? i)
                                     (Thread/sleep 10)
                                     (recur (dec i))))))
                     h (handler hub {:heartbeat-ms 20})
                     stuck (atom false)
                     release (java.util.concurrent.CountDownLatch. 1)
                     out (proxy [java.io.OutputStream] []
                           (write
                             ([b] (when @stuck (.await release)))
                             ([b o l] (when @stuck (.await release)))))
                     res (h {:request-method :get
                             :query-string "client=a&format=edn"})
                     waiting (fn []
                               (count (filter (fn [^Thread t]
                                                (and (= "lasagna-sync-sse"
                                                        (.getName t))
                                                     (= Thread$State/BLOCKED
                                                        (.getState t))))
                                        (keys (Thread/getAllStackTraces)))))]
                 (future
                   (ring-protocols/write-body-to-stream (:body res) res out))
                 (until #(seq (remote-sync/clients hub)))
                 (Thread/sleep 100)
                 (reset! stuck true)
                 (Thread/sleep 1000)
                 (let [k (waiting)]
                   (.countDown release)
                   (remote-sync/disconnect! hub "a")
                   {:more-than-5-threads-waiting-on-one-stream (> k 5)}))))
          (is
            (= {:more-than-5-threads-added-by-one-stuck-stream false}
               (let [call (fn [s & xs] (apply (requiring-resolve s) xs))
                     hub (remote-sync/start
                           {:registry (call 'sg.flybot.lasagna.sync/registry)
                            :data (fn [_] {:n 1})})
                     until (fn [f]
                             (loop [i 200]
                               (or (f)
                                   (when (pos? i)
                                     (Thread/sleep 10)
                                     (recur (dec i))))))
                     h (handler hub {:heartbeat-ms 20})
                     stuck (atom false)
                     release (java.util.concurrent.CountDownLatch. 1)
                     out (proxy [java.io.OutputStream] []
                           (write
                             ([b] (when @stuck (.await release)))
                             ([b o l] (when @stuck (.await release)))))
                     res (h {:request-method :get
                             :query-string "client=a&format=edn"})
                     held (fn []
                            (count
                              (filter
                                (fn [st]
                                  (some
                                    (fn [^StackTraceElement e]
                                      (str/starts-with?
                                        (.getClassName e)
                                        "sg.flybot.lasagna.remote.sync.sse$"))
                                    st))
                                (vals (Thread/getAllStackTraces)))))]
                 (future
                   (ring-protocols/write-body-to-stream (:body res) res out))
                 (until #(seq (remote-sync/clients hub)))
                 (Thread/sleep 100)
                 (let [before (held)]
                   (reset! stuck true)
                   (Thread/sleep 1200)
                   (let [k (- (held) before)]
                     (.countDown release)
                     (remote-sync/disconnect! hub "a")
                     {:more-than-5-threads-added-by-one-stuck-stream (> k
                                                                        5)})))))
          (is
            (= {:told 1 :closed true}
               (let [n 100000
                     tj (format/transit-json)
                     ch (promise)
                     told (atom 0)
                     ended (promise)
                     gate (java.util.concurrent.CountDownLatch. 1)
                     out (proxy [java.io.OutputStream] []
                           (write ([b] nil) ([b o l] (.await gate)))
                           (close [] (deliver ended true)))]
                 (with-redefs [transport/opened! (fn [_ _ _ c]
                                                   (dotimes [i n]
                                                     (transport/send! c {:n i}))
                                                   (deliver ch c))
                               transport/closed! (fn [_ _ _] (swap! told inc))]
                   (let [res (#'sse/stream {} "a" {} tj 60000 true)]
                     (ring-protocols/write-body-to-stream (:body res) res out)
                     (let [closed (deref ended 2000 false)
                           k @told]
                       (.countDown gate)
                       (transport/close! @ch nil)
                       (deref ended 20000 nil)
                       {:told k :closed closed}))))))
          (is
            (= {:told true :request :returned}
               (let [n 100000
                     tj (format/transit-json)
                     ch (promise)
                     gone (promise)
                     gate (java.util.concurrent.CountDownLatch. 1)
                     out (proxy [java.io.OutputStream] []
                           (write ([b] nil) ([b o l] (.await gate)))
                           (close [] nil))]
                 (with-redefs [transport/opened! (fn [_ _ _ c] (deliver ch c))
                               transport/closed! (fn [_ _ _]
                                                   (deliver gone true))]
                   (let [res (#'sse/stream {} "a" {} tj 60000 false)
                         request (future (ring-protocols/write-body-to-stream
                                           (:body res)
                                           res
                                           out)
                                         :returned)]
                     (dotimes [i n] (transport/send! @ch {:n i}))
                     (let [told (deref gone 2000 false)
                           r (deref request 2000 :held)]
                       (.countDown gate)
                       (transport/close! @ch nil)
                       (deref request 20000 nil)
                       {:told told :request r}))))))
          (is
            (= {:cut-off false :all-written true}
               (let [n (+ 1000 chunk/default-max-size)
                     tj (format/transit-json)
                     ch (promise)
                     gone (promise)
                     ended (promise)
                     written (java.util.concurrent.atomic.AtomicLong.)
                     out (proxy [java.io.OutputStream] []
                           (write
                             ([b] nil)
                             ([b o l] (.addAndGet written (long l))))
                           (close [] (deliver ended true)))]
                 (with-redefs [transport/opened! (fn [_ _ _ c] (deliver ch c))
                               transport/closed! (fn [_ _ _]
                                                   (deliver gone true))]
                   (let [res (#'sse/stream {} "a" {} tj 60000 true)]
                     (ring-protocols/write-body-to-stream (:body res) res out)
                     (transport/send! @ch
                                      {:type :snapshot
                                       :text (apply str (repeat n "x"))})
                     (let [cut (realized? gone)]
                       (transport/close! @ch nil)
                       (deref ended 20000 nil)
                       {:cut-off cut
                        :all-written (< n (.get written))})))))))))))
