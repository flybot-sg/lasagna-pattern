(ns sg.flybot.lasagna.remote.sync.sse
  "The Server-Sent Events transport for `remote.sync`: the server pushes
   on an event stream (a `GET`), the client sends each message in a
   `POST` to the same URL. Plain HTTP, so it goes where WebSockets do not,
   e.g. through proxies that only pass HTTP.

   Server (CLJ): a Ring handler, `wrap-sync` or `handler`, on any adapter
   that streams a `StreamableResponseBody` (Jetty does). With the sync
   arity, each event stream holds a request thread until it closes; with
   the async one (e.g. Jetty's `:async? true`), none.

   Client (CLJ and CLJS): `transport`, for `remote.sync/connect`: the JDK's
   `HttpClient` on the JVM, `fetch` in browsers and Node 18+ (not
   `EventSource`, which cannot send headers).

   The format is negotiated: events are text, so the client offers its text
   formats in the stream's `format` query parameter, as `remote.format`
   tokens preferred first (`transit+json,edn`); the server takes the first
   it has, answering 406 when it has none, and names it in the stream's
   first event, `event: format`. Each POST names its format with
   `Content-Type`, Ring style, answered with 415 for one the server does
   not have.

   An event cannot carry a carriage return. The formats escape them in
   strings, but EDN prints keywords and symbols as they are: one with a
   carriage return in its name cannot be pushed in EDN over SSE, and the
   subscription gets an `:encode` error instead. Prefer transit+json.

   A POST is answered 202 once the server has the message, or 409 when the
   client's event stream is not open (the client then reconnects). With
   several server processes, a client's POSTs must reach the process that
   holds its event stream, e.g. through sticky sessions."
  (:require [clojure.string :as str]
            [sg.flybot.lasagna.remote.format :as format]
            [sg.flybot.lasagna.remote.sync.chunk :as chunk]
            [sg.flybot.lasagna.remote.sync.transport :as transport]
            #?@(:clj [[sg.flybot.lasagna.remote.sync :as remote-sync]
                      [ring.core.protocols :as ring-protocols]
                      [ring.util.codec :as ring-codec]]))
  #?(:clj (:import
            [java.io ByteArrayOutputStream IOException InputStream OutputStream]
            [java.nio ByteBuffer]
            [java.net URI URLEncoder]
            [java.net.http HttpClient HttpClient$Version HttpRequest
             HttpRequest$BodyPublishers HttpResponse$BodyHandler
             HttpResponse$BodySubscribers HttpResponse$BodyHandlers]
            [java.util.concurrent CountDownLatch Executors ExecutorService
             RejectedExecutionException ScheduledExecutorService ThreadFactory
             TimeUnit Flow$Subscriber Flow$Subscription]
            [java.util.function BiConsumer])))

(def ^:private default-heartbeat-ms
  "How often the server writes a comment on an idle stream, so that a gone
   client is noticed and proxies keep the stream open."
  15000)

;;=============================================================================
;; Events
;;=============================================================================

(defn- event
  "`text` as one event, named `ev` when given: a `data:` line per line of
   it. Throws for a text with a carriage return, which an event cannot
   carry; the text formats escape them."
  ([text] (event nil text))
  ([ev text]
   (when (str/includes? text "\r")
     (throw (ex-info "An event cannot carry a carriage return" {:type :bad-event})))
   (str (when ev (str "event: " ev "\n"))
        (apply str (map #(str "data: " % "\n") (str/split text #"\n" -1)))
        "\n")))

(defn- read-line*
  "Feed one line of an event stream, without its end of line. Returns
   `[state ev]`: `ev` is the event the line ends, `{:event name :data
   text}` (`name` is \"message\" when the event has none), or nil. `state`
   starts nil. An event with over `max-size` characters gives
   `[nil ::chunk/too-large]`."
  [state line max-size]
  (cond
    (= "" line)
    [nil (when (seq (:data state))
           {:event (:event state "message") :data (str/join "\n" (:data state))})]

    (str/starts-with? line ":")
    [state nil]

    :else
    (let [i     (str/index-of line ":")
          field (if i (subs line 0 i) line)
          value (if i (subs line (inc i)) "")
          value (if (str/starts-with? value " ") (subs value 1) value)]
      (case field
        "data"  (let [size (+ (:size state 0) (count value))]
                  (if (> size max-size)
                    [nil ::chunk/too-large]
                    [(-> state (update :data (fnil conj []) value) (assoc :size size)) nil]))
        "event" [(assoc state :event value) nil]
        [state nil]))))

#?(:clj
     (def ^:private close-grace-ms
       "How long a stream that is closed with messages left to write may go
   without any part of one written, until it is cut off: a slow client gets
   them all, and one that does not read does not hold its request forever."
       30000))

#?(:clj
     (def ^:private max-owed-messages
       "How many events a stream may owe its client, sent and not written yet:
   with one more, the client is cut off."
       1024))

#?(:clj
     (def ^:private max-owed-size
       "The size, in characters, of what a stream owes its client from which it
   is sent no more: with one more event, the client is cut off. An event
   larger than this still goes to a client that is not that far behind."
       chunk/default-max-size))

#?(:clj
     (defn- owe
       "What a stream owes its client, `{:messages count :size characters}`,
      once an event of `n` characters is sent too. When it owes
      `max-owed-messages` or `max-owed-size` already, the event is not added
      and the client is `:too-far?` behind, for good."
       {:examples {[{:messages 0 :size 0} 10] {:messages 1 :size 10}
                   [{:messages 1023 :size 5000} 10] {:messages 1024 :size 5010}
                   [{:messages 1024 :size 5010} 10]
                     {:messages 1024 :size 5010 :too-far? true}
                   [{:messages 1 :size 30} 20000000] {:messages 2
                                                      :size 20000030}
                   [{:messages 2 :size 16777215} 1] {:messages 3 :size 16777216}
                   [{:messages 3 :size 16777216} 1]
                     {:messages 3 :size 16777216 :too-far? true}
                   [{:messages 0 :size 0 :too-far? true} 10]
                     {:messages 0 :size 0 :too-far? true}}}
       [{:keys [messages size too-far?] :as owed} n]
       (if (or too-far? (<= max-owed-messages messages) (<= max-owed-size size))
         (assoc owed :too-far? true)
         (assoc owed
           :messages (inc messages)
           :size (+ size n)))))

#?(:clj
     (defn- pay
       "What a stream owes its client (see `owe`) once an event of `n`
      characters is written. One that is too far behind stays so."
       {:examples {[{:messages 2 :size 30} 10] {:messages 1 :size 20}
                   [{:messages 1 :size 10} 10] {:messages 0 :size 0}
                   [{:messages 1024 :size 5010 :too-far? true} 10]
                     {:messages 1023 :size 5000 :too-far? true}}}
       [owed n]
       (-> owed
           (update :messages dec)
           (update :size - n))))

(defn- text-formats [fs] (remove format/binary? fs))

^:rct/test
(comment
  (event "{:a 1}") ;=> "data: {:a 1}\n\n"
  (event "a\nb") ;=> "data: a\ndata: b\n\n"
  (event "format" "edn") ;=> "event: format\ndata: edn\n\n"
  (event "a\rb") ;throws=>> #:error{:data {:type :bad-event}}

  (defn feed [lines]
    (second (reduce (fn [[st out] l]
                      (let [[st d] (read-line* st l 100)]
                        [st (cond-> out d (conj d))]))
                    [nil []] lines)))
  (feed (butlast (str/split (str (event "format" "edn") (event "a\nb") ":\n\n" (event "c")) #"\n" -1)))
  ;=> [{:event "format" :data "edn"} {:event "message" :data "a\nb"} {:event "message" :data "c"}]
  (map :data (feed ["data:x" "id: 1" "" "event: y" "data:  z" ""])) ;=> ["x" " z"]
  (feed ["" ""]) ;=> []
  (read-line* nil (apply str "data: " (repeat 101 "x")) 100) ;=> [nil ::chunk/too-large]
  )

;;=============================================================================
;; Server (CLJ)
;;=============================================================================

#?(:clj
   (def ^:private daemons
     (reify ThreadFactory
       (newThread [_ r]
         (doto (Thread. r "lasagna-sync-sse") (.setDaemon true))))))

#?(:clj
   (defonce ^:private scheduler
     (delay (Executors/newSingleThreadScheduledExecutor daemons))))

#?(:clj (defonce ^:private writers
          ;; streams are written here, by one thread at most for each (see
          ;; `stream`): a slow one holds up neither its senders nor the others
          (delay (Executors/newCachedThreadPool daemons))))

#?(:clj
   (defn- query-param
     "Query parameter `k`: a string, or a vector when it is repeated."
     [request k]
     (some-> (:query-string request) ring-codec/form-decode (as-> p (when (map? p) (get p k))))))

#?(:clj
   (defn- offered-tokens
     "The format tokens a stream's `format` parameter offers, in order: it
      may be repeated, and lists them with commas. A `+` sent unencoded
      (`?format=transit+json`) arrives as a space, read back as `+`."
     [request]
     (when-let [v (query-param request "format")]
       (->> (if (string? v) [v] v)
            (mapcat #(str/split % #","))
            (map #(str/replace (str/trim %) " " "+"))
            (remove str/blank?)))))

^:rct/test
(comment
  ;; repeated, or with a + not encoded
  (offered-tokens {:query-string "client=a&format=edn&format=xml,transit%2Bjson"}) ;=> ["edn" "xml" "transit+json"]
  (offered-tokens {:query-string "client=a&format=transit+json"}) ;=> ["transit+json"]
  (offered-tokens {:query-string "client=a"}) ;=> nil
  )

#?(:clj
   (defn- text-response [status body]
     {:status status :headers {"Content-Type" "text/plain"} :body body}))

#?(:clj
     (defn- stream
       "The event stream of client `cid`, in `fmt`: a channel reported to
      `hub` while it is open.

      Sending never waits for the client to read: events are queued, and
      written in the order they were sent by one thread of `writers`, which
      the stream holds only while it has some to write. A client that does
      not read delays no other, and gets all of them once it reads again,
      unless it falls too far behind. What it is owed, pushes and replies
      alike, is bounded: when it is sent one more event while it is owed
      `max-owed-messages` or `max-owed-size` already, it is cut off. The hub
      is told at once, what was owed is dropped and the stream is closed; the
      client's POSTs are answered 409 until it connects again, and it
      subscribes again for a fresh snapshot. A heartbeat is left out while
      events are waiting or being written.
      Closing the channel does not wait either: the stream ends at once when
      all that was sent is written, and otherwise after writing it, however
      long that takes in all, unless nothing of it gets written for
      `close-grace-ms`."
       [hub cid request fmt heartbeat-ms async?]
       {:status 200
        :headers {"Content-Type" "text/event-stream; charset=utf-8"
                  "Cache-Control" "no-cache"
                  "X-Accel-Buffering" "no"}
        :body
          (reify
            ring-protocols/StreamableResponseBody
              (write-body-to-stream [_ _ out]
                (let [^OutputStream out out
                      left (atom false) ; takes no more messages
                      ended (atom false) ; `out` is closed
                      done (CountDownLatch. 1)
                      beat (atom nil)
                      ch (volatile! nil)
                      ;; fns to run in order, and how many are not done yet
                      queue (java.util.concurrent.ConcurrentLinkedQueue.)
                      pending (atom 0)
                      ;; events not written yet, but for heartbeats: see `owe`
                      owed (atom {:messages 0 :size 0})
                      progress (atom 0) ; grows as parts of events are written
                      leave! (fn []
                               (when (compare-and-set! left false true)
                                 (some-> ^java.util.concurrent.Future @beat
                                         (.cancel false))
                                 (transport/closed! hub cid @ch)))
                      end! (fn []
                             (when (compare-and-set! ended false true)
                               ;; recovered here: the stream may be broken already
                               (try (.close out) (catch IOException _ nil))
                               (.countDown done)
                               (leave!)))
                      drain! (fn []
                               ;; recovered here: a client gone as we write
                               ;; ends its stream, and nothing else
                               (try
                                 ;; none when what was owed is dropped
                                 (when-let [f (.poll queue)] (f))
                                 (catch Throwable _ (end!)))
                               (when (pos? (swap! pending dec)) (recur)))
                      start! (fn [] (.execute ^ExecutorService @writers drain!))
                      ;; true when nothing is draining the queue: the caller
                      ;; then has to `start!` it
                      enqueue! (fn [f] (.add queue f) (= 1 (swap! pending inc)))
                      ;; in parts, so that a long event shows its progress
                      put! (fn [^String s]
                             (when-not (or @ended (:too-far? @owed))
                               (let [^bytes bs (format/utf8-bytes s)
                                     n (alength bs)]
                                 (loop [i 0]
                                   (when (< i n)
                                     (let [k (min 8192 (- n i))]
                                       (.write out bs (int i) (int k))
                                       (swap! progress inc)
                                       (recur (+ i k)))))
                                 (.flush out))))
                      ;; the client is too far behind. Not queued: a write may
                      ;; be stuck, and closing may wait for it
                      drop! (fn []
                              (leave!)
                              (.clear queue)
                              (.execute ^ExecutorService @writers end!))
                      ;; as `enqueue!`; false when it cuts the client off
                      enqueue-event!
                        (fn [s]
                          (let [n (count s)]
                            (if (:too-far? (swap! owed owe n))
                              (do (drop!) false)
                              (enqueue! (fn [] (put! s) (swap! owed pay n))))))
                      ;; ends the stream once a whole `close-grace-ms` goes by
                      ;; with no progress since `seen`
                      cut-off! (fn cut-off! [seen]
                                 (.schedule ^ScheduledExecutorService @scheduler
                                            ^Runnable
                                            (fn []
                                              (when-not @ended
                                                (let [n @progress]
                                                  (if (= n seen)
                                                    (.execute ^ExecutorService
                                                              @writers
                                                              end!)
                                                    (cut-off! n)))))
                                            (long close-grace-ms)
                                            TimeUnit/MILLISECONDS))]
                  (vreset! ch
                           (reify
                             transport/Channel
                               (send! [_ msg]
                                 (let [s (event (format/encode fmt msg))]
                                   (when-not @left
                                     (when (enqueue-event! s) (start!)))))
                               (close! [_ _]
                                 (when-not @left
                                   (leave!)
                                   (if (zero? (:messages @owed))
                                     ;; not queued: a heartbeat may be stuck
                                     (.execute ^ExecutorService @writers end!)
                                     (do (when (enqueue! end!) (start!))
                                         (cut-off! @progress)))
                                   nil))
                               (wire-format [_] fmt)))
                  ;; first in the queue, before any message can be sent
                  (enqueue-event! (event "format" (format/token fmt)))
                  ;; reported before the headers go, so that the client's first
                  ;; POST finds it connected
                  (transport/opened! hub cid request @ch)
                  (start!)
                  (reset! beat (.scheduleAtFixedRate
                                 ^ScheduledExecutorService @scheduler
                                 (fn []
                                   (when (and (zero? @pending)
                                              (enqueue! #(put! ":\n\n")))
                                     (start!)))
                                 (long heartbeat-ms)
                                 (long heartbeat-ms)
                                 TimeUnit/MILLISECONDS))
                  (when @left
                    (some-> ^java.util.concurrent.Future @beat
                            (.cancel false)))
                  ;; the sync arity holds the request until the stream ends; the
                  ;; async one returns, and closing `out` completes the response
                  (when-not async? (.await done)))))}))

#?(:clj
   (defn- read-limited
     "The bytes of `body`, or nil when it has over `max-size`."
     [body max-size]
     (if (nil? body)
       (byte-array 0)
       (with-open [^InputStream in (if (bytes? body) (java.io.ByteArrayInputStream. body) body)]
         (let [bs (.readNBytes in (int (min Integer/MAX_VALUE (inc max-size))))]
           (when (<= (alength bs) max-size) bs))))))

#?(:clj
   (defn handler
     "A Ring handler (sync and async arities) serving `hub` (a
      `remote.sync/start` server): `GET` opens a client's event stream,
      `POST` receives one of its messages. Answers 400 to a request with no
      client id, 405 to another method, and as the namespace doc says.
      Options:
      - `:client-id`    — fn of the request returning the client's id
                          (default `remote.sync/default-client-id`); the
                          same for its stream and its POSTs
      - `:max-size`     — bytes a POST may have (default
                          `chunk/default-max-size`); over it, 413
      - `:heartbeat-ms` — default 15000"
     ([hub] (handler hub {}))
     ([hub {:keys [client-id max-size heartbeat-ms]
            :or   {client-id    remote-sync/default-client-id
                   max-size     chunk/default-max-size
                   heartbeat-ms default-heartbeat-ms}}]
      (letfn [(respond [request async?]
                (let [cid (client-id request)
                      fs  (transport/formats hub)]
                  (cond
                    (nil? cid)
                    (text-response 400 "Expected a client id")

                    (= :get (:request-method request))
                    (let [offered (offered-tokens request)
                          fmt     (if offered
                                    (some #(format/by-token (text-formats fs) %) offered)
                                    (first (text-formats fs)))]
                      (if fmt
                        (stream hub cid request fmt heartbeat-ms async?)
                        (text-response 406 "No format offered is a text format this server has")))

                    (= :post (:request-method request))
                    (if-let [fmt (format/by-media-type fs (get-in request [:headers "content-type"]))]
                      (if-let [bs (read-limited (:body request) max-size)]
                        (let [data (if (format/binary? fmt) bs (format/utf8-string bs))]
                          (if (transport/received! hub cid (transport/decode fmt data))
                            {:status 202 :headers {} :body ""}
                            (text-response 409 "The client's event stream is not open")))
                        (text-response 413 "Message too large"))
                      (text-response 415 "Not a format this server has"))

                    :else
                    (assoc-in (text-response 405 "Expected GET or POST") [:headers "Allow"] "GET, POST"))))]
        (fn
          ([request] (respond request false))
          ([request respond-fn _raise] (respond-fn (respond request true))))))))

#?(:clj
   (defn wrap-sync
     "Ring middleware serving `handler` at `:path` (default \"/sync\") and
      delegating every other request. Other options as for `handler`."
     ([next-handler hub]
      (wrap-sync next-handler hub {}))
     ([next-handler hub {:keys [path] :or {path "/sync"} :as opts}]
      (let [h (handler hub opts)]
        (fn
          ([request]
           (if (= path (:uri request)) (h request) (next-handler request)))
          ([request respond raise]
           (if (= path (:uri request))
             (h request respond raise)
             (next-handler request respond raise))))))))

^:rct/test
(comment
  (require '[sg.flybot.lasagna.sync :as sync])
  (def srv (remote-sync/start {:registry (sync/registry) :data (constantly {:n 1})}))
  (def h (handler srv {:heartbeat-ms 50}))
  (def tj (format/transit-json))
  (defn req [method & {:keys [q ct body]}]
    {:request-method method :query-string (str "client=a" q)
     :headers (cond-> {} ct (assoc "content-type" ct))
     :body (some-> body .getBytes java.io.ByteArrayInputStream.)})

  ;; no client id, another method, a binary or unknown stream format
  (:status (h (assoc (req :get) :query-string ""))) ;=> 400
  (:status (h (req :put))) ;=> 405
  (:status (h (req :get :q "&format=transit%2Bmsgpack"))) ;=> 406
  (:status (h (req :get :q "&format=xml,json"))) ;=> 406

  ;; an event stream, in the server's first text format
  (def res (h (req :get :q "&format=xml,transit%2Bjson,edn")))
  ((juxt :status #(get-in % [:headers "Content-Type"])) res) ;=> [200 "text/event-stream; charset=utf-8"]
  (def out (java.io.ByteArrayOutputStream.))
  (def writing (future (ring-protocols/write-body-to-stream (:body res) res out)))
  (Thread/sleep 100)
  (keys (remote-sync/clients srv)) ;=> ["a"]

  ;; POSTs: the format in Content-Type; the reply on the stream
  (:status (h (req :post :ct "application/transit+json"
                   :body (format/encode tj {:type :subscribe :sub :x :pattern '{:n ?n}})))) ;=> 202
  (:status (h (req :post :ct "text/plain" :body "x"))) ;=> 415
  (:status ((handler srv {:max-size 3}) (req :post :ct "application/edn" :body "{:a 1}"))) ;=> 413
  (Thread/sleep 100)
  (def events (keep #(second (re-matches #"data: (.*)" %)) (str/split-lines (str out))))
  ;; first, the format it took
  (str/starts-with? (str out) "event: format\ndata: transit+json\n\n") ;=> true
  (format/decode tj (second events)) ;=>> {:type :snapshot :sub :x :result {'n 1}}
  ;; with heartbeats between them
  (str/includes? (str out) ":\n\n") ;=> true

  ;; a client message that does not decode gets an error
  (:status (h (req :post :ct "application/edn" :body "{:a"))) ;=> 202
  (Thread/sleep 100)
  (-> (str/split-lines (str out)) (->> (keep #(second (re-matches #"data: (.*)" %)))) last (->> (format/decode tj)))
  ;=>> {:type :error :error {:type :bad-message}}

  ;; closing from the server ends the stream (and the sync arity's wait)
  (remote-sync/disconnect! srv "a")
  (deref writing 1000 ::timeout) ;=> nil
  (remote-sync/clients srv) ;=> {}
  ;; a POST then: 409
  (:status (h (req :post :ct "application/edn" :body "{:type :unsubscribe :sub :x}"))) ;=> 409
  )

^:rct/test
(comment
  (=
    (let [call (fn [s & xs] (apply (requiring-resolve s) xs))
          hub (remote-sync/start {:registry (call
                                              'sg.flybot.lasagna.sync/registry)
                                  :data (fn [_] {:n (keyword "a\rb")})})
          until (fn [f]
                  (loop [i 200]
                    (or (f) (when (pos? i) (Thread/sleep 10) (recur (dec i))))))
          h (handler hub {:heartbeat-ms 60000})
          sink (java.io.ByteArrayOutputStream.)
          res (h {:request-method :get :query-string "client=a&format=edn"})]
      (future (ring-protocols/write-body-to-stream (:body res) res sink))
      (until #(str/includes? (str sink) "data: edn"))
      (transport/received! hub "a" {:type :subscribe :sub :s :pattern '{:n ?n}})
      (until #(str/includes? (str sink) ":error"))
      (let [answer {:error-sent (str/includes? (str sink) ":error")}]
        (remote-sync/disconnect! hub "a")
        answer))
    {:error-sent true})
  ;=> true
  (= (let [call (fn [s & xs] (apply (requiring-resolve s) xs))
           n (atom 1)
           hub (remote-sync/start {:registry (call
                                               'sg.flybot.lasagna.sync/registry)
                                   :data (fn [_] {:n @n})})
           until (fn [f]
                   (loop [i 200]
                     (or (f)
                         (when (pos? i) (Thread/sleep 10) (recur (dec i))))))
           h (handler hub {:heartbeat-ms 20})
           stuck (atom false)
           release (java.util.concurrent.CountDownLatch. 1)
           out (proxy [java.io.OutputStream] []
                 (write
                   ([b] (when @stuck (.await release)))
                   ([b o l] (when @stuck (.await release)))))
           res (h {:request-method :get :query-string "client=a&format=edn"})
           waiting (fn []
                     (count (filter (fn [^Thread t]
                                      (and (= "lasagna-sync-sse" (.getName t))
                                           (= Thread$State/BLOCKED
                                              (.getState t))))
                              (keys (Thread/getAllStackTraces)))))]
       (future (ring-protocols/write-body-to-stream (:body res) res out))
       (until #(seq (remote-sync/clients hub)))
       (Thread/sleep 100)
       (reset! stuck true)
       (Thread/sleep 1000)
       (let [k (waiting)]
         (.countDown release)
         (remote-sync/disconnect! hub "a")
         {:more-than-5-threads-waiting-on-one-stream (> k 5)}))
     {:more-than-5-threads-waiting-on-one-stream false})
  ;=> true
  (= (let [call (fn [s & xs] (apply (requiring-resolve s) xs))
           hub (remote-sync/start {:registry (call
                                               'sg.flybot.lasagna.sync/registry)
                                   :data (fn [_] {:n 1})})
           until (fn [f]
                   (loop [i 200]
                     (or (f)
                         (when (pos? i) (Thread/sleep 10) (recur (dec i))))))
           h (handler hub {:heartbeat-ms 20})
           stuck (atom false)
           release (java.util.concurrent.CountDownLatch. 1)
           out (proxy [java.io.OutputStream] []
                 (write
                   ([b] (when @stuck (.await release)))
                   ([b o l] (when @stuck (.await release)))))
           res (h {:request-method :get :query-string "client=a&format=edn"})
           held (fn []
                  (count (filter (fn [st]
                                   (some
                                     (fn [^StackTraceElement e]
                                       (str/starts-with?
                                         (.getClassName e)
                                         "sg.flybot.lasagna.remote.sync.sse$"))
                                     st))
                           (vals (Thread/getAllStackTraces)))))]
       (future (ring-protocols/write-body-to-stream (:body res) res out))
       (until #(seq (remote-sync/clients hub)))
       (Thread/sleep 100)
       (let [before (held)]
         (reset! stuck true)
         (Thread/sleep 1200)
         (let [k (- (held) before)]
           (.countDown release)
           (remote-sync/disconnect! hub "a")
           {:more-than-5-threads-added-by-one-stuck-stream (> k 5)})))
     {:more-than-5-threads-added-by-one-stuck-stream false})
  ;=> true
)

^:rct/test
(comment
  (= (let [n 100000
           tj (format/transit-json)
           ch (promise)
           told (atom 0)
           ended (promise)
           gate (CountDownLatch. 1)
           out (proxy [OutputStream] []
                 (write ([b] nil) ([b o l] (.await gate)))
                 (close [] (deliver ended true)))]
       (with-redefs [transport/opened! (fn [_ _ _ c]
                                         (dotimes [i n]
                                           (transport/send! c {:n i}))
                                         (deliver ch c))
                     transport/closed! (fn [_ _ _] (swap! told inc))]
         (let [res (stream {} "a" {} tj 60000 true)]
           (ring-protocols/write-body-to-stream (:body res) res out)
           (let [closed (deref ended 2000 false)
                 k @told]
             (.countDown gate)
             (transport/close! @ch nil)
             (deref ended 20000 nil)
             {:told k :closed closed}))))
     {:told 1 :closed true})
  ;=> true
  (= (let [n 100000
           tj (format/transit-json)
           ch (promise)
           gone (promise)
           gate (CountDownLatch. 1)
           out (proxy [OutputStream] []
                 (write ([b] nil) ([b o l] (.await gate)))
                 (close [] nil))]
       (with-redefs [transport/opened! (fn [_ _ _ c] (deliver ch c))
                     transport/closed! (fn [_ _ _] (deliver gone true))]
         (let [res (stream {} "a" {} tj 60000 false)
               request (future (ring-protocols/write-body-to-stream (:body res)
                                                                    res
                                                                    out)
                               :returned)]
           (dotimes [i n] (transport/send! @ch {:n i}))
           (let [told (deref gone 2000 false)
                 r (deref request 2000 :held)]
             (.countDown gate)
             (transport/close! @ch nil)
             (deref request 20000 nil)
             {:told told :request r}))))
     {:told true :request :returned})
  ;=> true
  (= (let [n (+ 1000 chunk/default-max-size)
           tj (format/transit-json)
           ch (promise)
           gone (promise)
           ended (promise)
           written (java.util.concurrent.atomic.AtomicLong.)
           out (proxy [OutputStream] []
                 (write ([b] nil) ([b o l] (.addAndGet written (long l))))
                 (close [] (deliver ended true)))]
       (with-redefs [transport/opened! (fn [_ _ _ c] (deliver ch c))
                     transport/closed! (fn [_ _ _] (deliver gone true))]
         (let [res (stream {} "a" {} tj 60000 true)]
           (ring-protocols/write-body-to-stream (:body res) res out)
           (transport/send! @ch
                            {:type :snapshot :text (apply str (repeat n "x"))})
           (let [cut (realized? gone)]
             (transport/close! @ch nil)
             (deref ended 20000 nil)
             {:cut-off cut :all-written (< n (.get written))}))))
     {:cut-off false :all-written true})
  ;=> true
)

;;=============================================================================
;; Client (CLJ and CLJS)
;;=============================================================================

(defn- encode-param [s]
  #?(:clj  (URLEncoder/encode (str s) "UTF-8")
     :cljs (js/encodeURIComponent (str s))))

(defn- with-params [url params]
  (str url (if (re-find #"\?" url) "&" "?")
       (str/join "&" (map (fn [[k v]] (str k "=" (encode-param v))) params))))

#?(:clj
   (defonce ^:private http-client
     (delay (-> (HttpClient/newBuilder)
                (.version HttpClient$Version/HTTP_1_1)
                (.build)))))

#?(:clj
   (defn- with-headers ^java.net.http.HttpRequest$Builder [builder headers]
     (reduce-kv (fn [^java.net.http.HttpRequest$Builder b k v] (.header b (str k) (str v))) builder headers)))

(defn transport
  "A `transport/Transport` reaching a `handler` at `url` (`http://` or
   `https://`): an event stream, and a POST per message, in the format the
   server took for the stream from the connection's text formats. POSTs
   are sent one at a time, in order. Options:
   - `:headers`     — a map of headers for every request, e.g. for
                      authentication
   - `:credentials` — CLJS: `fetch`'s, default `\"same-origin\"` (cookies
                      to the same origin)
   - `:max-size`    — characters an event may have (default
                      `chunk/default-max-size`); over it, or with a line
                      longer than that, the stream is closed"
  ([url] (transport url {}))
  ([url {:keys [headers credentials max-size]
         :or   {credentials "same-origin" max-size chunk/default-max-size}}]
   (reify transport/Transport
     (open! [_ client-id formats {:keys [on-open on-message on-close]}]
       (let [offered    (or (seq (text-formats formats))
                            (throw (ex-info "Server-Sent Events carry text: none of the formats is"
                                            {:type :no-text-format :formats (mapv format/id formats)})))
             stream-url (with-params url [["client" client-id]
                                          ["format" (str/join "," (map format/token offered))]])
             post-url   (with-params url [["client" client-id]])
             closed     (atom false)
             fmt        (atom nil)   ; the one the server took
             state      (atom nil)
             ;; characters a line may have: a `data:` field of `max-size`;
             ;; over it, a line that never ends cannot grow without bound
             line-limit (+ max-size 64)
             ;; a line of the stream: the format, then a message per event
             line!      (fn [line channel close!]
                          (let [[st ev] (read-line* @state line max-size)]
                            (reset! state st)
                            (cond
                              (= ::chunk/too-large ev) (close!)
                              (nil? ev) nil
                              (= "format" (:event ev)) (if-let [f (format/by-token offered (:data ev))]
                                                         (do (reset! fmt f) (on-open channel))
                                                         (close!))
                              @fmt (let [msg (transport/decode @fmt (:data ev))]
                                     (when-not (= ::transport/unreadable msg)
                                       (on-message msg))))))]
         #?(:clj
            (let [subscription (atom nil)
                  poster       (Executors/newSingleThreadExecutor daemons)
                  close!       (fn []
                                 (when (compare-and-set! closed false true)
                                   (.shutdownNow poster)
                                   (some-> ^Flow$Subscription @subscription (.cancel))
                                   (on-close)))
                  post!        (fn [body]
                                 ;; recovered here: a failed POST closes the
                                 ;; channel, and the connection reconnects
                                 (try
                                   (let [req (-> (HttpRequest/newBuilder (URI. post-url))
                                                 (with-headers headers)
                                                 (.header "Content-Type" (format/media-type @fmt))
                                                 (.POST (if (bytes? body)
                                                          (HttpRequest$BodyPublishers/ofByteArray body)
                                                          (HttpRequest$BodyPublishers/ofString body)))
                                                 (.build))
                                         res (.send ^HttpClient @http-client req (HttpResponse$BodyHandlers/discarding))]
                                     (when-not (= 202 (.statusCode res)) (close!)))
                                   (catch Exception _ (close!))))
                  channel      (reify transport/Channel
                                 (send! [_ msg]
                                   (let [body (format/encode @fmt msg)]
                                     (try (.execute poster #(post! body))
                                          ;; closed: dropped, as on any channel
                                          (catch RejectedExecutionException _ nil))))
                                 (close! [_ _] (close!))
                                 (wire-format [_] @fmt))
                  ;; the stream's bytes, cut into lines at \r\n, \r or \n:
                  ;; bytes that are never part of another character in UTF-8
                  pending      (ByteArrayOutputStream.)
                  after-cr     (atom false)   ; the last bytes ended a line at \r
                  bytes!       (fn [^bytes bs]
                                 (let [n (alength bs)]
                                   (when (pos? n)
                                     ;; a \r\n cut between two reads ends one line
                                     (loop [start (if (and @after-cr (= 10 (aget bs 0))) 1 0)]
                                       (reset! after-cr false)
                                       (when-not @closed
                                         (let [eol (loop [i start]
                                                     (cond (= i n) -1
                                                           (let [b (aget bs i)] (or (== 10 b) (== 13 b))) i
                                                           :else (recur (inc i))))]
                                           (if (neg? eol)
                                             (do (.write pending bs start (- n start))
                                                 ;; 3 bytes of UTF-8 at most per character
                                                 (when (> (.size pending) (* 3 line-limit)) (close!)))
                                             (let [_    (.write pending bs start (- eol start))
                                                   line (.toString pending "UTF-8")
                                                   nxt  (inc eol)]
                                               (.reset pending)
                                               (line! line channel close!)
                                               (cond
                                                 (== 10 (aget bs eol)) (recur nxt)
                                                 (= nxt n)             (reset! after-cr true)
                                                 (== 10 (aget bs nxt)) (recur (inc nxt))
                                                 :else                 (recur nxt))))))))))
                  subscriber   (reify Flow$Subscriber
                                 (onSubscribe [_ s]
                                   (reset! subscription s)
                                   (if @closed
                                     (.cancel s)
                                     (.request s 1)))
                                 (onNext [_ bufs]
                                   (doseq [^ByteBuffer bb bufs]
                                     (let [bs (byte-array (.remaining bb))]
                                       (.get bb bs)
                                       (bytes! bs)))
                                   (when-not @closed
                                     (some-> ^Flow$Subscription @subscription (.request 1))))
                                 (onError [_ _] (close!))
                                 (onComplete [_] (close!)))
                  handler      (reify HttpResponse$BodyHandler
                                 (apply [_ info]
                                   (if (= 200 (.statusCode info))
                                     (HttpResponse$BodySubscribers/fromSubscriber subscriber)
                                     (HttpResponse$BodySubscribers/discarding))))
                  req          (-> (HttpRequest/newBuilder (URI. stream-url))
                                   (with-headers headers)
                                   (.header "Accept" "text/event-stream")
                                   (.GET)
                                   (.build))]
              (-> (.sendAsync ^HttpClient @http-client req handler)
                  ;; the stream ended, failed, or was refused
                  (.whenComplete (reify BiConsumer (accept [_ _ _] (close!)))))
              nil)
            :cljs
            (let [ctrl   (js/AbortController.)
                  close! (fn []
                           (when (compare-and-set! closed false true)
                             (.abort ctrl)
                             (on-close)))
                  opts   (fn [m] (clj->js (merge {:credentials credentials :signal (.-signal ctrl)} m)))
                  posts  (atom (js/Promise.resolve nil))
                  channel (reify transport/Channel
                            (send! [_ msg]
                              (let [body (format/encode @fmt msg)]
                                (when-not @closed
                                  (swap! posts
                                         (fn [p]
                                           (-> p
                                               (.then #(when-not @closed
                                                         (js/fetch post-url
                                                                   (opts {:method  "POST"
                                                                          :headers (merge headers {"Content-Type" (format/media-type @fmt)})
                                                                          :body    body}))))
                                               (.then (fn [r] (when (and r (not= 202 (.-status r))) (close!))))
                                               (.catch (fn [_] (close!)))))))
                                nil))
                            (close! [_ _] (close!))
                            (wire-format [_] @fmt))]
              (-> (js/fetch stream-url (opts {:headers (merge headers {"Accept" "text/event-stream"})}))
                  (.then (fn [res]
                           (if-not (= 200 (.-status res))
                             (close!)
                             (let [reader  (.getReader (.-body res))
                                   decoder (js/TextDecoder.)
                                   buf      (atom "")
                                   after-cr (atom false)]   ; the last text ended a line at \r
                               (letfn [(pump []
                                         (-> (.read reader)
                                             (.then (fn [r]
                                                      (if (or (.-done r) @closed)
                                                        (close!)
                                                        (let [text (.decode decoder (.-value r) #js {:stream true})]
                                                          (when (seq text)
                                                            ;; a \r\n cut between two reads ends one line
                                                            (let [text  (cond-> text
                                                                          (and @after-cr (str/starts-with? text "\n")) (subs 1))
                                                                  lines (str/split (str @buf text) #"\r\n|\r|\n" -1)]
                                                              (reset! after-cr (str/ends-with? text "\r"))
                                                              (reset! buf (peek lines))
                                                              (doseq [l (pop lines)]
                                                                (line! l channel close!))))
                                                          ;; a line that never ends cannot grow without bound
                                                          (if (> (count @buf) line-limit)
                                                            (close!)
                                                            (pump))))))))]
                                 (pump))))))
                  (.catch (fn [_] (close!))))
              nil)))))))
