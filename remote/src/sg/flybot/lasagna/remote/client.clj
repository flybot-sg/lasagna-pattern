(ns sg.flybot.lasagna.remote.client
  "HTTP client for pull-based APIs.

   Provides a simple way to interact with remote pull APIs from the REPL.

   ```clojure
   (def api (connect \"http://localhost:8080/api\"))

   ;; Pull data
   (api '{:posts ?posts})

   ;; With params
   (api '{:post {:title ?t}} {:post-id 1})

   ;; Introspect schema
   (schema api)
   ```"
  (:require
   [sg.flybot.lasagna.remote.format :as format]
   [sg.flybot.lasagna.remote.http :as http])
  (:import
   [java.net URI]
   [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
   [java.time Duration]))

;;=============================================================================
;; HTTP Client
;;=============================================================================

(defonce ^:private default-client
  (delay
    (-> (HttpClient/newBuilder)
        (.connectTimeout (Duration/ofSeconds 10))
        (.build))))

(defn- make-request
  "Build an HttpRequest."
  [method uri content-type body]
  (let [builder (-> (HttpRequest/newBuilder)
                    (.uri (URI/create uri))
                    (.timeout (Duration/ofSeconds 30))
                    (.header "Accept" content-type))]
    (case method
      :get (.GET builder)
      :post (-> builder
                (.header "Content-Type" content-type)
                (.POST (HttpRequest$BodyPublishers/ofByteArray body))))
    (.build builder)))

(defn- send-request
  "Send HTTP request and return response body bytes."
  [^HttpClient client request]
  (let [response (.send client request (HttpResponse$BodyHandlers/ofByteArray))]
    {:status (.statusCode response)
     :body (.body response)}))

(defn- success?
  "Whether an HTTP status says that the request succeeded: 2xx only."
  {:examples {[200] true
              [299] true
              [199] false
              [300] false
              [302] false
              [422] false
              [502] false}}
  [status]
  (<= 200 status 299))

(defn- try-decode
  "Decode the body of a failed request: {:response decoded}, or
   {:error throwable} where it cannot be decoded in the format."
  {:examples {[(http/format-of :edn nil)
               (format/encode-bytes (http/format-of :edn nil)
                                    {:errors [{:code :forbidden}]})]
                {:response {:errors [{:code :forbidden}]}}}}
  [fmt body]
  (try {:response (format/decode-bytes fmt body)}
       ;; Nothing is hidden: the caller throws, with this as the cause.
       (catch Throwable e {:error e})))

(defn- failure-data
  "The ex-data of a failed request, of its status and what `try-decode`
   answered: :response is there only if the body could be decoded."
  {:examples {[422 {:response {:errors [{:code :invalid}]}}]
                {:status 422 :response {:errors [{:code :invalid}]}}
              [500 {:response nil}] {:status 500 :response nil}
              [502 {:error :unreadable}] {:status 502}}}
  [status decoded]
  (merge {:status status} (select-keys decoded [:response])))

(defn- read-response
  "Answer the decoded body of a successful response. For any other status
   throw an ex-info with `message` and `failure-data`; if the body cannot
   be decoded, the decoding error is its cause."
  [message fmt {:keys [status body]}]
  (if (success? status)
    (format/decode-bytes fmt body)
    (let [decoded (try-decode fmt body)]
      (throw
        (ex-info message (failure-data status decoded) (:error decoded))))))

;;=============================================================================
;; Public API
;;=============================================================================
(defn connect
  "Create a connection to a pull API endpoint.

   Returns a function that executes pull patterns:
     (def api (connect \"http://localhost:8080/api\"))
     (api '{:posts ?posts})
     (api '{:post {:title ?t}} {:post-id 1})

   When the server answers with a status other than 2xx, that function
   throws an ex-info whose ex-data has the :status, and the decoded body
   as :response if the body can be decoded in the client's format.

   Options:
   - :format   - Wire format: :transit-json (default), :transit-msgpack,
                 :edn, or a `remote.format/Format`, e.g. CBOR
   - :handlers - `remote.format` handlers for types the format has no
                 syntax for, the same as the server's; with a keyword
                 :format. A tag with no handler fails to decode.
   - :client   - Custom HttpClient instance"
  ([url] (connect url {}))
  ([url {:keys [format handlers client] :or {format :transit-json}}]
   (let [client (or client @default-client)
         fmt (http/format-of format handlers)
         content-type (format/media-type fmt)
         schema-url (str url "/_schema")]
     (with-meta (fn pull
                  ([pattern] (pull pattern {}))
                  ([pattern params]
                   (let [request-body (format/encode-bytes fmt
                                                           {:pattern pattern
                                                            :params params})
                         request
                           (make-request :post url content-type request-body)]
                     (read-response "Pull request failed"
                                    fmt
                                    (send-request client request)))))
       {:url url
        :schema-url schema-url
        :format format
        ::format fmt
        :client client}))))

(defn schema
  "Fetch schema from a connected API.

   (schema api)

   When the server answers with a status other than 2xx, throws an ex-info
   whose ex-data has the :status, and the decoded body as :response if the
   body can be decoded in the client's format."
  [api-fn]
  (let [{:keys [schema-url client] fmt ::format} (meta api-fn)
        content-type (format/media-type fmt)
        request (make-request :get schema-url content-type nil)]
    (read-response "Schema request failed" fmt (send-request client request))))

(defn url
  "Get the URL of a connected API."
  [api-fn]
  (:url (meta api-fn)))
