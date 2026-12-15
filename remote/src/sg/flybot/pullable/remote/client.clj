(ns sg.flybot.pullable.remote.client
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
   [sg.flybot.pullable.remote.format :as format]
   [sg.flybot.pullable.remote.http :as http])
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

;;=============================================================================
;; Public API
;;=============================================================================

(defn connect
  "Create a connection to a pull API endpoint.

   Returns a function that executes pull patterns:
     (def api (connect \"http://localhost:8080/api\"))
     (api '{:posts ?posts})
     (api '{:post {:title ?t}} {:post-id 1})

   Options:
   - :format   - Wire format: :transit-json (default), :transit-msgpack,
                 :edn, or a `remote.format/Format`, e.g. CBOR
   - :handlers - `remote.format` handlers for types the format has no
                 syntax for, the same as the server's; with a keyword
                 :format. A tag with no handler fails to decode.
   - :client   - Custom HttpClient instance"
  ([url]
   (connect url {}))
  ([url {:keys [format handlers client] :or {format :transit-json}}]
   (let [client (or client @default-client)
         fmt (http/format-of format handlers)
         content-type (format/media-type fmt)
         schema-url (str url "/_schema")]
     (with-meta
       (fn pull
         ([pattern]
          (pull pattern {}))
         ([pattern params]
          (let [request-body (format/encode-bytes fmt {:pattern pattern :params params})
                request (make-request :post url content-type request-body)
                {:keys [status body]} (send-request client request)
                response (format/decode-bytes fmt body)]
            (if (< status 400)
              response
              (throw (ex-info "Pull request failed"
                              {:status status :response response}))))))
       {:url url
        :schema-url schema-url
        :format format
        ::format fmt
        :client client}))))

(defn schema
  "Fetch schema from a connected API.

   (schema api)"
  [api-fn]
  (let [{:keys [schema-url client] fmt ::format} (meta api-fn)
        content-type (format/media-type fmt)
        request (make-request :get schema-url content-type nil)
        {:keys [status body]} (send-request client request)
        response (format/decode-bytes fmt body)]
    (if (< status 400)
      response
      (throw (ex-info "Schema request failed"
                      {:status status :response response})))))

(defn url
  "Get the URL of a connected API."
  [api-fn]
  (:url (meta api-fn)))

^:rct/test
(comment
  ;; These tests require a running server
  ;; See examples/blog for a working example

  connect ;=>> fn?
  schema ;=>> fn?
  url ;=>> fn?
  )
