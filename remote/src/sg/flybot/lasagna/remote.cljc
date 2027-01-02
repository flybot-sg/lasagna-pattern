(ns sg.flybot.lasagna.remote
  "Pull-based remote protocol over HTTP.

   ## Server Quick Start

   ```clojure
   (require '[sg.flybot.lasagna.remote :as remote]
            '[sg.flybot.lasagna.pattern.malli :as pm])

   ;; Define API as a function: request → {:data ... :schema ...}
   (defn my-api [ring-request]
     {:data {:user {:name \"Alice\" :age 30}}
      :schema (pm/schema [:map [:user [:map [:name :string] [:age :int]]]])})

   ;; Create Ring handler
   (def handler (remote/make-handler my-api))
   ```

   ## Client Quick Start (JVM only)

   ```clojure
   (require '[sg.flybot.lasagna.remote.client :as client])

   (def api (client/connect \"http://localhost:8080/api\"))
   (api '{:user {:name ?n}})
   ;; => {'n \"Alice\"}

   (client/schema api)  ; introspect
   ```

   ## Endpoints

   - `POST /api` - Execute pull pattern
   - `GET /api/_schema` - Schema introspection (session-aware)

   ## Wire Format

   Content negotiation via Accept/Content-Type headers, among the formats
   of `sg.flybot.lasagna.remote.format`:
   - `application/transit+json` (default)
   - `application/transit+msgpack`
   - `application/edn`
   - others given with `:formats`, e.g. `application/cbor`

   ## Request/Response

   Request:  `{:pattern '{:user {:name ?n}}}`
   Success:  `{'n \"Alice\"}`
   Failure:  `{:errors [{:code :schema-violation :reason \"...\"}]}`"
  (:require
   [sg.flybot.lasagna.remote.http :as http]))

;;=============================================================================
;; Public API
;;=============================================================================
(defn make-handler
  "Create a Ring handler for pull-based API.

   The handler can be called in both Ring ways: with the request alone,
   returning the response, or with request, respond and raise, giving respond
   the same response.

   Arguments:
   - api-fn: Function (ring-request) → {:data lazy-map, :schema schema, :errors errors-config}

   A `coll/error` value the pattern meets fails its path. The api-fn
   returns :errors config to map an error :type of your own to a status:
   - :codes  - Map of error-type to HTTP status (merged with the defaults,
               such as :forbidden 403 and :not-found 404)

   A response that holds a value the negotiated format cannot write, e.g. a
   `java.time.LocalDate` with no handler, is answered with an :encode-error
   in that format: 500, or 200 when a write ran.

   Options:
   - :path      - Base path for API (default \"/api\")
   - :ex->error - (fn [throwable {:pattern p :context ring-request}]) →
                  {:code _ :reason _}; default `default-ex->error`, which
                  hides the exception, and a warning on stderr. The place to
                  log it. Must not throw.
   - :formats   - `remote.format/Format`s to speak (default
                  `(remote.format/formats {:strict? false})`)

   Example:
   ```clojure
   (def handler
     (make-handler
       (fn [req]
         {:data (build-api (:session req))
          :schema my-schema
          :errors {:codes {:rate-limited 429}}})))
   ```"
  ([api-fn] (http/make-handler api-fn))
  ([api-fn opts] (http/make-handler api-fn opts)))

(defn- api-request?
  "Whether a request is for the pull API at base path `path`: for the path
   itself or its schema."
  {:examples {["/api" {:uri "/api"}] true
              ["/api" {:uri "/api/_schema"}] true
              ["/api" {:uri "/other"}] false
              ["/api" {:uri "/api/"}] false
              ["/api" {:uri "/api/v1"}] false
              ["/v1" {:uri "/api"}] false
              ["/api" {}] false}}
  [path {:keys [uri]}]
  (or (= uri path) (= uri (str path "/_schema"))))

(defn wrap-api
  "Ring middleware that adds pull API at specified path.

   Delegates non-API requests to the wrapped handler.

   The handler it returns can be called in both Ring ways: with the request
   alone, or with request, respond and raise. It calls the wrapped handler
   with the same arguments, so that one must support the way that is used.

   Options:
   - :path      - Base path for API (default \"/api\")
   - :ex->error - Exception → wire-error conversion, see `make-handler`
   - :formats   - Formats to speak, see `make-handler`

   ```clojure
   (def app
     (-> my-handler
         (wrap-api my-api {:path \"/api/v1\"})))
   ```"
  ([handler api-fn] (wrap-api handler api-fn {}))
  ([next-handler api-fn {:keys [path] :or {path "/api"} :as opts}]
   (let [pull-handler (make-handler api-fn opts)
         handler-for
           (fn [request]
             (if (api-request? path request) pull-handler next-handler))]
     (fn
       ([request] ((handler-for request) request))
       ([request respond raise]
        ((handler-for request) request respond raise))))))

(defn execute
  "Execute a pull pattern directly (no HTTP). Used by in-process callers
   like browser sandboxes that share the same execution engine as the server.

   api-fn:  (fn [context] {:data ... :schema ... :errors ...})
   pattern: Clojure data structure (EDN)
   opts:    {:params    {...}  ; $-param substitution
             :resolve   fn     ; symbol resolver (default: safe whitelist)
             :eval-fn   fn     ; form evaluator (default: blocked)
             :context   map    ; passed to api-fn
             :ex->error fn}    ; (fn [throwable {:pattern p :context ctx}]) →
                               ; {:code _ :reason _}; default
                               ; `default-ex->error` and a warning on stderr;
                               ; must not throw

   Returns vars map on success, {:errors [...]} on failure. On a partial
   success, the vars map holds the errors in its metadata, under ::errors.

   ```clojure
   (def api-fn
     (fn [_ctx] {:data {:posts posts-coll}}))

   (execute api-fn '{:posts ?all})
   ;; => {'all [...]}
   ```"
  ([api-fn pattern] (http/execute api-fn pattern))
  ([api-fn pattern opts] (http/execute api-fn pattern opts)))

(defn default-ex->error
  "Exception → an :execution-error with a fixed text, or the wire error of its
   ex-data when that is a coll/error.
   Compose with it in :ex->error to log then delegate."
  ([e] (http/default-ex->error e))
  ([e context] (http/default-ex->error e context)))

;; For client implementations
(defn encode
  "Encode Clojure data to bytes. Format: :transit-json, :transit-msgpack, :edn.
   Throws for a value the format cannot write, e.g. a regular expression in
   EDN."
  ([value fmt] (http/encode value fmt))
  ([value fmt opts] (http/encode value fmt opts)))

(defn decode
  "Decode bytes to Clojure data."
  ([input fmt] (http/decode input fmt))
  ([input fmt opts] (http/decode input fmt opts)))
