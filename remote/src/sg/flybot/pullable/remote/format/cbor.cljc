(ns sg.flybot.pullable.remote.format.cbor
  "CBOR (RFC 8949) through `boring`, a binary format on the JVM and in JS.
   Optional: needs `org.replikativ/boring` on the classpath.

   boring is beta, and says it does not check that what it decodes was
   encoded canonically; this format refuses tags and records it has no
   handler for, and boring bounds nesting depth.

   A list decodes as a seq: equal to it, but not `list?`."
  (:require
   [boring.core :as boring]
   [sg.flybot.pullable.remote.format :as format]))

(defn cbor
  "CBOR bytes. Options: `:handlers`, `:strict?` (default true), as for the
   other formats: a handled value travels as a named tag (CBOR tag 27)."
  ([] (cbor {}))
  ([{:keys [handlers strict?] :or {strict? true}}]
   (let [unknown (fn [nm payload]
                   (let [tag (symbol nm)]
                     (if-let [r (get-in handlers [tag :read])]
                       (r payload)
                       (throw (ex-info (str "No handler for tag " tag) {:type :no-handler :tag tag})))))
         opts    {:on-unknown-record     unknown
                  :tolerate-unknown-tags false}]
     (reify format/Format
       (id [_] :cbor)
       (media-type [_] "application/cbor")
       (binary? [_] true)
       (encode [_ v] (boring/encode (format/tagged v handlers strict?)))
       (decode [_ data] (boring/decode data opts))))))

^:rct/test
(comment
  (def msg {:type :change :sub :mine :change-id #uuid "00000000-0000-0000-0000-000000000001"
            :delta {[:posts {:post/id 1} :tags] {:set {:a {:add #{[[1 0] "x"]}}} :hlc [1 0] :actor "x"}}
            :at #inst "2026-12-03T00:00:00Z"
            :pattern '{:posts {{:post/id 1} (?p :when string?)}}})
  (def f (cbor))
  (format/token f) ;=> "cbor"
  (bytes? (format/encode f msg)) ;=> true
  (= msg (format/decode f (format/encode f msg))) ;=> true

  ;; handlers
  (def at (java.time.Instant/ofEpochMilli 0))
  (def h (cbor {:handlers {'time/instant {:type  java.time.Instant
                                          :write str
                                          :read  #(java.time.Instant/parse %)}}}))
  (= {:at at :s #{at}} (format/decode h (format/encode h {:at at :s #{at}}))) ;=> true
  (format/encode f {:at at}) ;throws=>> #:error{:data {:type :no-handler}}
  (format/decode f (format/encode h {:at at})) ;throws=>> #:error{:data {:type :no-handler}}
  (format/decode (cbor {:strict? false}) (format/encode h {:at at})) ;throws=>> #:error{:data {:type :no-handler}}

  ;; what does not decode throws
  (format/decode f (byte-array [0x9f 0x9f])) ;throws=>> some?
  )
