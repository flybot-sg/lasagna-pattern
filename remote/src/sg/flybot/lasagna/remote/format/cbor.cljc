(ns sg.flybot.lasagna.remote.format.cbor
  "CBOR (RFC 8949) through `boring`, a binary format on the JVM and in JS.
   Optional: needs `org.replikativ/boring` on the classpath.

   boring is beta, and says it does not check that what it decodes was
   encoded canonically; this format refuses tags and records it has no
   handler for, and boring bounds nesting depth.

   A list decodes as a seq: equal to it, but not `list?`."
  (:require
   [boring.core :as boring]
   [sg.flybot.lasagna.remote.format :as format]))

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
