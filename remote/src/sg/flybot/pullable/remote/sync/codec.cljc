(ns sg.flybot.pullable.remote.sync.codec
  "How sync messages become text and back: the wire format, the same on
   both sides. A transport carries the text; it never looks inside.

   The default, `edn-codec`, writes one EDN string per message. Patterns,
   symbols, sets, `#uuid` and `#inst` travel as they are. For other types,
   e.g. `java.time` values, pass the same `:handlers` (see
   `sg.flybot.pullable.sync.edn`) to both sides, and to `sync/registry` and
   the client's stores: each type is written as an EDN tagged element,
   `#tag form`. Sending a value with no handler fails on the sending side.

   Implement `Codec` for another format, and give it to both sides."
  (:require
   [sg.flybot.pullable.sync.edn :as sync-edn]))

(defprotocol Codec
  (encode [codec msg]
    "`msg` as a string. Throws when `msg` holds a value the format cannot
     write, so that it fails where it is sent.")
  (decode [codec text]
    "The message `text` holds. Throws when `text` is not one: what a peer
     sends is untrusted, and the caller refuses it."))

(defn edn-codec
  "Messages as EDN strings. Options: `:handlers`, as for
   `sg.flybot.pullable.sync.edn`."
  ([] (edn-codec {}))
  ([{:keys [handlers]}]
   (reify Codec
     (encode [_ msg] (sync-edn/write msg {:handlers handlers}))
     (decode [_ text] (sync-edn/read text {:handlers handlers})))))

^:rct/test
(comment
  ;; patterns, namespaced maps as keys, sets, uuids survive the trip
  (def edn (edn-codec))
  (def msg {:type :change :sub :mine :change-id #uuid "00000000-0000-0000-0000-000000000001"
            :delta {[:posts {:post/id 1} :tags] {:set {:a {:add #{[[1 0] "x"]}}} :hlc [1 0] :actor "x"}}
            :pattern '{:posts {{:post/id 1} (?p :when string?)}}})
  (= msg (decode edn (encode edn msg))) ;=> true
  (binding [*print-length* 1] (= msg (decode edn (encode edn msg)))) ;=> true

  ;; with handlers, other types too; without one, encoding throws
  (def at (java.time.Instant/ofEpochMilli 0))
  (def timed (edn-codec {:handlers {'time/instant {:type  java.time.Instant
                                                   :write str
                                                   :read  #(java.time.Instant/parse %)}}}))
  (= {:at at} (decode timed (encode timed {:at at}))) ;=> true
  (encode edn {:at at}) ;throws=>> #:error{:data {:type :no-edn-handler}}

  ;; text that is not EDN throws
  (decode edn "{:a") ;throws=>> some?
  )
