(ns sg.flybot.pullable.remote.sync.transport
  "What a transport implements to carry sync messages, and what it calls.
   `remote.sync.ws` (WebSocket) and `remote.sync.sse` (Server-Sent Events
   and POSTs) are the ones provided.

   A transport moves whole messages. It encodes and decodes them in a
   `remote.format/Format` it negotiates with the other side, from the ones
   both sides have; how it cuts them into frames is its own business (see
   `remote.sync.chunk`).

   Server side: the transport derives a client id from each incoming
   connection, wraps the connection in a `Channel`, and reports it to the
   `Hub` that `remote.sync/start` returns: `opened!`, then `received!` for
   each message, then `closed!`. A transport that pushes on one connection
   and receives on others (SSE and POSTs) reports the pushing one as the
   channel, and each POSTed message with `received!`.

   Client side: `remote.sync/connect` calls the `Transport`'s `open!` each
   time it (re)connects."
  (:require
   [sg.flybot.pullable.remote.format :as fmt]))

(defprotocol Channel
  "One connection between a client and the server, from either side."
  (send! [ch msg]
    "Encode and send one message. Throws, sending nothing, when `msg` holds
     a value the channel's format cannot encode. Safe to call from several
     threads: a channel sends one message at a time. On the server, a
     channel that is closed or closing drops it.")
  (close! [ch reason]
    "Close the connection; `reason` is a string for the peer. Does nothing
     when it is closed already.")
  (wire-format [ch]
    "The `remote.format/Format` it encodes and decodes messages with."))

(defprotocol Hub
  "What a server transport reports to; `remote.sync/start` makes one."
  (formats [hub]
    "The `remote.format/Format`s the server speaks, preferred first.")
  (opened! [hub client-id request ch]
    "Client `client-id` connected on channel `ch`. `request` is what the
     server's `:data` fn builds the client's data tree from, e.g. the Ring
     upgrade request. A client that was connected on another channel is
     moved to this one; the other is closed.")
  (received! [hub client-id msg]
    "Client `client-id` sent `msg`, decoded, or `::unreadable` when it did
     not decode. Replies go to its channel. Returns false, dropping `msg`,
     when the client is not connected; true otherwise.")
  (closed! [hub client-id ch]
    "Channel `ch` of client `client-id` closed. When it is still the
     client's channel, the client's subscriptions are detached, to be
     resumed when it reconnects."))

(defprotocol Transport
  "How a client reaches the server; `remote.sync/connect` uses one."
  (open! [t client-id formats {:keys [on-open on-message on-close]}]
    "Open a connection for `client-id`, offering `formats` (preferred
     first) and settling on one the server has. Calls `on-open` with a
     `Channel` once it is open, `on-message` with each message received
     (one that does not decode is dropped), and `on-close` once, when it
     closes or fails to open."))

(defn decode
  "`data` decoded with `format`, or `::unreadable` when it does not decode."
  [format data]
  (try (fmt/decode format data)
       (catch #?(:clj Exception :cljs :default) _ ::unreadable)))
