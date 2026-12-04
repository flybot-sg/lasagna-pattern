(ns sg.flybot.pullable.remote.sync.transport
  "What a transport implements to carry sync messages, and what it calls.
   `sg.flybot.pullable.remote.sync.ws` is the WebSocket one.

   A transport moves whole messages, as text (see `remote.sync.codec`);
   how it cuts them into frames is its own business (see
   `remote.sync.chunk`).

   Server side: the transport derives a client id from each incoming
   connection, wraps the connection in a `Channel`, and reports it to the
   `Hub` that `remote.sync/start` returns: `opened!`, then `received!` for
   each message, then `closed!`. A transport that pushes on one connection
   and receives on others (e.g. Server-Sent Events and POSTs) reports the
   pushing one as the channel, and each POSTed message with `received!`.

   Client side: `remote.sync/connect` calls the `Transport`'s `open!` each
   time it (re)connects.")

(defprotocol Channel
  "One connection between a client and the server, from either side."
  (send! [ch text]
    "Send one message. Safe to call from several threads: a channel sends
     one message at a time. On the server, a channel that is closed or
     closing drops it.")
  (close! [ch reason]
    "Close the connection; `reason` is a string for the peer. Does nothing
     when it is closed already."))

(defprotocol Hub
  "What a server transport reports to; `remote.sync/start` makes one."
  (opened! [hub client-id request ch]
    "Client `client-id` connected on channel `ch`. `request` is what the
     server's `:data` fn builds the client's data tree from, e.g. the Ring
     upgrade request. A client that was connected on another channel is
     moved to this one; the other is closed.")
  (received! [hub client-id text]
    "Client `client-id` sent `text`. Replies go to its channel; text from a
     client that is not connected is dropped.")
  (closed! [hub client-id ch]
    "Channel `ch` of client `client-id` closed. When it is still the
     client's channel, the client's subscriptions are detached, to be
     resumed when it reconnects."))

(defprotocol Transport
  "How a client reaches the server; `remote.sync/connect` uses one."
  (open! [t client-id {:keys [on-open on-text on-close]}]
    "Open a connection for `client-id`. Calls `on-open` with a `Channel`
     once it is open, `on-text` with each message received, and
     `on-close` once, when it closes or fails to open."))
