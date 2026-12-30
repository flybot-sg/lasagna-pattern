(ns sg.flybot.lasagna.sync.subscription
  "What a registry knows of its subscriptions, as plain data: which there are, how one is detached, expires or ends, what they read, where the canonical state of each is kept, and which of them read where the source could not be read. Pure: it is given a registry or a subscription, and answers a registry or what it holds. It never reads a source or a subscriber's tree, runs no pattern, and knows no `Replica`, `ViewDelta` or `History`. What is sent to a subscription, and how its state is brought up to date, is decided by its callers."
  (:require [sg.flybot.lasagna.sync.path :as path]))

(defn subscriptions
  "Ids of the registry's subscriptions."
  [reg]
  (set (keys (:sg.flybot.lasagna.sync/subs reg))))

(defn ^:no-doc replica? [sub] (= :replica (:mode sub)))

(defn ^:no-doc state-path
  "Where in the registry the canonical state of `:replica` subscription `sub`
   is: the shared one, or that of its own read-set where it is kept apart
   (see `set-apart`)."
  [reg sub]
  (if (contains? (:sg.flybot.lasagna.sync/apart reg) (:reads sub))
    [:sg.flybot.lasagna.sync/apart (:reads sub)]
    [:sg.flybot.lasagna.sync/canonical]))

(defn ^:no-doc unread-at?
  "Could the source not be read at read path `path`, or at a part of it? A
   failure above `path` does not count: `path` is then read on its own (see
   `read-at`)."
  [reg path]
  (boolean (some #(and (<= (count path) (count %)) (path/overlap? path %))
                 (:sg.flybot.lasagna.sync/unread reg))))

(defn ^:no-doc behind?
  "Did the source fail to be read (see `read-source`) where subscription
   `sub` reads? The canonical state is behind there."
  [reg sub]
  (let [unread (:sg.flybot.lasagna.sync/unread reg)]
    (boolean (and (seq unread) (path/affected? (:reads sub) unread)))))

(def ^:no-doc behind-message "Data unavailable: the source could not be read")

(defn ^:no-doc source-read!
  "Throws, as a tree that cannot be read (see `from-tree`), when `sub` is
   `behind?`: a snapshot or digest of the canonical state would be wrong."
  [reg sub]
  (when (behind? reg sub)
    (throw (ex-info behind-message {:sg.flybot.lasagna.sync/unreadable true}))))

(defn ^:no-doc replica-reads
  "The paths the registry's `:replica` subscriptions read."
  [reg]
  (into #{}
        (comp (filter replica?) (mapcat :reads))
        (vals (:sg.flybot.lasagna.sync/subs reg))))

(defn unread?
  "Is part of the registry's `:source` unread, because it could not be
   read (see `registry`)? With `id`, where subscription `id` reads.
   `read-unread` reads it again."
  ([reg] (boolean (seq (:sg.flybot.lasagna.sync/unread reg))))
  ([reg id]
   (if-let [sub (get-in reg [:sg.flybot.lasagna.sync/subs id])]
     (behind? reg sub)
     false)))

(defn unsubscribe
  "Remove subscription `id`. Returns the registry."
  [reg id]
  (update reg :sg.flybot.lasagna.sync/subs dissoc id))

(defn detach
  "Mark subscription `id` as having lost its connection at time `now` (ms).
   It keeps running and recording its history, so the client can resume it
   by subscribing again with its `:version`, until `expire` removes it.
   Returns the registry."
  [reg id now]
  (if (get-in reg [:sg.flybot.lasagna.sync/subs id])
    (assoc-in reg [:sg.flybot.lasagna.sync/subs id :detached-at] now)
    reg))

(defn expire
  "Remove subscriptions detached more than `ttl` ms before `now`. Returns
   the registry."
  [reg now ttl]
  (update reg
          :sg.flybot.lasagna.sync/subs
          (fn [subs]
            (into {}
                  (remove (fn [[_ sub]]
                            (when-let [t (:detached-at sub)]
                              (> (- now t) ttl))))
                  subs))))
