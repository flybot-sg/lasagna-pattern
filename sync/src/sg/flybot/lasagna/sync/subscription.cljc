(ns sg.flybot.lasagna.sync.subscription
  "What a registry knows of its subscriptions, as plain data: which there are, how one is detached, expires or ends, what they read, where the canonical state of each is kept, and which of them read where the source could not be read. Pure: it is given a registry or a subscription, and answers a registry or what it holds. It never reads a source or a subscriber's tree, runs no pattern, and knows no `Replica`, `ViewDelta` or `History`. What is sent to a subscription, and how its state is brought up to date, is decided by its callers.")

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

(defn unread-reads
  "Those of the paths `unread` (a set, or nil), where the source could not be
   read, that are themselves among the paths `reads` (any collection, or
   nil), as a set. By equality, not overlap: every read path is read on its
   own, and is itself unread when it, or something it needs, cannot be read."
  {:examples {[#{[:posts {:slug "a"}]} #{[:posts]}] #{}
              [#{[:posts {:slug "a"}]} [[:posts {:post/id 1}]]] #{}
              [#{[:posts]} #{[:posts {:post/id 1}]}] #{}
              [#{[:posts {:slug "a"}]} [[:posts {:slug "a"}]]] #{[:posts
                                                                  {:slug "a"}]}
              [#{[:posts] [:name]} #{[:posts] [:users]}] #{[:posts]}
              [nil #{[:posts]}] #{}
              [#{[:posts]} nil] #{}
              [nil nil] #{}}}
  [unread reads]
  (into #{} (filter (set reads)) unread))

(defn ^:no-doc unread-at?
  "Could the source not be read at read path `path` itself? A failure above
   or below `path`, or at another query of the same collection, does not
   count: `path` is read on its own (see `unread-reads`)."
  [reg path]
  (boolean (seq (unread-reads (:sg.flybot.lasagna.sync/unread reg) [path]))))

(defn ^:no-doc behind?
  "Did the source fail to be read (see `read-source`) at a path that
   subscription `sub` itself reads? The canonical state is behind there. A
   query of others that the source refuses does not count, nor does a
   failure above or below a path that can itself be read (see
   `unread-reads`)."
  [reg sub]
  (boolean (seq (unread-reads (:sg.flybot.lasagna.sync/unread reg)
                              (:reads sub)))))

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
   read (see `registry`)? With `id`, a path that subscription `id` itself
   reads: a query of another subscription that the source refuses does not
   count. `read-unread` reads it again."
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
