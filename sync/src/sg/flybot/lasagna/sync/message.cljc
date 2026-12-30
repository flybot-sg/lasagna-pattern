(ns sg.flybot.lasagna.sync.message
  "The messages between a sync server and its clients, as plain data: when a client message is malformed and how it is then answered, and how snapshots and errors for a subscription are put. Pure: it knows neither the registry nor a replica. It is given a message, or a subscription and what it is to be told, and answers messages. Which message is due, and when, is decided by its callers.")

(defn ^:no-doc snapshot-msg
  [id {:keys [version result]}]
  {:type :snapshot :sub id :version version :result result})

(defn ^:no-doc error-msg [id err] {:type :error :sub id :error err})

(defn ^:no-doc unavailable-msgs
  "What subscription `id` is told when its tree cannot be read: an
   `:unavailable` error, if its client said it sends again what is
   answered so (`:retry true` on subscribe). A client that did not, e.g.
   one built before #51, is told nothing: it would take the error for a
   refusal and drop what it holds. It keeps that, pending changes
   included, and is sent a snapshot at the first `notify` or `commit`
   after the tree builds again (see `catch-up`).

   `:view` subscriptions are sent `:unavailable` either way: an older
   client takes it as the `:exception` it was sent before, and a view
   holds no changes to lose."
  [sub id err]
  (if (:retry? sub) [(error-msg id err)] []))

(defn message-problem
  "Why client message `msg` is malformed, or nil. A message is a map:
   anything else, including a list or other sequence of any length or
   content, is malformed, and is never read as a map. `handle` refuses a
   malformed message with a `:bad-message` error instead of failing on it;
   use it for messages handled elsewhere, e.g. `:change`."
  [msg]
  (if-not (map? msg)
    "a message is a map"
    ;; only now: destructuring reads a sequence as key/value pairs, and
    ;; throws on an odd number of them
    (let [{:keys [type mode scope version retry]} msg]
      (cond (not (keyword? type)) ":type is a keyword"
            (and (= :subscribe type) (not (contains? msg :pattern)))
              "a :subscribe has a :pattern"
            (not (contains? #{nil :view :replica} mode))
              ":mode is :view or :replica"
            (not (or (nil? scope) (sequential? scope)))
              ":scope is a vector of keys"
            (not (or (nil? version) (int? version))) ":version is an integer"
            (not (contains? #{nil true false} retry)) ":retry is a boolean"
            :else nil))))

(defn refusal
  "The answer to client message `msg`, judged as it came, when it is
   malformed (see `message-problem`); nil when it is well formed. `msg` may
   be anything, also what is no map.

   The answer is a server message with a `:bad-message` error: an `:error`,
   whose `:sub` is nil when `msg` is not a map. For a malformed `:change`,
   `change-answer` says which: `:reject`, with the `:change-id`, so that the
   client ends its pending change, where the caller has an accept step; or
   `:error`, as for any other message, where it has none."
  [msg change-answer]
  (when-let [problem (message-problem msg)]
    (let [err {:type :bad-message :message problem}
          sub (when (map? msg) (:sub msg))]
      (if (and (map? msg) (= :change (:type msg)) (= :reject change-answer))
        {:type :reject :sub sub :change-id (:change-id msg) :error err}
        (error-msg sub err)))))
