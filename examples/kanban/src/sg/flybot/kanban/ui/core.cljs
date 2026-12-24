(ns sg.flybot.kanban.ui.core
  "The browser app: the state atom, actions, the pull API client, and the
   board's sync connection.

   The board is a `:replica` subscription over Server-Sent Events. Edits are
   `conn/change!` on the replica: they show at once, are kept in
   `localStorage` while offline, and roll back when the server refuses
   them."
  (:require
   [cljs.reader :as reader]
   [clojure.string :as str]
   [clojure.walk :as walk]
   [cognitect.transit :as t]
   [replicant.dom :as r]
   [sg.flybot.kanban.board :as board]
   [sg.flybot.kanban.ui.core.state :as state]
   [sg.flybot.kanban.ui.core.views :as views]
   [sg.flybot.pullable.remote.sync :as remote-sync]
   [sg.flybot.pullable.remote.sync.sse :as sse]
   [sg.flybot.pullable.sync.connection :as conn]
   [sg.flybot.pullable.sync.lww :as lww]
   [sg.flybot.pullable.sync.store :as store]))

(defonce app (atom state/initial))
(defonce sync-conn (atom nil))

(declare dispatch! refresh-me! board-changed!)

;;=============================================================================
;; Pull API
;;=============================================================================

(defn- pull!
  "POST `pattern` to /api. `on-ok` gets the bindings; `on-error` an error
   map `{:code :reason :status}`."
  [pattern on-ok on-error]
  (-> (js/fetch "/api" #js {:method "POST"
                            :credentials "same-origin"
                            :headers #js {"Content-Type" "application/transit+json"
                                          "Accept" "application/transit+json"}
                            :body (t/write (t/writer :json) {:pattern pattern})})
      (.then (fn [resp]
               (.then (.text resp)
                      (fn [text]
                        (let [body (when (seq text) (t/read (t/reader :json) text))]
                          (if (.-ok resp)
                            (on-ok body)
                            (on-error (assoc (or (first (:errors body)) {:code :unknown})
                                             :status (.-status resp)))))))))
      (.catch (fn [e] (on-error {:code :network :reason (str e) :status 0})))))

(defn- toast! [type message]
  (swap! app state/add-toast type message)
  (let [id (:toast-id @app)]
    (js/setTimeout #(swap! app state/remove-toast id) 5000)))

(defn- api-error! [{:keys [reason code]}]
  (toast! :error (or reason (str "Failed: " (name code)))))

(defn- load-me!
  "Fetch who I am; then `then` with it, or nil when logged out."
  [then]
  (pull! '{:member {:me ?me}}
         (fn [r] (then (get r 'me)))
         (fn [e]
           (if (= 403 (:status e))
             (then nil)
             (then ::unreachable)))))

;;=============================================================================
;; Sync
;;=============================================================================

(def ^:private board-pattern '{:projects ?projects :cards ?cards})

(defn- local [k] (try (js/localStorage.getItem k) (catch :default _ nil)))
(defn- set-local! [k v] (try (js/localStorage.setItem k v) (catch :default _ nil)))

(defn- client-id
  "This browser's client id, kept so that a reload resumes its replica."
  []
  (or (local "kanban/client-id")
      (let [id (str (random-uuid))]
        (set-local! "kanban/client-id" id)
        id)))

(defn- store-prefix [user-id] (str "kanban/" user-id "/"))

(defn- on-board [{:keys [result error]}]
  (if error
    (toast! :error (str "Board: " (:message error (name (:type error :error)))))
    (let [s (swap! app #(-> %
                            (state/board-result result)
                            (assoc :status :ready
                                   :pending (count (:pending (conn/view @sync-conn :board))))))]
      (board-changed!)
      ;; a project I was just added to: learn my role in it
      (when (some #(not (contains? (get-in s [:me :memberships]) (:project/id %)))
                  (get-in s [:board :projects]))
        (refresh-me!)))))

(defn- connect-sync!
  "Connect the board for `user-id`, from what was saved, then from the server."
  [user-id]
  (let [cid (client-id)
        c   (remote-sync/connect (sse/transport "/sync")
                                 {:client-id cid
                                  :replica   (lww/replica (assoc board/layout :actor cid))
                                  :store     (store/local-storage-store (store-prefix user-id))
                                  :on-status (fn [status]
                                               (swap! app assoc :sync status)
                                               (when (= :open status) (refresh-me!)))})]
    (reset! sync-conn c)
    ;; the store loads synchronously: a saved board is here already
    (if (conn/view c :board)
      (conn/listen! c :board on-board)
      (conn/subscribe! c :board board-pattern {:mode :replica :scope [:member]} on-board on-board))))

(defn- change!
  "Edit the board with `f` (on its replica data). Refused edits roll back."
  [f]
  (when-let [c @sync-conn]
    (conn/change! c :board f
                  (fn [{:keys [error]}]
                    (swap! app assoc :pending (count (:pending (conn/view c :board))))
                    (when error
                      (toast! :error (str "Not saved: " (:message error (name (:type error))))))))
    (swap! app assoc :pending (count (:pending (conn/view c :board))))))

;;=============================================================================
;; Actions
;;=============================================================================

(defn- refresh-me! []
  (load-me! #(when (map? %) (swap! app assoc :me %))))

(defn- load-flow!
  "Fetch the selected project's flow. The chart keeps its last render,
   dimmed, until the reply; only the latest request's reply is kept."
  []
  (let [{:keys [project flow-days]} @app]
    (when project
      (let [n (volatile! nil)]
        (swap! app (fn [s] (let [[s m] (state/flow-requested s)] (vreset! n m) s)))
        (pull! {:member {:projects/flow {{:project/id project :days flow-days
                                          :offset (- (.getTimezoneOffset (js/Date.)))} '?f}}}
               #(swap! app state/flow-replied @n (get % 'f) nil)
               #(swap! app state/flow-replied @n nil (or (:reason %) "Could not load progress")))))))

(defn- load-history! [card-id]
  (pull! {:member {:cards/history {{:card/id card-id} '?h}}}
         #(when (= card-id (get-in @app [:editing :id]))
            (swap! app assoc :history (get % 'h)))
         (fn [_])))

(defonce ^:private refresh-timer (atom nil))

(defn- board-changed!
  "The board changed: once things settle, refresh what is read from
   history and shown now, the progress view and an open card's history."
  []
  (some-> @refresh-timer js/clearTimeout)
  (reset! refresh-timer
          (js/setTimeout (fn []
                           (let [s @app]
                             (when (= :progress (:view s)) (load-flow!))
                             (when-let [id (get-in s [:editing :id])] (load-history! id))))
                         1000)))

(defn- load-members! []
  (let [pid (:project @app)]
    (pull! {:member {:members {{:project/id pid} '?ms}}}
           #(swap! app assoc-in [:members :list] (get % 'ms))
           api-error!)))

(defn- member-change! [pattern]
  (pull! pattern (fn [_] (load-members!)) api-error!))

(defn- load-connectors!
  "Fetch the selected project's connectors, with their status, and the
   kinds the server runs, into the settings panel."
  []
  (let [pid (:project @app)]
    (pull! {:member {:connectors {{:project/id pid} '?cs} :connectors/systems '?ss}}
           (fn [r] (when (= pid (:project @app))
                     (swap! app update :settings #(when % (assoc % :connectors (vec (get r 'cs))
                                                                 :systems (vec (get r 'ss)))))))
           api-error!)))

(defn- connector-change!
  "Run a change of connectors; then `then`, and the list again."
  [pattern then]
  (pull! pattern (fn [_] (then) (load-connectors!)) api-error!))

(defn- handle! [[action & args] dom-event node]
  (let [s @app]
    (case action
      :stop  (.stopPropagation dom-event)
      :focus (.focus node)

      :select-project (do (swap! app #(-> % (assoc :project (first args) :adding nil) state/flow-reset))
                          (when (= :progress (:view s)) (load-flow!)))

      ;; progress
      :view        (do (swap! app assoc :view (first args))
                       (when (= :progress (first args)) (load-flow!)))
      :flow/days   (do (swap! app assoc :flow-days (first args) :flow-hover nil :flow-error nil)
                       (load-flow!))
      :flow/hover  (swap! app assoc :flow-hover (first args))
      :flow/retry  (load-flow!)
      ;; one day of the chart is a tab stop; the arrow keys move between days
      :flow/key    (let [[k i] args
                         days (count (get-in s [:flow :days]))
                         j    (case k
                                "ArrowLeft"  (max 0 (dec i))
                                "ArrowRight" (min (dec days) (inc i))
                                "Home"       0
                                "End"        (dec days)
                                nil)]
                     (when j
                       (.preventDefault dom-event)
                       (swap! app assoc :flow-hover j)
                       (some-> dom-event .-target (.closest "svg") (.querySelectorAll ".hit") (aget j) .focus)))
      :flow/table  (swap! app update :flow-table? not)

      ;; drag and drop
      :drag-start (do (set! (.. dom-event -dataTransfer -effectAllowed) "move")
                      (.setData (.-dataTransfer dom-event) "text/plain" (first args))
                      (swap! app assoc :drag (first args)))
      :drag-end   (swap! app assoc :drag nil)
      :drag-over  (.preventDefault dom-event)
      :drop       (let [[lane before-id] args
                        id   (:drag s)
                        lane (or lane (:card/lane (state/card s before-id)))]
                    (.preventDefault dom-event)
                    (.stopPropagation dom-event)
                    (swap! app assoc :drag nil)
                    (when (and id (not= id before-id))
                      (change! #(board/move-card % id lane before-id))))

      ;; adding a card
      :add-card/start  (swap! app assoc :adding {:lane (first args) :title ""})
      :add-card/title  (swap! app assoc-in [:adding :title] (first args))
      :add-card/cancel (swap! app assoc :adding nil)
      :add-card/key    (when (= "Escape" (first args)) (swap! app assoc :adding nil))
      :add-card/submit (let [{:keys [lane title]} (:adding s)
                             title (str/trim (or title ""))]
                         (.preventDefault dom-event)
                         (when (seq title)
                           (change! #(board/add-card % (str (random-uuid)) (:project s) lane title))
                           (swap! app assoc-in [:adding :title] "")))

      ;; editing a card
      :card/open    (do (swap! app #(-> % (state/start-editing (first args)) (assoc :history nil)))
                        (load-history! (first args)))
      :card/close   (swap! app assoc :editing nil :history nil)
      :card/draft   (swap! app assoc-in [:editing (first args)] (second args))
      :card/save    (let [id    (get-in s [:editing :id])
                          attrs (state/edits s)]
                      (.preventDefault dom-event)
                      (when (seq attrs) (change! #(board/edit-card % id attrs)))
                      (swap! app assoc :editing nil))
      :card/archive (do (change! #(board/edit-card % (first args) {:card/archived? true}))
                        (swap! app assoc :editing nil))

      ;; projects
      :project/name   (swap! app assoc :new-project (first args))
      :project/create (do (.preventDefault dom-event)
                          (pull! {:member {:projects {[nil {:project/name (str/trim (:new-project s))}] '?project}}}
                                 (fn [r]
                                   (swap! app assoc :new-project "" :project (:project/id (get r 'project)))
                                   (refresh-me!))
                                 api-error!))

      ;; members
      :members/open     (do (swap! app assoc :members {:list [] :email "" :role :editor})
                            (load-members!))
      :members/close    (swap! app assoc :members nil)
      :members/email    (swap! app assoc-in [:members :email] (first args))
      :members/role     (swap! app assoc-in [:members :role] (keyword (first args)))
      :members/add      (let [{:keys [email role]} (:members s)]
                          (.preventDefault dom-event)
                          (swap! app assoc-in [:members :email] "")
                          (member-change! {:member {:members {[nil {:project/id (:project s)
                                                                    :user/email (str/trim email)
                                                                    :member/role role}] '?_}}}))
      :members/set-role (let [[uid r] args]
                          (member-change! {:member {:members {[{:project/id (:project s) :user/id uid}
                                                               {:member/role (keyword r)}] '?_}}}))
      :members/remove   (member-change! {:member {:members {[{:project/id (:project s) :user/id (first args)} nil] '?_}}})

      ;; settings: the project's name and lanes, its connectors
      :settings/open        (do (swap! app state/open-settings)
                                (load-connectors!))
      :settings/close       (swap! app assoc :settings nil)
      :settings/name        (swap! app assoc-in [:settings :name] (first args))
      :settings/lane-name   (swap! app state/rename-lane (first args) (second args))
      :settings/move-lane   (swap! app state/move-lane (first args) (second args))
      :settings/remove-lane (swap! app state/remove-lane (first args))
      :settings/new-lane    (swap! app assoc-in [:settings :new-lane] (first args))
      :settings/new-lane-key (when (= "Enter" (first args))
                               ;; not the form's submit: Enter adds the lane
                               (.preventDefault dom-event)
                               (swap! app state/add-lane))
      :settings/add-lane    (swap! app state/add-lane)
      :settings/save        (let [pid   (:project s)
                                  edits (state/settings-edits s)]
                              (.preventDefault dom-event)
                              (when (and (seq edits) (not (state/settings-problem s)))
                                (pull! {:member {:projects {[{:project/id pid} edits] '?project}}}
                                       (fn [r]
                                         (let [p (get r 'project)]
                                           (swap! app update :settings
                                                  #(when % (assoc % :name (:project/name p) :lanes (vec (:project/lanes p))))))
                                         (toast! :info "Saved")
                                         ;; new lanes run the connectors again
                                         (when (:project/lanes edits) (load-connectors!)))
                                       api-error!)))
      :connectors/refresh   (load-connectors!)
      :connector/system     (swap! app assoc-in [:settings :adding :system] (keyword (first args)))
      :connector/repo       (swap! app assoc-in [:settings :adding :repo] (first args))
      :connector/add        (let [{:keys [adding systems]} (:settings s)
                                  system (or (:system adding) (first systems))
                                  done   #(swap! app update :settings (fn [st] (some-> st (assoc-in [:adding :pending?] false))))]
                              (.preventDefault dom-event)
                              ;; one at a time: a second click would add the repo twice
                              (when-not (or (:pending? adding) (str/blank? (:repo adding)))
                                (swap! app assoc-in [:settings :adding :pending?] true)
                                (pull! {:member {:connectors {[nil {:project/id       (:project s)
                                                                    :connector/system system
                                                                    :connector/config {:repo (str/trim (:repo adding))}}] '?_}}}
                                       (fn [_]
                                         (done)
                                         (swap! app update :settings (fn [st] (some-> st (assoc-in [:adding :repo] ""))))
                                         (load-connectors!))
                                       (fn [e] (done) (api-error! e)))))
      :connector/edit       (let [c (some #(when (= (first args) (:connector/id %)) %) (get-in s [:settings :connectors]))]
                              (swap! app assoc-in [:settings :editing]
                                     (assoc (state/connector-form (:connector/config c)) :id (first args))))
      :connector/draft      (swap! app assoc-in [:settings :editing (first args)] (second args))
      :connector/cancel     (swap! app assoc-in [:settings :editing] nil)
      :connector/save       (let [{:keys [id] :as form} (get-in s [:settings :editing])
                                  c (some #(when (= id (:connector/id %)) %) (get-in s [:settings :connectors]))]
                              (.preventDefault dom-event)
                              (connector-change! {:member {:connectors {[{:connector/id id}
                                                                         {:connector/config (state/form-config (:connector/config c) form)}] '?_}}}
                                                 #(swap! app assoc-in [:settings :editing] nil)))
      :connector/remove     (when (js/confirm "Remove this connector? Its cards stay on the board.")
                              (connector-change! {:member {:connectors {[{:connector/id (first args)} nil] '?_}}}
                                                 #(toast! :info "Connector removed")))

      :toast/dismiss (swap! app state/remove-toast (first args))

      :logout (let [uid (get-in s [:me :id])]
                (some-> @sync-conn remote-sync/close!)
                ;; what this user's replica held stays with them: forget it
                ;; here, and who they were, so an offline start is no one
                (try (doseq [i (range (dec (.-length js/localStorage)) -1 -1)
                             :let [k (.key js/localStorage i)]
                             :when (and k (.startsWith k (store-prefix uid)))]
                       (.removeItem js/localStorage k))
                     (js/localStorage.removeItem "kanban/last-user")
                     (js/localStorage.removeItem "kanban/last-memberships")
                     (catch :default _ nil))
                (-> (js/fetch "/logout" #js {:method "POST" :credentials "same-origin"})
                    (.finally #(set! (.-location js/window) "/"))))

      (js/console.warn "Unknown action" (pr-str action)))))

(defn- interpolate
  "`:event/value`, `:event/checked` and `:event/key` in an action, from the
   DOM event."
  [action e]
  (walk/postwalk (fn [x]
                   (case x
                     :event/value (some-> e .-target .-value)
                     :event/checked (some-> e .-target .-checked)
                     :event/key   (some-> e .-key)
                     x))
                 action))

(defn dispatch! [{:replicant/keys [dom-event node]} action]
  (handle! (interpolate action dom-event) dom-event node))

;;=============================================================================
;; Start
;;=============================================================================

(defn ^:export render! []
  (when-let [el (js/document.getElementById "app")]
    (r/render el (views/app @app))))

(defn- start! []
  (load-me!
   (fn [me]
     (cond
       (nil? me)
       (swap! app assoc :status :logged-out)

       (= ::unreachable me)
       ;; offline at start: the board saved for the last user, if any
       (if-let [uid (local "kanban/last-user")]
         (do (swap! app assoc :me {:id uid :name "" :memberships (some-> (local "kanban/last-memberships") reader/read-string)})
             (connect-sync! uid))
         (toast! :error "Cannot reach the server"))

       :else
       (do (set-local! "kanban/last-user" (:id me))
           (set-local! "kanban/last-memberships" (pr-str (:memberships me)))
           (swap! app assoc :me me)
           (connect-sync! (:id me)))))))

(defn ^:export init! []
  (r/set-dispatch! dispatch!)
  (add-watch app ::render (fn [_ _ _ _] (render!)))
  (render!)
  (start!))

(defonce _init (init!))
