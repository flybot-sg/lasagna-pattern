(ns sg.flybot.kanban.ui.core.views
  "Replicant views: pure functions of the UI state. Event handlers are data,
   action vectors that `ui.core` dispatches; `:event/value` in one stands
   for the value of the input that fired it."
  (:require
   [clojure.string :as str]
   [sg.flybot.kanban.ui.core.chart :as chart]
   [sg.flybot.kanban.ui.core.state :as state]))

(defn- one-decimal [x]
  #?(:cljs (.toFixed x 1)
     :clj  (format "%.1f" (double x))))

(defn duration
  "`ms` for reading: minutes, hours or days, the same on every platform."
  [ms]
  (let [m (/ ms 60000.0)]
    (cond
      (< m 60)        (str (max 1 (Math/round m)) " min")
      (< m (* 60 48)) (str (Math/round (/ m 60)) " h")
      :else           (str (one-decimal (/ (Math/round (/ m 144)) 10.0)) " days"))))

(defn- moment
  "A time in ms, as the reader's local date and time."
  [ms]
  #?(:cljs (.toLocaleString (js/Date. ms) js/undefined #js {:dateStyle "medium" :timeStyle "short"})
     :clj  (str (java.time.Instant/ofEpochMilli ms))))

^:rct/test
(comment
  (duration 30000) ;=> "1 min"
  (duration (* 5 3600000)) ;=> "5 h"
  (duration (* 3 86400000)) ;=> "3.0 days"
  (duration (long (* 2.25 86400000))) ;=> "2.3 days"
  )

(defn- header [{:keys [me sync pending] :as s}]
  [:header.top
   [:div.brand "Kanban"]
   (when-let [projects (seq (get-in s [:board :projects]))]
     [:nav.projects
      (for [{:project/keys [id name]} projects]
        [:button.project {:replicant/key id
                          :class (when (= id (:project s)) "selected")
                          :on {:click [:select-project id]}}
         name])])
   [:div.spacer]
   [:span.status {:class (if (= :open sync) "live" "offline")
                  :title (if (= :open sync) "Changes are saved as you make them"
                             "Offline: changes are kept and sent when the connection is back")}
    (if (= :open sync) "Live" "Offline")
    (when (pos? pending) (str " · " pending " pending"))]
   (when me
     [:div.me
      [:span (:name me)]
      [:button.link {:on {:click [:logout]}} "Log out"]])])

(defn- card-view [s {:card/keys [id title tags body]}]
  (let [editable? (state/can-edit? s)]
    [:article.card {:replicant/key id
                    :class (when (= id (:drag s)) "dragging")
                    :draggable editable?
                    :on (cond-> {:click [:card/open id]}
                          editable? (assoc :dragstart [:drag-start id]
                                           :dragend [:drag-end]
                                           :drop [:drop nil id]))}
     [:div.title title]
     (when (or (seq tags) (seq body))
       [:div.meta
        (for [t (sort tags)] [:span.tag {:replicant/key t} t])
        (when (seq body) [:span.has-body {:title "Has notes"} "≡"])])]))

(defn- add-card [s lane-id]
  (if (= lane-id (get-in s [:adding :lane]))
    [:form.add-card {:on {:submit [:add-card/submit]}}
     [:input {:type "text" :placeholder "Card title"
              :replicant/on-mount [:focus]
              :value (get-in s [:adding :title])
              :on {:input [:add-card/title :event/value]
                   :keydown [:add-card/key :event/key]}}]
     [:div.row
      [:button.primary {:type "submit"} "Add"]
      [:button.link {:type "button" :on {:click [:add-card/cancel]}} "Cancel"]]]
    [:button.add {:on {:click [:add-card/start lane-id]}} "+ Add a card"]))

(defn- lane-view [s {:lane/keys [id name] :keys [cards]}]
  (let [editable? (state/can-edit? s)]
    [:section.lane {:replicant/key id
                    :on (if editable? {:dragover [:drag-over] :drop [:drop id nil]} {})}
     [:h2 name [:span.count (count cards)]]
     [:div.cards
      (for [c cards] (card-view s c))]
     (when editable? (add-card s id))]))

(defn- lane-name [s lane]
  (or (some #(when (= lane (:lane/id %)) (:lane/name %)) (:project/lanes (state/current-project s)))
      (some-> lane name)))

(defn- history [s]
  (when-let [events (seq (:history s))]
    [:div.history
     [:h3 "History"]
     [:ol
      ;; keyed by position: two changes can share a millisecond
      (for [[i {:keys [event lane at by]}] (reverse (map-indexed vector events))]
        [:li {:replicant/key i}
         [:span (case event
                  :created  (str "Created in " (lane-name s lane))
                  :moved    (str "Moved to " (lane-name s lane))
                  :archived "Archived"
                  :restored "Restored"
                  (name event))]
         [:small (str (when by (str by " · ")) (moment at))]])]]))

(defn- editor [s]
  (when-let [{:keys [id title body tags]} (:editing s)]
    (let [editable? (state/can-edit? s)]
      [:div.overlay {:on {:click [:card/close]}}
       [:form.dialog {:on {:submit [:card/save] :click [:stop]}}
        [:label "Title"
         [:input {:type "text" :value title :disabled (not editable?)
                  :on {:input [:card/draft :title :event/value]}}]]
        [:label "Notes"
         [:textarea {:rows 8 :value body :disabled (not editable?)
                     :on {:input [:card/draft :body :event/value]}}]]
        [:label "Tags " [:small "comma-separated"]
         [:input {:type "text" :value tags :disabled (not editable?)
                  :on {:input [:card/draft :tags :event/value]}}]]
        (history s)
        [:div.row
         (when editable? [:button.primary {:type "submit"} "Save"])
         (when editable? [:button.danger {:type "button" :on {:click [:card/archive id]}} "Archive"])
         [:div.spacer]
         [:button.link {:type "button" :on {:click [:card/close]}} "Close"]]]])))

(defn- members-panel [s]
  (when-let [{:keys [list email role]} (:members s)]
    [:div.overlay {:on {:click [:members/close]}}
     [:div.dialog {:on {:click [:stop]}}
      [:h2 "Members of " (:project/name (state/current-project s))]
      [:table.members
       [:tbody
        (for [{:user/keys [id] :as m} list]
          [:tr {:replicant/key id}
           [:td (:user/name m) [:small (:user/email m)]]
           [:td [:select {:value (name (:member/role m))
                          :on {:change [:members/set-role id :event/value]}}
                 (for [o ["viewer" "editor" "admin"]] [:option {:value o} o])]]
           [:td [:button.link {:on {:click [:members/remove id]}} "Remove"]]])]]
      [:form.row {:on {:submit [:members/add]}}
       [:input {:type "email" :placeholder "Email of someone who has logged in" :value email
                :on {:input [:members/email :event/value]}}]
       [:select {:value (name role) :on {:change [:members/role :event/value]}}
        (for [o ["viewer" "editor" "admin"]] [:option {:value o} o])]
       [:button.primary {:type "submit"} "Add"]]
      [:div.row [:div.spacer] [:button.link {:on {:click [:members/close]}} "Close"]]]]))

(defn- cards-text [n] (str n (if (= 1 n) " card" " cards")))

(def ^:private system-names {:github "GitHub"})

(defn- system-name [system] (get system-names system (some-> system name)))

(def ^:private step-names
  {:start     "starting"
   :subscribe "reading the board"
   :reconcile "reconciling"
   :inbound   "taking in a change"
   :outbound  "writing out a change"})

(defn connector-state
  "A connector's status for reading: `[class label details]`."
  [{:keys [running? ready? reconciled-at error]}]
  (let [failing? (and error (or (nil? reconciled-at) (> (:at error 0) reconciled-at)))
        [cls label] (cond (not running?) ["stopped" "Stopped"]
                          failing?       ["failing" "Failing"]   ; its latest step failed
                          (not ready?)   ["starting" "Starting"]
                          :else          ["running" "Running"])]
    [cls label
     (remove nil?
             [(when reconciled-at (str "Last reconciled " (moment reconciled-at)))
              (when error
                (str "Last error" (when-let [st (step-names (:step error))] (str ", " st))
                     (when (:at error) (str ", " (moment (:at error))))
                     ": " (:message error)))])]))

^:rct/test
(comment
  (connector-state {:running? true :ready? true}) ;=> ["running" "Running" []]
  ;; an error since its last reconcile: failing; one before it: running
  (first (connector-state {:running? true :ready? true :reconciled-at 5 :error {:at 9 :message "x"}})) ;=> "failing"
  (first (connector-state {:running? true :ready? true :reconciled-at 9 :error {:at 5 :message "x"}})) ;=> "running"
  (connector-state {:running? false :error {:step :start :message "No App"}})
  ;=> ["stopped" "Stopped" ["Last error, starting: No App"]]
  )

(defn- lanes-editor [s]
  (let [{:keys [lanes new-lane]} (:settings s)
        counts (state/lane-counts s)
        last-i (dec (count lanes))]
    [:fieldset.lanes-edit
     [:legend "Lanes"]
     [:ol
      (for [[i {:lane/keys [id] lane :lane/name}] (map-indexed vector lanes)
            :let [n (get counts id 0)]]
        [:li {:replicant/key id}
         [:input {:type "text" :value lane :aria-label "Lane name" :maxlength 40
                  :on {:input [:settings/lane-name i :event/value]}}]
         [:small.count (cards-text n)]
         [:button.link {:type "button" :title "Move left" :aria-label "Move left" :disabled (zero? i)
                        :on {:click [:settings/move-lane i -1]}} "↑"]
         [:button.link {:type "button" :title "Move right" :aria-label "Move right" :disabled (= i last-i)
                        :on {:click [:settings/move-lane i 1]}} "↓"]
         [:button.link {:type "button" :disabled (pos? n)
                        :title (if (pos? n) (str "It has " (cards-text n) ": move or archive them first") "Remove this lane")
                        :on {:click [:settings/remove-lane i]}}
          "Remove"]])]
     [:div.row
      [:input {:type "text" :placeholder "New lane" :value new-lane :maxlength 40
               :on {:input [:settings/new-lane :event/value] :keydown [:settings/new-lane-key :event/key]}}]
      [:button {:type "button" :disabled (str/blank? new-lane) :on {:click [:settings/add-lane]}} "Add lane"]]
     [:small "A lane with cards can't be removed. Renaming a lane keeps its id, and so its GitHub label."]]))

(defn- connector-fields
  "The fields of a GitHub connector's config form, `form` as
   `state/connector-form` gives it; `prefix` the action to put each in."
  [{:keys [repo import-label import-open? done-closes?]} prefix]
  (list
   [:label "Repository"
    [:input {:type "text" :placeholder "owner/repo" :value repo :on {:input [prefix :repo :event/value]}}]]
   [:label "Import label " [:small "issues with it, or a lane label, become cards (default kanban)"]
    [:input {:type "text" :placeholder "kanban" :value import-label :on {:input [prefix :import-label :event/value]}}]]
   [:label.check
    [:input {:type "checkbox" :checked import-open? :on {:change [prefix :import-open? :event/checked]}}]
    "Import every open issue the repo's owner, members or collaborators opened, labelled or not"]
   [:label.check
    [:input {:type "checkbox" :checked done-closes? :on {:change [prefix :done-closes? :event/checked]}}]
    "Moving a card to Done closes its issue"]))

(defn- connector-view [s {:connector/keys [id system config status]}]
  (let [[cls label details] (connector-state status)
        editing (get-in s [:settings :editing])]
    [:li.connector {:replicant/key id}
     [:div.row
      [:strong (system-name system)]
      [:span (:repo config)]
      [:span.state {:class cls} label]
      [:div.spacer]
      (when (and (= :github system) (not= id (:id editing)))
        [:button.link {:on {:click [:connector/edit id]}} "Edit"])
      [:button.link.danger {:on {:click [:connector/remove id]}} "Remove"]]
     (for [d details] [:small {:replicant/key d} d])
     (when (= id (:id editing))
       [:form.connector-form {:on {:submit [:connector/save]}}
        (connector-fields editing :connector/draft)
        [:div.row
         [:button.primary {:type "submit" :disabled (str/blank? (:repo editing))} "Save"]
         [:button.link {:type "button" :on {:click [:connector/cancel]}} "Cancel"]]])]))

(defn- connectors-editor [s]
  (let [{:keys [connectors systems adding]} (:settings s)
        system (or (:system adding) (first systems))]
    [:fieldset.connectors
     [:legend "Connectors"]
     [:small "A connector mirrors this project's cards to another tracker. Removing one keeps its cards."]
     (cond
       (nil? connectors)   [:p.hint "Loading…"]
       (empty? connectors) [:p.hint "No connectors."]
       :else [:ul (for [c connectors] (connector-view s c))])
     (if (seq systems)
       [:form.row {:on {:submit [:connector/add]}}
        (when (< 1 (count systems))
          [:select {:value (name system) :on {:change [:connector/system :event/value]}}
           (for [sys systems] [:option {:value (name sys)} (system-name sys)])])
        [:input {:type "text" :placeholder "owner/repo" :value (:repo adding)
                 :on {:input [:connector/repo :event/value]}}]
        [:button.primary {:type "submit" :disabled (or (str/blank? (:repo adding)) (:pending? adding))}
         (str "Add " (system-name system) " connector")]]
       [:p.hint "This server runs no kinds of connector. GitHub needs KANBAN_GITHUB_APP."])
     [:div.row [:button.link {:on {:click [:connectors/refresh]}} "Refresh status"]]]))

(defn- settings-panel [s]
  (when-let [{project-name :name} (:settings s)]
    (let [problem (state/settings-problem s)
          edits   (state/settings-edits s)]
      [:div.overlay {:on {:click [:settings/close]}}
       [:div.dialog.settings {:on {:click [:stop]}}
        [:h2 "Settings of " (:project/name (state/current-project s))]
        [:form.settings-form {:on {:submit [:settings/save]}}
         [:label "Name"
          [:input {:type "text" :value project-name :maxlength 100 :on {:input [:settings/name :event/value]}}]]
         (lanes-editor s)
         (when problem [:p.problem problem])
         [:div.row
          [:div.spacer]
          [:button.primary {:type "submit" :disabled (boolean (or problem (empty? edits)))} "Save name and lanes"]]]
        (connectors-editor s)
        [:div.row [:div.spacer] [:button.link {:on {:click [:settings/close]}} "Close"]]]])))

(defn- new-project [s]
  [:form.new-project {:on {:submit [:project/create]}}
   [:input {:type "text" :placeholder "New project name" :value (:new-project s)
            :on {:input [:project/name :event/value]}}]
   [:button {:type "submit" :disabled (str/blank? (:new-project s))} "Create project"]])

(defn- toasts [s]
  [:div.toasts
   (for [{:keys [id type message]} (:toasts s)]
     [:div.toast {:replicant/key id :class (name type) :on {:click [:toast/dismiss id]}} message])])

(defn- stat [label value]
  [:div.stat [:div.label label] [:div.value value]])

(defn- progress-view [s]
  (let [{:keys [flow flow-days flow-loading? flow-hover flow-table? flow-error]} s]
    [:section.progress
     [:div.filters
      (for [d [14 30 90]]
        [:button.range {:replicant/key d :class (when (= d flow-days) "selected")
                        :on {:click [:flow/days d]}}
         (str "Last " d " days")])]
     (when flow-error
       [:div.notice
        [:span flow-error]
        [:button.link {:on {:click [:flow/retry]}} "Try again"]])
     (when-not (or flow flow-error)
       [:p.loading "Loading…"])
     (when flow
       [:div {:class (when flow-loading? "refreshing")}
        [:div.stats
         (stat "Done in the last 7 days" (str (:done-recently flow)))
         (stat "Median lead time" (if-let [ms (:lead-time-ms flow)] (duration ms) "–"))
         (stat "In progress" (str (:in-progress flow)))]
        [:div.chart-card
         [:h3 "Cards per lane, at the end of each day"]
         (chart/legend (:lanes flow))
         (chart/chart flow flow-hover)
         [:button.link {:on {:click [:flow/table]}} (if flow-table? "Hide table" "Show table")]
         (when flow-table? (chart/table flow))]])]))

(defn- board-view [s]
  (let [project (state/current-project s)]
    [:main
     [:div.toolbar
      (when project
        [:div.tabs
         [:button.tab {:class (when (= :board (:view s)) "selected") :on {:click [:view :board]}} "Board"]
         [:button.tab {:class (when (= :progress (:view s)) "selected") :on {:click [:view :progress]}} "Progress"]])
      (when project
        [:span.role (some-> (state/role s) name)])
      (when (state/admin? s)
        (list [:button.link {:replicant/key "members" :on {:click [:members/open]}} "Members"]
              [:button.link {:replicant/key "settings" :on {:click [:settings/open]}} "Settings"]))
      [:div.spacer]
      (new-project s)]
     (cond
       (and project (= :progress (:view s)))
       (progress-view s)

       project
       [:div.board
        (for [lane (state/lanes s)] (lane-view s lane))]

       :else
       [:div.empty
        [:p "No projects yet. Create one, or ask a project's admin to add you."]])]))

(defn app [s]
  [:div.app
   (case (:status s)
     :loading    [:p.loading "Loading…"]
     :logged-out [:div.login
                  [:h1 "Kanban"]
                  [:p "Plans and progress of your projects, live and offline."]
                  [:a.primary.button {:href "/oauth2/google"} "Log in with Google"]]
     (list (header s) (board-view s) (editor s) (members-panel s) (settings-panel s)))
   (toasts s)])

^:rct/test
(comment
  (require '[sg.flybot.kanban.board :as board])
  (def s (-> state/initial
             (assoc :status :ready :me {:name "Ann" :memberships {"a" :editor}})
             (state/board-result {'projects [{:project/id "a" :project/name "Alpha" :project/lanes board/default-lanes}]
                                  'cards [{:card/id "c1" :card/project "a" :card/title "One" :card/lane :todo :card/rank "V"}]})))
  (defn texts [h] (filter string? (tree-seq coll? seq h)))
  (some #{"One"} (texts (app s))) ;=> "One"
  (some #{"+ Add a card"} (texts (app s))) ;=> "+ Add a card"
  ;; a viewer cannot add cards
  (some #{"+ Add a card"} (texts (app (assoc-in s [:me :memberships "a"] :viewer)))) ;=> nil
  (some #{"Log in with Google"} (texts (app (assoc s :status :logged-out)))) ;=> "Log in with Google"

  ;; history entries in the same millisecond keep apart
  (defn keys-of [h tag] (keep #(when (and (vector? %) (= tag (first %))) (:replicant/key (second %)))
                              (tree-seq coll? seq h)))
  (let [h (app (assoc s :editing {:id "c1" :title "" :body "" :tags ""}
                      :history [{:event :created :lane :todo :at 1 :by "Ann"}
                                {:event :moved :lane :doing :at 2 :by "Ann"}
                                {:event :moved :lane :done :at 2 :by "Bob"}]))]
    (count (distinct (keys-of h :li))))
  ;=> 3

  ;; settings: for admins; a lane with cards says so and stays
  (some #{"Settings"} (texts (app s))) ;=> nil
  (def a (-> s (assoc-in [:me :memberships "a"] :admin)))
  (some #{"Settings"} (texts (app a))) ;=> "Settings"
  (let [h (app (state/open-settings a))]
    [(some #{"1 card"} (texts h)) (some #{"Loading…"} (texts h))])
  ;=> ["1 card" "Loading…"]
  (some #{"This server runs no kinds of connector. GitHub needs KANBAN_GITHUB_APP."}
        (texts (app (-> (state/open-settings a) (assoc-in [:settings :connectors] [])))))
  ;=> "This server runs no kinds of connector. GitHub needs KANBAN_GITHUB_APP."
  (let [h (app (-> (state/open-settings a)
                   (update :settings assoc :systems [:github]
                           :connectors [{:connector/id "k1" :connector/system :github :connector/config {:repo "o/r"}
                                         :connector/status {:running? true :ready? true}}])))]
    [(some #{"o/r"} (texts h)) (some #{"Running"} (texts h)) (some #{"Add GitHub connector"} (texts h))])
  ;=> ["o/r" "Running" "Add GitHub connector"]

  ;; progress: loading, then a failure to retry, the last flow kept under it
  (def p (assoc s :view :progress))
  (some #{"Loading…"} (texts (app p))) ;=> "Loading…"
  (let [h (app (assoc p :flow-error "Failed to fetch"))]
    [(some #{"Loading…"} (texts h)) (some #{"Try again"} (texts h))])
  ;=> [nil "Try again"]
  )
