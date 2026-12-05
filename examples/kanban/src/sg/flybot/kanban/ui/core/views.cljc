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
        [:button.link {:on {:click [:members/open]}} "Members"])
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
     (list (header s) (board-view s) (editor s) (members-panel s)))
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

  ;; progress: loading, then a failure to retry, the last flow kept under it
  (def p (assoc s :view :progress))
  (some #{"Loading…"} (texts (app p))) ;=> "Loading…"
  (let [h (app (assoc p :flow-error "Failed to fetch"))]
    [(some #{"Loading…"} (texts h)) (some #{"Try again"} (texts h))])
  ;=> [nil "Try again"]
  )
