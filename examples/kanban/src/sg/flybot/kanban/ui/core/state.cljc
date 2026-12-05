(ns sg.flybot.kanban.ui.core.state
  "The app's UI state, and pure functions on it. The board itself (projects
   and cards) is the sync replica's result, kept here as `:board`."
  (:require
   [clojure.string :as str]
   [sg.flybot.kanban.board :as board]))

(def initial
  {:status   :loading   ; :loading, :ready, :logged-out
   :me       nil        ; {:id :name :email :memberships {project-id role}}
   :sync     :closed    ; :open or :closed
   :pending  0          ; changes not yet acked
   :board    nil        ; {:projects [...] :cards [...]}
   :project  nil        ; the selected project id
   :drag     nil        ; the id of the card being dragged
   :adding   nil        ; {:lane l :title s}: a card being added
   :editing  nil        ; {:id id :title :body :tags}: a card being edited
   :new-project ""
   :members  nil        ; {:project p :list [...] :email "" :role :editor}: the members panel
   :view     :board     ; :board or :progress
   :flow     nil        ; the selected project's flow (see `progress/flow` on the server)
   :flow-days 30
   :flow-loading? false
   :flow-request 0      ; the latest flow request; only its reply is kept
   :flow-error nil      ; why the latest flow request gave nothing
   :flow-hover nil      ; the hovered day's index
   :flow-table? false
   :history  nil        ; the edited card's events
   :toasts   []
   :toast-id 0})

(defn board-result
  "Keep a board result of the sync subscription."
  [state {:syms [projects cards]}]
  (let [projects (vec (sort-by :project/name projects))
        state    (assoc state :board {:projects projects :cards (vec cards)})]
    (if (some #(= (:project state) (:project/id %)) projects)
      state
      (assoc state :project (:project/id (first projects))))))

(defn current-project [state]
  (some #(when (= (:project state) (:project/id %)) %) (get-in state [:board :projects])))

(defn role
  "My role in the selected project."
  [state]
  (get-in state [:me :memberships (:project state)]))

(defn can-edit? [state] (contains? #{:editor :admin} (role state)))
(defn admin? [state] (= :admin (role state)))

(defn lanes
  "The selected project's lanes, each with its cards in order."
  [state]
  (let [cards   (get-in state [:board :cards])
        project (current-project state)]
    (for [lane (:project/lanes project)]
      (assoc lane :cards (board/lane-cards cards project (:lane/id lane))))))

(defn card [state id]
  (some #(when (= id (:card/id %)) %) (get-in state [:board :cards])))

(defn start-editing [state id]
  (let [c (card state id)]
    (assoc state :editing {:id    id
                           :title (:card/title c)
                           :body  (or (:card/body c) "")
                           :tags  (str/join ", " (sort (:card/tags c)))})))

(defn edits
  "The attributes the card editor changes, nil for ones it removes."
  [state]
  (let [{:keys [id title body tags]} (:editing state)
        c (card state id)
        attrs {:card/title (str/trim title)
               :card/body  (when-not (str/blank? body) body)
               :card/tags  (not-empty (board/parse-tags tags))}]
    (into {} (remove (fn [[k v]] (= v (get c k)))) attrs)))

(defn flow-requested
  "A new flow request: returns the state and the request's number."
  [state]
  (let [n (inc (:flow-request state))]
    [(assoc state :flow-request n :flow-loading? true) n]))

(defn flow-reset
  "Another project selected: forget the flow, and let no reply to an
   earlier request count, though it is still the latest."
  [state]
  (-> state
      (update :flow-request inc)
      (assoc :flow nil :flow-error nil :flow-hover nil :flow-loading? false)))

(defn flow-replied
  "The reply to flow request `n`: the flow, or nil with `error`. A reply to
   any request but the latest is dropped, so an older one arriving last
   cannot overwrite a newer one."
  [state n flow error]
  (if (not= n (:flow-request state))
    state
    (cond-> (assoc state :flow-loading? false)
      flow       (assoc :flow flow :flow-error nil)
      (nil? flow) (assoc :flow-error (or error "Progress is not available for this project")))))

(defn add-toast [state type message]
  (let [id (inc (:toast-id state))]
    (-> state
        (assoc :toast-id id)
        (update :toasts conj {:id id :type type :message message}))))

(defn remove-toast [state id]
  (update state :toasts (fn [ts] (vec (remove #(= id (:id %)) ts)))))

^:rct/test
(comment
  (def s (board-result initial {'projects [{:project/id "b" :project/name "Beta" :project/lanes board/default-lanes}
                                           {:project/id "a" :project/name "Alpha" :project/lanes board/default-lanes}]
                                'cards [{:card/id "c1" :card/project "a" :card/title "One" :card/lane :todo :card/rank "V"
                                         :card/tags #{"ui"}}
                                        {:card/id "c2" :card/project "b" :card/title "Two" :card/lane :todo :card/rank "V"}]}))
  ;; the first project by name is selected
  (:project s) ;=> "a"
  (:project/name (current-project s)) ;=> "Alpha"
  (mapv (juxt :lane/id (comp count :cards)) (lanes s))
  ;=> [[:backlog 0] [:todo 1] [:doing 0] [:review 0] [:done 0]]

  ;; a selection that is still there is kept
  (:project (board-result (assoc s :project "b") {'projects (get-in s [:board :projects]) 'cards []})) ;=> "b"

  (can-edit? (assoc s :me {:memberships {"a" :viewer}})) ;=> false
  (can-edit? (assoc s :me {:memberships {"a" :editor}})) ;=> true

  (:editing (start-editing s "c1")) ;=> {:id "c1" :title "One" :body "" :tags "ui"}
  (edits (-> (start-editing s "c1") (update :editing assoc :title " One " :tags "ui, api")))
  ;=> {:card/tags #{"ui" "api"}}
  (edits (-> (start-editing s "c1") (update :editing assoc :tags "")))
  ;=> {:card/tags nil}

  ;; two flow requests in flight: only the latest's reply counts
  (let [[s a] (flow-requested initial)
        [s b] (flow-requested s)
        s     (flow-replied s b {:days [:new]} nil)
        s     (flow-replied s a {:days [:old]} nil)]
    [(:flow s) (:flow-loading? s)])
  ;=> [{:days [:new]} false]
  ;; still loading until the latest replies
  (let [[s a] (flow-requested initial)
        [s _] (flow-requested s)]
    (:flow-loading? (flow-replied s a {:days [:old]} nil)))
  ;=> true
  ;; a reply for the project selected before: dropped
  (let [[s a] (flow-requested initial)
        s     (flow-reset s)]
    (:flow (flow-replied s a {:days [:other-project]} nil)))
  ;=> nil
  ;; nothing back, or a failure: an error to show, the last flow kept
  (let [[s n] (flow-requested (assoc initial :flow {:days [:kept]}))]
    ((juxt :flow :flow-error) (flow-replied s n nil nil)))
  ;=> [{:days [:kept]} "Progress is not available for this project"]
  (let [[s n] (flow-requested initial)]
    (:flow-error (flow-replied s n nil "Failed to fetch")))
  ;=> "Failed to fetch"

  (-> initial (add-toast :error "x") (add-toast :info "y") (remove-toast 1) :toasts)
  ;=> [{:id 2 :type :info :message "y"}]
  )
