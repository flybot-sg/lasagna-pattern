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
   :settings nil        ; the settings panel, see `open-settings`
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

^:rct/test
(comment
  (def s (board-result initial {'projects [{:project/id "b" :project/name "Beta" :project/lanes board/default-lanes}
                                           {:project/id "a" :project/name "Alpha" :project/lanes board/default-lanes}]
                                'cards [{:card/id "c1" :card/project "a" :card/title "One" :card/lane :todo :card/rank "V"
                                         :card/tags #{"ui"}}
                                        {:card/id "c2" :card/project "b" :card/title "Two" :card/lane :todo :card/rank "V"}]}))
  ;; the first project by name is selected
  (:project s) ;=> "a"

  ;; a selection that is still there is kept
  (:project (board-result (assoc s :project "b") {'projects (get-in s [:board :projects]) 'cards []})) ;=> "b"
  )

(defn current-project [state]
  (some #(when (= (:project state) (:project/id %)) %) (get-in state [:board :projects])))

^:rct/test
(comment
  (:project/name (current-project s)) ;=> "Alpha"
  )

(defn role
  "My role in the selected project."
  [state]
  (get-in state [:me :memberships (:project state)]))

(defn can-edit? [state] (contains? #{:editor :admin} (role state)))
(defn admin? [state] (= :admin (role state)))

^:rct/test
(comment
  (can-edit? (assoc s :me {:memberships {"a" :viewer}})) ;=> false
  (can-edit? (assoc s :me {:memberships {"a" :editor}})) ;=> true
  )

(defn lanes
  "The selected project's lanes, each with its cards in order."
  [state]
  (let [cards   (get-in state [:board :cards])
        project (current-project state)]
    (for [lane (:project/lanes project)]
      (assoc lane :cards (board/lane-cards cards project (:lane/id lane))))))

^:rct/test
(comment
  (mapv (juxt :lane/id (comp count :cards)) (lanes s))
  ;=> [[:backlog 0] [:todo 1] [:doing 0] [:review 0] [:done 0]]
  )

(defn card [state id]
  (some #(when (= id (:card/id %)) %) (get-in state [:board :cards])))

(defn start-editing [state id]
  (let [c (card state id)]
    (assoc state :editing {:id    id
                           :title (:card/title c)
                           :body  (or (:card/body c) "")
                           :tags  (str/join ", " (sort (:card/tags c)))})))

^:rct/test
(comment
  (:editing (start-editing s "c1")) ;=> {:id "c1" :title "One" :body "" :tags "ui"}
  )

(defn edits
  "The attributes the card editor changes, nil for ones it removes."
  [state]
  (let [{:keys [id title body tags]} (:editing state)
        c (card state id)
        attrs {:card/title (str/trim title)
               :card/body  (when-not (str/blank? body) body)
               :card/tags  (not-empty (board/parse-tags tags))}]
    (into {} (remove (fn [[k v]] (= v (get c k)))) attrs)))

^:rct/test
(comment
  (edits (-> (start-editing s "c1") (update :editing assoc :title " One " :tags "ui, api")))
  ;=> {:card/tags #{"ui" "api"}}
  (edits (-> (start-editing s "c1") (update :editing assoc :tags "")))
  ;=> {:card/tags nil}
  )

;;=============================================================================
;; Settings: the project's name and lanes, its connectors
;;=============================================================================

(defn open-settings
  "Open the settings panel on the selected project: a draft of its name and
   lanes, and its connectors once loaded."
  [state]
  (let [p (current-project state)]
    (assoc state :settings {:name       (or (:project/name p) "")
                            :lanes      (vec (:project/lanes p))
                            :new-lane   ""
                            :connectors nil       ; loaded: [connector ...]
                            :systems    []        ; the kinds the server runs
                            :adding     {:system nil :repo "" :pending? false}
                            :editing    nil})))   ; {:id :repo :import-label :done-closes?}

^:rct/test
(comment
  ;; settings: a draft of the name and lanes
  (def t (-> s
             (assoc-in [:board :cards 2] {:card/id "c3" :card/project "a" :card/title "Old" :card/lane :old
                                          :card/rank "V" :card/archived? true})
             open-settings))
  (get-in t [:settings :name]) ;=> "Alpha"
  )

(def ^:private max-lane-id
  "GitHub's labels are 50 characters at most, and a lane's is `lane:<id>`."
  45)

(defn lane-id-for
  "The id of a new lane named `lane-name`, from its name, none of `taken`,
   and short enough for its GitHub label. Ids never change after: GitHub's
   lane labels name lanes by id."
  [taken lane-name]
  (let [slug (-> (str/lower-case (str/trim lane-name))
                 (str/replace #"[^a-z0-9]+" "-")
                 (str/replace #"^-+|-+$" ""))
        base (cond
               (str/blank? slug)        "lane"
               (re-find #"^[0-9]" slug) (str "lane-" slug)
               :else                    slug)
        fit  (fn [suffix]
               (str (str/replace (subs base 0 (min (count base) (- max-lane-id (count suffix)))) #"-+$" "")
                    suffix))]
    (first (remove (set taken) (map #(keyword (fit (if (= 1 %) "" (str "-" %)))) (iterate inc 1))))))

^:rct/test
(comment
  (def ids (map :lane/id board/default-lanes))
  (lane-id-for ids "In QA!") ;=> :in-qa
  (lane-id-for ids " Doing ") ;=> :doing-2
  (lane-id-for ids "完成") ;=> :lane
  (lane-id-for ids "2nd pass") ;=> :lane-2nd-pass
  ;; short enough for its label, `lane:<id>`, suffix and all
  (count (name (lane-id-for [] (apply str (repeat 40 "ab"))))) ;=> 45
  (let [long (apply str (repeat 45 "a"))]
    (name (lane-id-for [(keyword long)] long)))
  ;=> "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-2"
  )

(defn- used-lane-ids
  "Lane ids a new lane must not take: the draft's, the project's, and any a
   card of the project is in, archived ones too. A lane removed earlier
   keeps its cards and its GitHub label; a new lane with its id would take
   them back."
  [state]
  (let [pid (:project state)]
    (-> #{}
        (into (map :lane/id) (get-in state [:settings :lanes]))
        (into (map :lane/id) (:project/lanes (current-project state)))
        (into (keep #(when (= pid (:card/project %)) (:card/lane %))) (get-in state [:board :cards])))))

(defn add-lane
  "Add the lane named in the draft's `:new-lane` at the end."
  [state]
  (let [n (str/trim (get-in state [:settings :new-lane] ""))]
    (if (str/blank? n)
      state
      (-> state
          (update-in [:settings :lanes] conj {:lane/id (lane-id-for (used-lane-ids state) n) :lane/name n})
          (assoc-in [:settings :new-lane] "")))))

^:rct/test
(comment
  ;; a lane removed earlier, whose archived card is still there, keeps its id
  (-> t (assoc-in [:settings :lanes] [{:lane/id :todo :lane/name "To do"}])
      (assoc-in [:settings :new-lane] "Old") add-lane
      (get-in [:settings :lanes 1 :lane/id]))
  ;=> :old-2
  )

(defn rename-lane [state i lane-name]
  (assoc-in state [:settings :lanes i :lane/name] lane-name))

(defn move-lane
  "Move lane `i` of the draft by `delta` places, within bounds."
  [state i delta]
  (let [lanes (get-in state [:settings :lanes])
        j     (+ i delta)]
    (if (and (< -1 i (count lanes)) (< -1 j (count lanes)))
      (assoc-in state [:settings :lanes] (assoc lanes i (lanes j) j (lanes i)))
      state)))

(defn remove-lane [state i]
  (update-in state [:settings :lanes] #(into (subvec % 0 i) (subvec % (inc i)))))

(defn lane-counts
  "`{lane-id n}`: unarchived cards of the selected project in each lane, as
   the server counts them when a lane is removed."
  [state]
  (let [pid (:project state)]
    (frequencies (keep #(when (and (= pid (:card/project %)) (not (:card/archived? %))) (:card/lane %))
                       (get-in state [:board :cards])))))

^:rct/test
(comment
  (lane-counts t) ;=> {:todo 1}
  )

(defn settings-problem
  "Why the draft's name and lanes cannot be saved, or nil."
  [state]
  (let [{:keys [name lanes]} (:settings state)]
    (cond
      (str/blank? name)                                  "The project needs a name"
      (< 100 (count (str/trim name)))                    "The name is too long: 100 characters at most"
      (empty? lanes)                                     "The project needs a lane"
      (< 12 (count lanes))                               "12 lanes at most"
      (some (comp str/blank? :lane/name) lanes)          "Every lane needs a name"
      (some #(< 40 (count (str/trim (:lane/name %)))) lanes) "Lane names are 40 characters at most")))

^:rct/test
(comment
  (settings-problem t) ;=> nil
  (settings-problem (assoc-in t [:settings :lanes] [])) ;=> "The project needs a lane"
  (settings-problem (rename-lane t 0 " ")) ;=> "Every lane needs a name"
  (settings-problem (assoc-in t [:settings :name] "")) ;=> "The project needs a name"
  )

(defn settings-edits
  "What the draft changes of the project: `:project/name` and
   `:project/lanes`, those that differ."
  [state]
  (let [p     (current-project state)
        {:keys [name lanes]} (:settings state)
        lanes (mapv #(update % :lane/name str/trim) lanes)]
    (cond-> {}
      (not= (str/trim name) (:project/name p)) (assoc :project/name (str/trim name))
      (not= lanes (:project/lanes p))          (assoc :project/lanes lanes))))

^:rct/test
(comment
  (settings-edits t) ;=> {}

  ;; a lane added, renamed, moved, moved out of bounds, and one removed
  (let [t (-> t
              (assoc-in [:settings :name] " Alpha 2 ")
              (assoc-in [:settings :new-lane] "QA")
              add-lane
              (rename-lane 1 "Next ")
              (move-lane 1 -1)
              (move-lane 0 -1)
              (remove-lane 2))]
    [(get-in t [:settings :new-lane]) (settings-edits t)])
  ;=> ["" {:project/name "Alpha 2"
  ;        :project/lanes [{:lane/id :todo :lane/name "Next"} {:lane/id :backlog :lane/name "Backlog"}
  ;                        {:lane/id :review :lane/name "Review"} {:lane/id :done :lane/name "Done"}
  ;                        {:lane/id :qa :lane/name "QA"}]}]
  )

(defn connector-form
  "A connector's config as the form edits it (GitHub's)."
  [config]
  {:repo         (or (:repo config) "")
   :import-label (or (:import-label config) "")
   :import-open? (true? (:import-open? config))
   :done-closes? (not (false? (:done-closes? config)))})

^:rct/test
(comment
  (connector-form {:repo "o/r"}) ;=> {:repo "o/r" :import-label "" :import-open? false :done-closes? true}
  )

(defn form-config
  "`config` with the form's values; a blank import label, importing open
   issues (off by default), or closing issues (on by default), is left to
   the default."
  [config {:keys [repo import-label import-open? done-closes?]}]
  (cond-> (assoc (dissoc config :import-label :import-open? :done-closes?) :repo (str/trim repo))
    (not (str/blank? import-label)) (assoc :import-label (str/trim import-label))
    import-open?                    (assoc :import-open? true)
    (not done-closes?)              (assoc :done-closes? false)))

^:rct/test
(comment
  ;; other keys stay
  (form-config {:repo "o/r" :installation-id 7 :import-label "kb" :import-open? true}
               {:repo " o/s " :import-label "" :import-open? false :done-closes? false})
  ;=> {:repo "o/s" :installation-id 7 :done-closes? false}
  (form-config {:repo "o/r"} (assoc (connector-form {:repo "o/r"}) :import-open? true))
  ;=> {:repo "o/r" :import-open? true}
  )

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

^:rct/test
(comment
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
  )

(defn add-toast [state type message]
  (let [id (inc (:toast-id state))]
    (-> state
        (assoc :toast-id id)
        (update :toasts conj {:id id :type type :message message}))))

(defn remove-toast [state id]
  (update state :toasts (fn [ts] (vec (remove #(= id (:id %)) ts)))))

^:rct/test
(comment
  (-> initial (add-toast :error "x") (add-toast :info "y") (remove-toast 1) :toasts)
  ;=> [{:id 2 :type :info :message "y"}]
  )
