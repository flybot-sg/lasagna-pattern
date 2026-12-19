(ns sg.flybot.playground.ui.core.db
  "Application db — pure db→db updater functions.

   State lives under :app/playground in the app-db atom.
   Each updater takes a db map and returns a new db map.")

;;=============================================================================
;; DB Shape
;;=============================================================================

(def initial-state
  {:mode :sandbox          ; :sandbox | :remote (path-based: /sandbox, /remote)
   :pattern-text ""        ; Pattern editor content
   :result nil             ; Bindings map (symbol → value)
   :errors nil             ; Errors to show: wire error maps or message strings
   :loading? false
   :selected-example nil   ; Index of selected example
   :active-tab :pattern    ; Mobile tab: :pattern | :data | :examples
   ;; Sandbox store (set once at init, stable reference, nil in remote mode)
   :sandbox/store nil
   ;; Mode-agnostic (populated by handle-pull for current mode)
   :data nil               ; Snapshot: {:users [...] :posts [...] :config {...}}
   :schema nil             ; Malli hiccup form for autocomplete/tooltips
   :data-view :data        ; :data | :schema toggle
   ;; Remote mode config
   :server-url "https://www.flybot.sg/api"
   :schema-error nil
   :schema-loading? false
   ;; Autocomplete
   :autocomplete nil       ; {:completions [...] :selected 0 :prefix ":" :x :y}
   :version nil})          ; app version from meta tag

;;=============================================================================
;; Pure Updaters (db → db)
;;=============================================================================

(defn clear-result [db]
  (assoc db :result nil :errors nil))

(defn set-loading [db]
  (assoc db :loading? true :errors nil :result nil))

(defn set-mode [db mode]
  (-> db
      (assoc :mode mode)
      (assoc :result nil :errors nil :selected-example nil)
      (assoc :data nil :schema nil :schema-error nil :schema-loading? false)))

(defn set-result
  "Show `response`: the variables it binds, and the :errors a partial
   success holds next to them."
  [db response]
  (assoc db :loading? false :result (dissoc response :errors) :errors (:errors response)))

(defn set-error
  "Show `errors`, each a wire error map or a message, and no result."
  [db errors]
  (assoc db :loading? false :errors errors :result nil))

(defn set-data [db data]
  (assoc db :data data))

(defn set-active-tab [db tab]
  (assoc db :active-tab tab))

;;=============================================================================
;; Remote mode updaters
;;=============================================================================

(defn set-schema [db schema]
  (assoc db :schema schema :schema-error nil))

(defn set-schema-error [db error]
  (assoc db :schema nil :schema-error error :schema-loading? false))

(defn set-remote-init [db {:keys [schema sample]}]
  (assoc db :schema schema :data sample :schema-error nil :schema-loading? false))

^:rct/test
(comment
  (let [db (set-remote-init {:schema nil :data nil :schema-error "old" :schema-loading? true}
                            {:schema [:map [:name :string]]
                             :sample {:users [{:name "Alice"}]}})]
    [(:schema db) (:data db) (:schema-error db) (:schema-loading? db)])
  ;=> [[:map [:name :string]] {:users [{:name "Alice"}]} nil false]
  nil)

;;=============================================================================
;; Autocomplete updaters
;;=============================================================================

(defn show-autocomplete [db data]
  (assoc db :autocomplete data))

(defn hide-autocomplete [db]
  (assoc db :autocomplete nil))

(defn select-autocomplete [db idx]
  (assoc-in db [:autocomplete :selected] idx))

(defn move-autocomplete-selection [db direction]
  (let [{:keys [completions selected]} (:autocomplete db)
        n (count completions)]
    (assoc-in db [:autocomplete :selected] (mod (+ selected direction) n))))

^:rct/test
(comment
  ;; wraps around from last to first
  (let [db {:autocomplete {:completions [:a :b :c] :selected 2}}]
    (get-in (move-autocomplete-selection db 1) [:autocomplete :selected]))
  ;=> 0
  nil)
