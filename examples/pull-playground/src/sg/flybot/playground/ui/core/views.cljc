(ns sg.flybot.playground.ui.core.views
  "UI views — defalias components with namespaced props.

   Components receive data via ::keys and dispatch effects directly."
  (:require [sg.flybot.playground.ui.core.views.examples :as examples]
            [sg.flybot.playground.ui.core.views.edn-editor-interactive.editor :as edn]
            [sg.flybot.playground.ui.core.db :as db]
            [clojure.string :as str]
            [replicant.alias :refer [defalias]]
            #?(:cljs [sg.flybot.playground.ui.core.views.edn-editor-interactive :as edn-i])))

;;=============================================================================
;; Helpers
;;=============================================================================

(defn- format-result [v]
  (if (nil? v) "nil" (pr-str v)))

^:rct/test
(comment
  (format-result nil) ;=> "nil"
  (format-result {:a 1}) ;=> "{:a 1}"
  )

(defn- format-result-pretty [v]
  (str/trim (edn/pretty-str v)))

(defn- format-error
  "An error as text: a message as is, a wire error as its code, reason and
   path."
  [e]
  (if (string? e)
    e
    (let [{:keys [code reason path]} e]
      (str (name code) ": " reason
           (when (seq path)
             (str " at " (pr-str path)))))))

^:rct/test
(comment
  (map format-error ["HTTP 500"
                     {:code :validation :reason "bad input"}
                     {:code :schema :reason "invalid" :path [:users :name]}])
  ;=> ["HTTP 500" "validation: bad input" "schema: invalid at [:users :name]"]
  )

;;=============================================================================
;; Icons
;;=============================================================================

(defn- info-hint
  "A circle that shows `text` on hover and on focus."
  [text]
  [:span.info-hint {:tabindex 0
                    :data-tooltip text
                    :on {:click #(.stopPropagation %)}}
   "i"])

(defn- sun-icon []
  [:svg {:width "16" :height "16" :viewBox "0 0 24 24" :fill "none" :stroke "currentColor" :stroke-width "2"}
   [:circle {:cx "12" :cy "12" :r "5"}]
   [:line {:x1 "12" :y1 "1" :x2 "12" :y2 "3"}]
   [:line {:x1 "12" :y1 "21" :x2 "12" :y2 "23"}]
   [:line {:x1 "4.22" :y1 "4.22" :x2 "5.64" :y2 "5.64"}]
   [:line {:x1 "18.36" :y1 "18.36" :x2 "19.78" :y2 "19.78"}]
   [:line {:x1 "1" :y1 "12" :x2 "3" :y2 "12"}]
   [:line {:x1 "21" :y1 "12" :x2 "23" :y2 "12"}]
   [:line {:x1 "4.22" :y1 "19.78" :x2 "5.64" :y2 "18.36"}]
   [:line {:x1 "18.36" :y1 "5.64" :x2 "19.78" :y2 "4.22"}]])

(defn- moon-icon []
  [:svg {:width "16" :height "16" :viewBox "0 0 24 24" :fill "none" :stroke "currentColor" :stroke-width "2"}
   [:path {:d "M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z"}]])

;;=============================================================================
;; Components
;;=============================================================================

(defalias site-header
  [{::keys [db dispatch!]}]
  (let [{:keys [mode]} db]
    [:header.site-header
     [:h1
      [:img.site-logo {:src "/favicon.svg" :alt "Lasagna Pattern" :width 28 :height 28}]
      [:span.title-text "Lasagna Pattern Playground"]]
     [:div.header-right
      [:div.mode-toggle
       [:button {:class (when (= mode :sandbox) "active")
                 :on {:click #(dispatch! {:db   (fn [db] (db/set-mode db :sandbox))
                                          :nav  :sandbox
                                          :pull :init})}}
        "Sandbox"]
       [:button {:class (when (= mode :remote) "active")
                 :on {:click #(dispatch! {:db   (fn [db] (db/set-mode db :remote))
                                          :nav  :remote
                                          :pull :init})}}
        "Remote"]]
      #?(:cljs
         [:button.theme-toggle {:title "Toggle theme"
                                :on {:click #(js/sg.flybot.playground.ui.core.toggle_theme_BANG_)}}
          [:span.show-light (moon-icon)]
          [:span.show-dark (sun-icon)]])]]))

;;-----------------------------------------------------------------------------
;; Mobile Connect Strip (remote mode, <=1024px)
;;-----------------------------------------------------------------------------

(defalias mobile-connect-strip
  [{::keys [server-url schema-loading? schema-error dispatch!]}]
  [:div.mobile-connect-strip
   [:div.connect-row
    [:input {:type "text"
             :value server-url
             :placeholder "https://www.flybot.sg/api"
             :on {:input #(dispatch! {:db (fn [db] (assoc db :server-url (.. % -target -value)))})}}]
    [:button.connect-btn
     {:disabled schema-loading?
      :on {:click #(dispatch! {:db   (fn [db] (assoc db :schema-error nil :data nil :schema nil
                                                     :result nil :errors nil :schema-loading? true))
                               :pull :init})}}
     (if schema-loading? "Connecting..." "Connect")]]
   (when schema-error
     [:div.connect-error schema-error])])

;;-----------------------------------------------------------------------------
;; Data Panel
;;-----------------------------------------------------------------------------

(defalias data-display
  [{::keys [displayed-data displayed-schema schema-error schema-loading? data-view mode dispatch!]}]
  [:div.sandbox-data-section
   [:div.sandbox-header
    [:div.data-view-toggle
     [:button {:class (when (= data-view :data) "active")
               :on {:click #(dispatch! {:db (fn [db] (assoc db :data-view :data))})}}
      (if (= mode :remote) "Sample" "Data")]
     [:button {:class (when (= data-view :schema) "active")
               :on {:click #(dispatch! {:db (fn [db] (assoc db :data-view :schema))})}}
      "Schema"]]
    (when (= mode :sandbox)
      [:button.reset-btn {:on {:click #(dispatch! {:pull :seed})}}
       "Reset"])]
   [:div.sandbox-content
    (cond
      schema-loading?
      [:div.loading "Connecting..."]

      schema-error
      [:div.schema-error schema-error]

      :else
      (let [text (format-result-pretty (if (= data-view :schema) displayed-schema displayed-data))]
        (edn/edn-display {:value text :placeholder "No data"})))]])

(defalias data-panel
  [{::keys [db dispatch!]}]
  (let [{:keys [mode server-url data schema schema-error schema-loading? data-view active-tab]} db]
    [:div.panel.data-panel {:class (when (not= active-tab :data) "mobile-hidden")}
     [:div.panel-header
      [:h2 "Data"]]
     [:div.panel-content
      (when (= mode :remote)
        [:div.remote-sections
         [:div.editor-section.url-section
          [:label "Server URL"
           (info-hint "Connects to a pull-compatible server. flybot.sg is guest-only (read, no mutations).")]
          [:div.url-row
           [:input {:type "text"
                    :value server-url
                    :placeholder "https://www.flybot.sg/api"
                    :on {:input #(dispatch! {:db (fn [db] (assoc db :server-url (.. % -target -value)))})}}]
           [:button.connect-btn
            {:on {:click #(dispatch! {:db   (fn [db] (assoc db :schema-error nil :data nil :schema nil
                                                            :result nil :errors nil :schema-loading? true))
                                      :pull :init})}}
            "Connect"]]]])
      [::data-display
       {::displayed-data data
        ::displayed-schema schema
        ::schema-error schema-error
        ::schema-loading? schema-loading?
        ::data-view data-view
        ::mode mode
        ::dispatch! dispatch!}]]]))

;;-----------------------------------------------------------------------------
;; Pattern + Results Panel
;;-----------------------------------------------------------------------------

(def ^:private pattern-editor-id "pattern-editor")

(defalias pattern-results-panel
  [{::keys [db dispatch!]}]
  (let [{:keys [pattern-text loading? schema autocomplete result errors active-tab]} db]
    [:div.panel.pattern-results-panel {:class (when (not= active-tab :pattern) "mobile-hidden")}
     [:div.pattern-section
      [:div.section-header
       [:label "Pattern"]
       [:button.execute-btn
        {:on {:click #(dispatch! {:db db/set-loading
                                  :pull :pattern})}
         :disabled loading?}
        (if loading? "Executing..." "Execute")]]
      [:div.pattern-editor
       #?(:cljs
          (edn-i/edn-editor
           {:value pattern-text
            :placeholder "Enter a pull pattern, e.g. {:name ?n}"
            :on-change #(dispatch! {:db (fn [db] (assoc db :pattern-text %))})
            :parinfer-mode :indent
            :editor-id pattern-editor-id
            :schema schema
            :hover-tooltips? (some? schema)
            :autocomplete autocomplete
            :on-autocomplete #(dispatch! {:db (fn [db] (db/show-autocomplete db %))})
            :on-autocomplete-hide #(dispatch! {:db db/hide-autocomplete})
            :on-autocomplete-select #(dispatch! {:db (fn [db] (db/select-autocomplete db %))})
            :on-autocomplete-move #(dispatch! {:db (fn [db] (db/move-autocomplete-selection db %))})})
          :clj
          [:textarea {:value pattern-text
                      :placeholder "Enter a pull pattern, e.g. {:name ?n}"}])]
      #?(:cljs
         (when autocomplete
           (edn-i/editor-autocomplete
            {:editor-id pattern-editor-id
             :autocomplete autocomplete
             :on-change #(dispatch! {:db (fn [db] (assoc db :pattern-text %))})
             :on-autocomplete-hide #(dispatch! {:db db/hide-autocomplete})
             :on-autocomplete-select #(dispatch! {:db (fn [db] (db/select-autocomplete db %))})})))]
     [:div.results-section
      [:div.section-header
       [:label "Results"]]
      [:div.results-content
       (cond
         loading?
         [:div.loading "Executing pattern..."]

         (or result (seq errors))
         (cons (when result
                 [:div.result-value.success
                  (edn/highlight-edn (format-result-pretty result))])
               (for [e errors]
                 [:div.result-value.error (format-error e)]))

         :else
         [:div.result-value.empty "Enter a pattern and data, then click Execute"])]]
     [:div.syntax-section
      [:div.section-header
       [:label "Syntax Reference"]]
      [:div.syntax-list
       (for [{:keys [syntax description]} examples/syntax-reference]
         [:div.syntax-item {:replicant/key syntax}
          [:code syntax]
          [:span description]])]]]))

;;-----------------------------------------------------------------------------
;; Examples Panel
;;-----------------------------------------------------------------------------

(defalias examples-panel
  [{::keys [mode selected-example active-tab dispatch!]}]
  [:div.panel.examples-panel {:class (when (not= active-tab :examples) "mobile-hidden")}
   [:div.panel-header
    [:h2 "Examples"]]
   [:div.panel-content
    [:ul.example-list
     (for [[idx example] (map-indexed vector (examples/examples-for-mode mode))]
       [:li {:replicant/key idx
             :class (when (= idx selected-example) "active")
             :on {:click #(dispatch!
                           {:db (fn [db]
                                  (-> db
                                      (assoc :pattern-text (:pattern example)
                                             :selected-example idx
                                             :active-tab :pattern)
                                      db/clear-result))})}}
        (:name example)
        (info-hint (:description example))])]]])

;;=============================================================================
;; Footer
;;=============================================================================

(defn site-footer [version]
  (when version
    [:footer.site-footer
     [:div.footer-version (str "v" version)]]))

^:rct/test
(comment
  (site-footer "0.1.0")
  ;=> [:footer.site-footer [:div.footer-version "v0.1.0"]]

  (site-footer nil)
  ;=> nil
  )

;;=============================================================================
;; App Root
;;=============================================================================

(defn app-view [{::keys [db dispatch!]}]
  (let [{:keys [mode server-url schema-loading? schema-error selected-example active-tab version]} db]
    [:div.app-container
     [::site-header {::db db ::dispatch! dispatch!}]
     (when (= mode :remote)
       [::mobile-connect-strip {::server-url server-url
                                ::schema-loading? schema-loading?
                                ::schema-error schema-error
                                ::dispatch! dispatch!}])
     [:nav.mobile-tab-bar
      (for [tab [:pattern :data :examples]]
        [:button.tab-button
         {:replicant/key tab
          :class (when (= tab active-tab) "active")
          :on {:click #(dispatch! {:db (fn [db] (db/set-active-tab db tab))})}}
         (case tab
           :pattern  "Pattern"
           :data     "Data"
           :examples "Examples")])]
     [:div.main-content.with-sidebar
      [::data-panel {::db db ::dispatch! dispatch!}]
      [::pattern-results-panel {::db db ::dispatch! dispatch!}]
      [::examples-panel {::mode mode
                         ::selected-example selected-example
                         ::active-tab active-tab
                         ::dispatch! dispatch!}]]
     (site-footer version)]))

^:rct/test
(comment
  (first (app-view {::db {:mode :sandbox :pattern-text "" :data nil :schema nil
                          :active-tab :pattern}
                    ::dispatch! identity}))
  ;=> :div.app-container
  )
