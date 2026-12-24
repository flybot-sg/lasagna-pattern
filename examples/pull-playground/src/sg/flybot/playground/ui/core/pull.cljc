(ns sg.flybot.playground.ui.core.pull
  "Pull spec definitions — pattern + :then as data.

   Each named operation resolves to {:pattern ... :then ...}.
   :pattern is a pull pattern (data, not string).
   :then is (fn [response] effect-map).

   Pure data — no browser deps, testable on JVM."
  (:require [sg.flybot.playground.ui.core.db :as db]
            [sg.flybot.playground.common.data :as data]
            [sg.flybot.pullable.collection :as coll]
            #?(:clj [clojure.edn :as edn]
               :cljs [cljs.reader :as reader])))

;;=============================================================================
;; Helpers
;;=============================================================================

(defn- read-pattern [s]
  #?(:clj (edn/read-string s)
     :cljs (reader/read-string s)))

(def ^:private read-all-pattern
  "Pull pattern that reads all top-level collections."
  (into {} (map (fn [k] [k (symbol (str "?" (name k)))])) (keys data/default-data)))

(defn- vars->data
  "Convert pull bindings (symbol keys from ?-vars) to keyword-keyed data map."
  [result]
  (into {} (map (fn [[k v]] [(keyword (name k)) v])) result))

(defn- writes?
  "True when a map of `pattern` has a [query value] write key."
  [pattern]
  (boolean (some #(and (map? %) (some coll/write-key? (keys %)))
                 (tree-seq coll? seq pattern))))

;;=============================================================================
;; Resolve
;;=============================================================================

(defn- role-map->schema
  "Wrap a role-keyed schema map into a single Malli hiccup form.
   {:guest [:map ...] :member [:maybe ...]} → [:map [:guest [:map ...]] [:member [:maybe ...]]]"
  [m]
  (when (map? m)
    (into [:map] (map (fn [[k v]] [k v])) m)))

^:rct/test
(comment
  ;; wraps role-keyed map into [:map ...] form
  (let [result (role-map->schema {:guest [:map [:posts :any]]
                                  :member [:maybe [:map [:me :any]]]})]
    [(first result) (set (rest result))])
  ;=> [:map #{[:guest [:map [:posts :any]]] [:member [:maybe [:map [:me :any]]]]}]

  (role-map->schema nil)
  ;=> nil
  nil)

(defn resolve-pull
  "Resolve a named pull operation to {:pattern ... :then ...}.
   :pattern is data (already parsed). :then receives response, returns effect map.
   Returns {:error msg} for parse failures."
  [op db]
  (case op
    :init
    (case (:mode db)
      :remote
      {:fetch (str (:server-url db) "/_schema")
       :then (fn [r] {:db #(db/set-remote-init % (update r :schema role-map->schema))})}

      ;; :sandbox (default)
      {:pattern (assoc read-all-pattern :schema '?s)
       :then (fn [r]
               (let [schema-data (get r 's)]
                 {:db #(-> %
                           (db/set-data (vars->data (dissoc r 's)))
                           (db/set-schema (:schema schema-data)))}))})

    :pattern
    (let [text (:pattern-text db)]
      (if (or (nil? text) (re-matches #"\s*" text))
        {:error "Enter a pattern to execute"}
        (try
          (let [pattern (read-pattern text)
                refresh? (and (= :sandbox (:mode db)) (writes? pattern))]
            {:pattern pattern
             :then (fn [result]
                     (cond-> {:db #(db/set-result % result)}
                       refresh? (assoc :pull :data)))})
          (catch #?(:clj Exception :cljs :default) e
            {:error (str "Parse error: " #?(:clj (.getMessage e) :cljs (.-message e)))}))))

    :data
    {:pattern read-all-pattern
     :then (fn [r] {:db #(db/set-data % (vars->data r))})}

    :schema
    {:pattern '{:schema ?s}
     :then (fn [r]
             (let [schema-data (get r 's)]
               {:db #(db/set-schema % (:schema schema-data))}))}

    :seed
    {:pattern '{:seed {[nil {}] ?_}}
     :then (fn [_] {:db db/clear-result
                    :pull :data})}

    nil))

^:rct/test
(comment
  ;; :init sandbox — pattern includes data collections and schema
  (let [p (:pattern (resolve-pull :init {:mode :sandbox}))]
    [(contains? p :users) (contains? p :schema)])
  ;=> [true true]

  ;; :init remote — returns :fetch spec pointing to _schema endpoint
  (let [spec (resolve-pull :init {:mode :remote :server-url "http://localhost:8081/api"})]
    [(:fetch spec) (fn? (:then spec))])
  ;=> ["http://localhost:8081/api/_schema" true]

  ;; :pattern resolves user's text into data
  (:pattern (resolve-pull :pattern {:pattern-text "{:config ?cfg}"}))
  ;=> '{:config ?cfg}

  ;; :pattern write in sandbox mode: :then also refreshes the data panel
  (let [write "{:users {[nil {:name \"Dave\"}] {:id ?id}}}"]
    (map #(:pull ((:then (resolve-pull :pattern (assoc % :pattern-text write))) '{id 4}))
         [{:mode :sandbox} {:mode :remote}]))
  ;=> [:data nil]

  ;; a read does not refresh it
  (:pull ((:then (resolve-pull :pattern {:mode :sandbox :pattern-text "{:config ?cfg}"})) {}))
  ;=> nil

  ;; :pattern empty text returns error
  (:error (resolve-pull :pattern {:pattern-text ""}))
  ;=> "Enter a pattern to execute"

  (:error (resolve-pull :pattern {:pattern-text "   "}))
  ;=> "Enter a pattern to execute"

  ;; :pattern parse error returns {:error ...}
  (string? (:error (resolve-pull :pattern {:pattern-text "{invalid"})))
  ;=> true

  ;; :seed chains to :data fetch
  (:pull ((:then (resolve-pull :seed {})) nil))
  ;=> :data
  nil)
