(ns sg.flybot.kanban.server.system.progress
  "Progress, read from Datahike's history: the plan is the lanes, and the
   progress is cards moving through them.

   - `card-history`: a card's life, event by event, with who and when.
   - `project-flow`: how many cards each lane held at the end of each day
     (a cumulative flow), plus throughput, lead time and work in progress.

   The arithmetic is pure, on per-card timelines (`timelines`), so it is
   tested with made-up times; `card-history` and `project-flow` read the
   timelines from the database."
  (:require
   [clojure.string :as str]
   [datahike.api :as d]
   [sg.flybot.kanban.board :as board]
   [sg.flybot.kanban.server.system.db :as db])
  (:import
   [java.time Instant LocalDate ZoneOffset]))

;;=============================================================================
;; Timelines from history
;;=============================================================================

(defn- ms [^java.util.Date inst] (.getTime inst))

(defn- card-writers
  "`(fn [card-id tx] user-id)`: who card `card-id` says made transaction
   `tx`, its `:card/updated-by` as of `tx`. For transactions made before
   `:tx/by` was recorded, when every card write set `:card/updated-by` to
   its author; Datahike keeps no datom for an unchanged value, so a second
   edit by the same user is found as of, not in, its transaction."
  [db card-ids]
  (let [by-card (->> (d/q '[:find ?id ?tx ?u
                            :in $ [?id ...]
                            :where [?c :card/id ?id] [?c :card/updated-by ?u ?tx true]]
                          (d/history db) (seq card-ids))
                     (group-by first)
                     (into {} (map (fn [[id rows]] [id (sort-by first (map rest rows))]))))]
    (fn [card-id tx]
      (second (last (take-while #(<= (compare (first %) tx) 0) (get by-card card-id)))))))

(defn- datoms
  "`[[card-id attr value added? tx at-ms by] ...]` of `attrs` for the cards
   with `card-ids`, in transaction order. `by` is the transaction's
   `:tx/by`, else the writer the card recorded in it."
  [db card-ids attrs]
  (if (empty? card-ids)
    []
    (->> (d/q '[:find ?id ?a ?v ?added ?tx ?inst ?by
                :in $ [?id ...] [?a ...]
                :where
                [?c :card/id ?id]
                [?c ?a ?v ?tx ?added]
                [?tx :db/txInstant ?inst]
                [(get-else $ ?tx :tx/by "") ?by]]
              (d/history db) (seq card-ids) (seq attrs))
         (map (let [writers (delay (card-writers db card-ids))]
                (fn [[id a v added tx inst by]]
                  [id a v added tx (ms inst) (or (not-empty by) (@writers id tx))])))
         (sort-by (juxt #(nth % 4) #(if (nth % 3) 1 0)))   ; retractions first in a tx
         vec)))

(defn timelines
  "Per card id, its changes in order: `[{:at ms :by user-id :lane l
   :archived? b} ...]`, each holding only what that change set. The first
   is the card's creation. One entry per transaction: two can share a
   millisecond."
  [datoms]
  (reduce (fn [acc [id attr v added tx at by]]
            (let [tl   (get acc id [])
                  last (peek tl)
                  tl   (if (and last (= tx (::tx last))) tl (conj tl {::tx tx :at at :by by}))
                  k    (if (= attr :card/lane) :lane :archived?)]
              (assoc acc id
                     (cond
                       added                           (update tl (dec (count tl)) assoc k v)
                       ;; a retraction with no assertion in its tx: removed
                       (not (contains? (peek tl) k))   (update tl (dec (count tl)) assoc k (when (= k :archived?) false))
                       :else                           tl))))
          {} datoms))

(defn state-at
  "The card's `{:lane :archived?}` as of `t`, or nil before it existed."
  [timeline t]
  (reduce (fn [s {:keys [at] :as change}]
            (if (<= at t)
              (merge (or s {:archived? false}) (select-keys change [:lane :archived?]))
              (reduced s)))
          nil timeline))

;;=============================================================================
;; Card history
;;=============================================================================

(defn events
  "A card's timeline as events: `:created`, `:moved`, `:archived`,
   `:restored`, with `:lane`, `:at` and `:by`."
  [timeline]
  (vec (mapcat (fn [i {:keys [at by lane archived?] :as change}]
                 (let [base {:at at :by by}]
                   (if (zero? i)
                     [(assoc base :event :created :lane lane)]
                     (cond-> []
                       (contains? change :lane)      (conj (assoc base :event :moved :lane lane))
                       (true? archived?)             (conj (assoc base :event :archived))
                       (false? archived?)            (conj (assoc base :event :restored))))))
               (range) timeline)))

(def ^:private system-names {:github "GitHub"})

(defn- writer-name
  "Who `by` is, for reading: a user's name, or a connector's kind."
  [db by]
  (if-let [cid (some->> by (re-matches #"connector:(.+)") second)]
    (if-let [system (:connector/system (db/connector db cid))]
      (str (get system-names system (str/capitalize (name system))) " connector")
      "A connector")
    (some-> by (->> (db/get-user db)) :user/name)))

(defn card-history
  "Events of card `card-id`, with who made them by name."
  [db card-id]
  (let [tl    (get (timelines (datoms db [card-id] [:card/lane :card/archived?])) card-id)
        names (memoize #(writer-name db %))]
    (mapv (fn [e] (assoc e :by (or (names (:by e)) (:by e)))) (events tl))))

;;=============================================================================
;; Flow
;;=============================================================================

(defn day-ends
  "The last `days` days up to `now-ms`, at a UTC offset of `offset-minutes`
   (east positive): `[[\"2026-12-05\" end-ms] ...]`, oldest first. Today ends
   at `now-ms`."
  [now-ms days offset-minutes]
  (let [zone  (ZoneOffset/ofTotalSeconds (* 60 offset-minutes))
        today (LocalDate/ofInstant (Instant/ofEpochMilli now-ms) zone)]
    (vec (for [k (range (dec days) -1 -1)
               :let [date (.minusDays today k)]]
           [(str date)
            (if (zero? k)
              now-ms
              (dec (.toEpochMilli (.toInstant (.atStartOfDay (.plusDays date 1)) zone))))]))))

(defn- median [xs]
  (when (seq xs)
    (let [xs (vec (sort xs)) n (count xs)]
      (if (odd? n)
        (nth xs (quot n 2))
        (quot (+ (nth xs (dec (quot n 2))) (nth xs (quot n 2))) 2)))))

(def ^:private week-ms (* 7 24 60 60 1000))

(defn flow
  "The flow of `project` from its cards' `timelines` over `ends` (see
   `day-ends`):
   - `:days`: `[{:date :counts {lane n}}]`, unarchived cards per lane at
     each day's end, a card in a removed lane counted in the first lane
   - `:done-recently`: cards that reached the last lane in the 7 days up to
     now
   - `:lead-time-ms`: median time from creation to reaching the last lane,
     over the cards that reached it in the range
   - `:in-progress`: unarchived cards now in neither the first nor the last
     lane"
  [project timelines ends]
  (let [lane-ids (mapv :lane/id (:project/lanes project))
        done     (peek lane-ids)
        lane-of  #(board/card-lane project {:card/lane %})
        now      (second (peek ends))
        start    (- (second (first ends)) (* 24 60 60 1000))
        ;; when each card last reached the last lane, at or before `t`
        reached  (fn [tl] (keep #(when (= done (lane-of (:lane %))) (:at %)) tl))]
    {:lanes (:project/lanes project)
     :days  (vec (for [[date end] ends]
                   {:date   date
                    :counts (merge (zipmap lane-ids (repeat 0))
                                   (frequencies
                                    (for [tl (vals timelines)
                                          :let [s (state-at tl end)]
                                          :when (and s (not (:archived? s)))]
                                      (lane-of (:lane s)))))}))
     :done-recently (count (filter (fn [tl] (some #(< (- now week-ms) % (inc now)) (reached tl)))
                                   (vals timelines)))
     :lead-time-ms  (median (for [tl (vals timelines)
                                  :let [t (last (filter #(< start % (inc now)) (reached tl)))]
                                  :when t]
                              (- t (:at (first tl)))))
     :in-progress   (count (for [tl (vals timelines)
                                 :let [s (state-at tl now)]
                                 :when (and s (not (:archived? s))
                                            (not (#{(first lane-ids) done} (lane-of (:lane s)))))]
                             tl))}))

(defn project-flow
  "The flow of `project-id` over the last `days` days, at UTC offset
   `offset-minutes` (see `flow`)."
  [db project-id days offset-minutes now-ms]
  (let [project (db/project db project-id)
        ids     (mapv :card/id (db/cards db #{project-id}))]
    (flow project
          (timelines (datoms db ids [:card/lane :card/archived?]))
          (day-ends now-ms days offset-minutes))))
