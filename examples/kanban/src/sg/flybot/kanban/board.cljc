(ns sg.flybot.kanban.board
  "What the server and the browser share about a board: the replica layout,
   the card attributes a client may write, ranks, and the pure edits the UI
   makes on replica data.

   Replica data has `:projects` and `:cards`, each an entity collection
   (see `sg.flybot.pullable.sync.lww`): `(get cards {:card/id id})`, `(seq
   cards)`, and `assoc` to put or edit an entity."
  (:require
   [clojure.string :as str]
   [malli.core :as m]))

;;=============================================================================
;; Layout
;;=============================================================================

(def layout
  "The lww replica layout, the same on the server and every client."
  {:collections {[:projects] :project/id
                 [:cards]    :card/id}
   :types       {'[:cards ?_ :card/tags] :set}})

(def default-lanes
  [{:lane/id :backlog :lane/name "Backlog"}
   {:lane/id :todo    :lane/name "To do"}
   {:lane/id :doing   :lane/name "Doing"}
   {:lane/id :review  :lane/name "Review"}
   {:lane/id :done    :lane/name "Done"}])

(def project-keys
  "Project attributes that are synced."
  [:project/id :project/name :project/lanes])

(def card-keys
  "Card attributes that are synced. The server also keeps who created and
   last changed a card, and when; those are not synced."
  [:card/id :card/project :card/title :card/body :card/lane :card/rank
   :card/tags :card/archived?])

(def writable-keys
  "Card attributes a client may write. `:card/id` only when creating."
  (set card-keys))

;;=============================================================================
;; Validation
;;=============================================================================

(def max-title 200)
(def max-body 20000)

(def card-schema
  "A card as it is stored, after a change."
  (m/schema
   [:map {:closed true}
    [:card/id [:string {:min 1 :max 64}]]
    [:card/project [:string {:min 1}]]
    [:card/title [:and [:string {:max max-title}] [:fn {:error/message "must not be blank"} (complement str/blank?)]]]
    [:card/body {:optional true} [:string {:max max-body}]]
    [:card/lane :keyword]
    [:card/rank [:re #"^[0-9A-Za-z]+$"]]
    [:card/tags {:optional true} [:set [:string {:min 1 :max 40}]]]
    [:card/archived? {:optional true} :boolean]]))

(defn card-problem
  "Why `card` cannot be stored in `project`, or nil."
  [project card]
  (cond
    (not (m/validate card-schema card))
    (str "Invalid card: " (pr-str (m/explain card-schema card)))

    (not (some #(= (:card/lane card) (:lane/id %)) (:project/lanes project)))
    (str "No lane " (:card/lane card) " in this project")))

^:rct/test
(comment
  (def p {:project/id "p1" :project/lanes default-lanes})
  (def c {:card/id "c1" :card/project "p1" :card/title "Write tests" :card/lane :todo :card/rank "V"})
  (card-problem p c) ;=> nil
  (card-problem p (assoc c :card/tags #{"infra"} :card/archived? false)) ;=> nil
  (card-problem p (assoc c :card/lane :nowhere)) ;=> "No lane :nowhere in this project"
  (card-problem p (assoc c :card/title "  ")) ;=>> #"^Invalid card"
  (card-problem p (assoc c :card/created-by "u1")) ;=>> #"^Invalid card"
  )

;;=============================================================================
;; Ranks: fractional indexing
;;=============================================================================

(def ^:private digits "0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz")

(defn- digit-of [ch] (str/index-of digits ch))

(defn- midpoint
  "A key strictly between `a` and `b` (nil: no upper bound). `a` may be \"\".
   Neither ends in the zero digit."
  [a b]
  (let [zero (first digits)
        n    (when b
               (loop [n 0]
                 (if (and (< n (count b))
                          (= (get a n zero) (get b n)))
                   (recur (inc n))
                   n)))]
    (if (and n (pos? n))
      (str (subs b 0 n) (midpoint (if (< n (count a)) (subs a n) "") (subs b n)))
      (let [da (if (seq a) (digit-of (first a)) 0)
            db (if b (digit-of (first b)) (count digits))]
        (if (> (- db da) 1)
          (str (get digits (quot (+ da db 1) 2)))
          (if (and b (> (count b) 1))
            (subs b 0 1)
            (str (get digits da) (midpoint (if (seq a) (subs a 1) "") nil))))))))

(defn rank-between
  "A rank sorting after `before` and before `after`; either may be nil."
  [before after]
  (when (and before after (>= (compare before after) 0))
    (throw (ex-info "rank-between needs before < after" {:before before :after after})))
  (midpoint (or before "") after))

^:rct/test
(comment
  (rank-between nil nil) ;=> "V"
  (rank-between "V" nil) ;=> "l"
  (rank-between nil "V") ;=> "G"
  (rank-between "a" "b") ;=> "aV"
  (rank-between "a" "a1") ;=> "a0V"
  (rank-between "az" "b") ;=> "azV"
  (rank-between "b" "a") ;throws=>> {:error/data {:before "b" :after "a"}}

  ;; inserting anywhere, again and again, keeps the order
  (let [ranks (reduce (fn [rs i]
                        (let [k (mod (* 7 i) (inc (count rs)))
                              r (rank-between (get rs (dec k)) (get rs k))]
                          (vec (concat (subvec rs 0 k) [r] (subvec rs k)))))
                      [] (range 300))]
    [(= ranks (sort ranks)) (= (count ranks) (count (set ranks)))])
  ;=> [true true]
  )

;;=============================================================================
;; Reading a board
;;=============================================================================

(defn card-order
  "Sort key of a card: its rank, then its id, so equal ranks made
   concurrently still sort the same everywhere."
  [card]
  [(:card/rank card) (:card/id card)])

(defn lane-cards
  "Unarchived cards of `project-id` in `lane`, in order."
  [cards project-id lane]
  (->> cards
       (filter #(and (= project-id (:card/project %))
                     (= lane (:card/lane %))
                     (not (:card/archived? %))))
       (sort-by card-order)
       vec))

;;=============================================================================
;; Edits of replica data (pure: the `f` of `conn/change!`)
;;=============================================================================

(defn- rank-at
  "A rank placing a card at `index` among `others` (in order, without it)."
  [others index]
  (let [before (when (pos? index) (:card/rank (nth others (dec index))))
        after  (when (< index (count others)) (:card/rank (nth others index)))]
    (if (and before after (>= (compare before after) 0))
      ;; equal ranks made concurrently: go after `before`'s
      (rank-between before nil)
      (rank-between before after))))

(defn move-card
  "Move card `id` to `lane`, before card `before-id` (nil: at the end)."
  [data id lane before-id]
  (let [card   (get (:cards data) {:card/id id})
        others (->> (lane-cards (:cards data) (:card/project card) lane)
                    (remove #(= id (:card/id %)))
                    vec)
        index  (or (some (fn [[i c]] (when (= before-id (:card/id c)) i))
                         (map-indexed vector others))
                   (count others))]
    (-> data
        (assoc-in [:cards {:card/id id} :card/lane] lane)
        (assoc-in [:cards {:card/id id} :card/rank] (rank-at others index)))))

(defn add-card
  "Add card `id` titled `title` at the end of `lane` in `project-id`."
  [data id project-id lane title]
  (let [others (lane-cards (:cards data) project-id lane)]
    (update data :cards conj {:card/id      id
                              :card/project project-id
                              :card/title   title
                              :card/lane    lane
                              :card/rank    (rank-at others (count others))})))

(defn edit-card
  "Set the attributes in `attrs` of card `id`; a nil value removes one."
  [data id attrs]
  (reduce-kv (fn [d k v]
               (if (nil? v)
                 (update-in d [:cards {:card/id id}] dissoc k)
                 (assoc-in d [:cards {:card/id id} k] v)))
             data attrs))

(defn parse-tags
  "Tags from a comma-separated string."
  [s]
  (into #{} (comp (map str/trim) (remove str/blank?)) (str/split (or s "") #",")))

^:rct/test
(comment
  (def cards [{:card/id "a" :card/project "p" :card/lane :todo :card/rank "F"}
              {:card/id "b" :card/project "p" :card/lane :todo :card/rank "V"}
              {:card/id "c" :card/project "p" :card/lane :doing :card/rank "V"}
              {:card/id "d" :card/project "p" :card/lane :todo :card/rank "k" :card/archived? true}])
  (mapv :card/id (lane-cards cards "p" :todo)) ;=> ["a" "b"]

  (parse-tags " infra, ,ui ") ;=> #{"infra" "ui"}
  )
