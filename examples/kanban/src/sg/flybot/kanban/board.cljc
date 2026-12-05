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
    ;; never ending in the zero digit: no rank could go just before it
    [:card/rank [:re #"^[0-9A-Za-z]*[1-9A-Za-z]$"]]
    [:card/tags {:optional true} [:set [:string {:min 1 :max 40}]]]
    [:card/archived? {:optional true} :boolean]]))

(defn card-problem
  "Why `card` cannot be stored in `project`, or nil. The lane is checked
   only when `lane-changed?`: a card left in a lane the project no longer
   has stays editable (it shows in the first lane, see `card-lane`)."
  [project card lane-changed?]
  (cond
    (not (m/validate card-schema card))
    (str "Invalid card: " (pr-str (m/explain card-schema card)))

    (and lane-changed?
         (not (some #(= (:card/lane card) (:lane/id %)) (:project/lanes project))))
    (str "No lane " (:card/lane card) " in this project")))

^:rct/test
(comment
  (def p {:project/id "p1" :project/lanes default-lanes})
  (def c {:card/id "c1" :card/project "p1" :card/title "Write tests" :card/lane :todo :card/rank "V"})
  (card-problem p c true) ;=> nil
  (card-problem p (assoc c :card/tags #{"infra"} :card/archived? false) true) ;=> nil
  (card-problem p (assoc c :card/lane :nowhere) true) ;=> "No lane :nowhere in this project"

  ;; a lane removed since, and other edits: they pass
  (card-problem p (assoc c :card/lane :nowhere) false) ;=> nil
  (card-problem p (assoc c :card/title "  ") true) ;=>> #"^Invalid card"
  (card-problem p (assoc c :card/created-by "u1") true) ;=>> #"^Invalid card"

  ;; a rank ending in the zero digit, before which nothing could be placed
  (card-problem p (assoc c :card/rank "V0") true) ;=>> #"^Invalid card"
  (card-problem p (assoc c :card/rank "0") true) ;=>> #"^Invalid card"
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

(defn card-lane
  "The lane `card` shows in: its own, or the project's first lane when the
   project no longer has it."
  [project card]
  (let [lanes (map :lane/id (:project/lanes project))]
    (if (some #{(:card/lane card)} lanes) (:card/lane card) (first lanes))))

(defn lane-cards
  "Unarchived cards of `project` that show in `lane`, in order."
  [cards project lane]
  (->> cards
       (filter #(and (= (:project/id project) (:card/project %))
                     (not (:card/archived? %))
                     (= lane (card-lane project %))))
       (sort-by card-order)
       vec))

;;=============================================================================
;; Edits of replica data (pure: the `f` of `conn/change!`)
;;=============================================================================

(defn- placement
  "Ranks placing a card at `index` among `others` (in order, without it):
   `[rank {id rank}]`, the second for the cards after it that tie with the
   card before it, which get new ranks after it. Two clients appending at
   the same time give their cards equal ranks; no rank sorts between two
   equal ones, so the tied run moves instead."
  [others index]
  (let [before (when (pos? index) (:card/rank (nth others (dec index))))
        [run more] (split-with #(and before (= before (:card/rank %))) (drop index others))
        upper  (:card/rank (first more))
        rank   (rank-between before upper)]
    [rank
     (second (reduce (fn [[prev acc] c]
                       (let [r (rank-between prev upper)]
                         [r (assoc acc (:card/id c) r)]))
                     [rank {}] run))]))

(defn- project-of [data project-id]
  (get (:projects data) {:project/id project-id}))

(defn move-card
  "Move card `id` to `lane`, before card `before-id` (nil: at the end)."
  [data id lane before-id]
  (let [card   (get (:cards data) {:card/id id})
        others (->> (lane-cards (:cards data) (project-of data (:card/project card)) lane)
                    (remove #(= id (:card/id %)))
                    vec)
        index  (or (some (fn [[i c]] (when (= before-id (:card/id c)) i))
                         (map-indexed vector others))
                   (count others))
        [rank moved] (placement others index)]
    (reduce-kv (fn [d other r] (assoc-in d [:cards {:card/id other} :card/rank] r))
               (-> data
                   (assoc-in [:cards {:card/id id} :card/lane] lane)
                   (assoc-in [:cards {:card/id id} :card/rank] rank))
               moved)))

(defn add-card
  "Add card `id` titled `title` at the end of `lane` in `project-id`."
  [data id project-id lane title]
  (let [others (lane-cards (:cards data) (project-of data project-id) lane)]
    (update data :cards conj {:card/id      id
                              :card/project project-id
                              :card/title   title
                              :card/lane    lane
                              :card/rank    (first (placement others (count others)))})))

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
  (def p {:project/id "p" :project/lanes default-lanes})
  (mapv :card/id (lane-cards cards p :todo)) ;=> ["a" "b"]

  ;; a card in a lane the project no longer has shows in the first lane
  (mapv :card/id (lane-cards cards (update p :project/lanes #(remove (comp #{:doing} :lane/id) %)) :backlog))
  ;=> ["c"]

  ;; moving before a card that ties with the one before it: the tied run moves after it
  ;; replica data, as `conn/change!` gives it
  (require '[sg.flybot.pullable.sync.lww :as lww])
  (def data {:projects (conj (lww/entity-coll :project/id) p)
             :cards (into (lww/entity-coll :card/id)
                          [{:card/id "a" :card/project "p" :card/lane :todo :card/rank "V"}
                           {:card/id "b" :card/project "p" :card/lane :todo :card/rank "V"}
                           {:card/id "c" :card/project "p" :card/lane :todo :card/rank "X"}
                           {:card/id "d" :card/project "p" :card/lane :doing :card/rank "V"}])})
  (defn order [data lane] (mapv :card/id (lane-cards (:cards data) p lane)))
  (order (move-card data "d" :todo "b") :todo) ;=> ["a" "d" "b" "c"]
  (order (move-card data "d" :todo "a") :todo) ;=> ["d" "a" "b" "c"]
  (order (move-card data "d" :todo nil) :todo) ;=> ["a" "b" "c" "d"]
  (order (move-card data "a" :todo "c") :todo) ;=> ["b" "a" "c"]

  (parse-tags " infra, ,ui ") ;=> #{"infra" "ui"}
  )
