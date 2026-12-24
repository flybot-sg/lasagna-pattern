(ns sg.flybot.kanban.ui.core.chart
  "The cumulative flow chart: one stacked column per day, the last lane at
   the bottom. Pure geometry and hiccup.

   Lanes are ordered stages, so they wear an ordinal ramp, one hue from
   light (the first lane) to dark (the last), as CSS variables
   `--flow-1`..`--flow-5` (see style.css). Five steps is as many as stay
   apart; a project with more lanes shows its first lane, the middle ones
   together as \"In progress\", and its last lane. The table view always has
   every lane.")

(def max-bands 5)

(defn bands
  "The chart's bands, first lane first: `[{:name :lanes #{lane-id} :slot n}]`.
   `:slot` is the ramp step, 1-5, spread out when there are fewer bands."
  [lanes]
  (let [groups (if (<= (count lanes) max-bands)
                 (mapv (fn [l] {:name (:lane/name l) :lanes #{(:lane/id l)}}) lanes)
                 (let [middle (subvec (vec lanes) 1 (dec (count lanes)))]
                   [{:name (:lane/name (first lanes)) :lanes #{(:lane/id (first lanes))}}
                    {:name (str "In progress (" (count middle) " lanes)") :lanes (set (map :lane/id middle))}
                    {:name (:lane/name (last lanes)) :lanes #{(:lane/id (last lanes))}}]))
        slots  (case (count groups) 1 [3] 2 [1 5] 3 [1 3 5] 4 [1 2 4 5] [1 2 3 4 5])]
    (mapv #(assoc %1 :slot %2) groups slots)))

^:rct/test
(comment
  (def lanes [{:lane/id :a :lane/name "A"} {:lane/id :b :lane/name "B"} {:lane/id :c :lane/name "C"}])
  (mapv (juxt :name :slot) (bands lanes)) ;=> [["A" 1] ["B" 3] ["C" 5]]
  (def seven (mapv #(hash-map :lane/id % :lane/name (name %)) [:a :b :c :d :e :f :g]))
  (mapv (juxt :name :lanes :slot) (bands seven))
  ;=> [["a" #{:a} 1] ["In progress (5 lanes)" #{:b :c :d :e :f} 3] ["g" #{:g} 5]]
  )

(defn- band-count [band counts] (reduce + (map #(get counts % 0) (:lanes band))))

(defn nice-max
  "A clean top for the y axis, and its tick step."
  [n]
  (let [step (cond (<= n 5) 1 (<= n 10) 2 (<= n 25) 5 (<= n 50) 10 (<= n 100) 20 (<= n 250) 50 :else 100)]
    [(* step (max 1 (long (Math/ceil (/ (max n 1) step))))) step]))

^:rct/test
(comment
  (nice-max 0) ;=> [1 1]
  (nice-max 7) ;=> [8 2]
  (nice-max 23) ;=> [25 5]
  )

(def ^:private w 960)
(def ^:private h 240)
(def ^:private pad {:l 36 :r 8 :t 8 :b 24})
(def gap 2)

(defn layout
  "Geometry of the chart for `flow`: per day its x, width and stacked
   segments `{:slot :y :h :top?}`; the y ticks; the x labels."
  [{:keys [lanes days]}]
  (let [bs      (bands lanes)
        totals  (map #(reduce + (vals (:counts %))) days)
        [top step] (nice-max (reduce max 0 totals))
        plot-w  (double (- w (:l pad) (:r pad)))
        plot-h  (double (- h (:t pad) (:b pad)))
        slot-w  (/ plot-w (max 1 (count days)))
        bar-w   (min 24 (max 2 (- slot-w 4)))
        y-of    #(+ (:t pad) (- plot-h (* plot-h (/ % top))))
        every   (max 1 (long (Math/ceil (/ (count days) 6))))]
    {:width w :height h
     :plot {:x (:l pad) :y (:t pad) :w plot-w :h plot-h}
     :ticks (vec (for [v (range 0 (inc top) step)] {:value v :y (y-of v)}))
     :columns
     (vec (map-indexed
           (fn [i {:keys [date counts]}]
             (let [x0   (+ (:l pad) (* i slot-w))
                   ;; the last lane first: it sits on the baseline
                   segs (reduce (fn [[acc base] b]
                                  (let [n (band-count b counts)]
                                    (if (zero? n)
                                      [acc base]
                                      [(conj acc {:slot (:slot b) :name (:name b) :n n
                                                  :y (y-of (+ base n))
                                                  :h (- (* plot-h (/ n top)) (if (zero? base) 0 gap))})
                                       (+ base n)])))
                                [[] 0] (rseq bs))
                   segs (first segs)]
               {:date  date
                :x     (+ x0 (/ (- slot-w bar-w) 2))
                :w     bar-w
                :slot-x x0 :slot-w slot-w
                :label (when (or (zero? (mod (- (count days) 1 i) every))) date)
                :segments (if (seq segs) (update segs (dec (count segs)) assoc :top? true) [])
                :values (mapv (fn [b] {:name (:name b) :slot (:slot b) :n (band-count b counts)}) bs)}))
           days))}))

^:rct/test
(comment
  (def l (layout {:lanes lanes
                  :days [{:date "d1" :counts {:a 2 :b 0 :c 0}}
                         {:date "d2" :counts {:a 1 :b 1 :c 2}}]}))
  (mapv :value (:ticks l)) ;=> [0 1 2 3 4]
  ;; the last lane at the bottom; the topmost segment rounds; gaps between
  (mapv (juxt :name :n :top?) (:segments (second (:columns l)))) ;=> [["C" 2 nil] ["B" 1 nil] ["A" 1 true]]
  (let [[c b] (:segments (second (:columns l)))]
    [(:h c) (== (:y c) (+ (:y b) (:h b) gap))]) ;=> [104.0 true]
  ;; widths: at most 24px, centred in the day
  (:w (first (:columns l))) ;=> 24
  )

(defn- rounded-top
  "A column segment with 4px rounded top corners."
  [x y w h]
  (let [r (min 4 (/ w 2) h)]
    (str "M" x "," (+ y h)
         "V" (+ y r) "Q" x "," y " " (+ x r) "," y
         "H" (- (+ x w) r) "Q" (+ x w) "," y " " (+ x w) "," (+ y r)
         "V" (+ y h) "Z")))

(defn chart
  "The flow chart as hiccup. `hover` is the index of the hovered day, or
   nil; hovering and focusing a day dispatch `[:flow/hover i]`."
  [flow hover]
  (let [{:keys [width height plot ticks columns]} (layout flow)]
    [:div.flow-chart
     [:svg {:viewBox (str "0 0 " width " " height) :role "img"
            :aria-label "Cards per lane at the end of each day"}
      [:g.grid
       (for [{:keys [value y]} ticks]
         [:g {:replicant/key value}
          [:line {:x1 (:x plot) :x2 (+ (:x plot) (:w plot)) :y1 y :y2 y}]
          [:text.tick {:x (- (:x plot) 6) :y (+ y 4) :text-anchor "end"} (str value)]])]
      (for [[i {:keys [x w segments label slot-x slot-w date values]}] (map-indexed vector columns)]
        [:g.day {:replicant/key date :class (when (= i hover) "hover")}
         (for [{:keys [slot y h top?]} segments
               :when (pos? h)]
           (if top?
             [:path {:replicant/key slot :d (rounded-top x y w h) :fill (str "var(--flow-" slot ")")}]
             [:rect {:replicant/key slot :x x :y y :width w :height h :fill (str "var(--flow-" slot ")")}]))
         (when label
           [:text.tick {:x (+ x (/ w 2)) :y (- height 6) :text-anchor "middle"} label])
         ;; the hit target: the whole day, not just its column. One day is
         ;; a tab stop (the hovered one, else the last); the arrow keys move
         [:rect.hit {:x slot-x :y (:y plot) :width slot-w :height (:h plot)
                     :tabindex (if (= i (or hover (dec (count columns)))) 0 -1)
                     :aria-label (str date ": " (apply str (interpose ", " (map #(str (:name %) " " (:n %)) values))))
                     :on {:mouseenter [:flow/hover i] :focus [:flow/hover i]
                          :mouseleave [:flow/hover nil] :blur [:flow/hover nil]
                          :keydown [:flow/key :event/key i]}}]])]
     ;; beside the day, on the side with room, so it never covers its column
     (when-let [{:keys [date values slot-x slot-w]} (and hover (get columns hover))]
       [:div.flow-tip {:class (if (> (+ slot-x slot-w) (* 0.6 width)) "before" "after")
                       :style {:left (str (* 100 (/ (if (> (+ slot-x slot-w) (* 0.6 width)) slot-x (+ slot-x slot-w)) width)) "%")}}
        [:div.tip-date date]
        (for [{:keys [name slot n]} (reverse values)]
          [:div.tip-row {:replicant/key slot}
           [:span.key {:style {:background (str "var(--flow-" slot ")")}}]
           [:strong (str n)] [:span name]])])]))

^:rct/test
(comment
  ;; one day is a tab stop: the last, or the hovered one
  (defn stops [h] (keep #(when (and (vector? %) (= :rect.hit (first %))) (:tabindex (second %)))
                        (tree-seq coll? seq h)))
  (def f {:lanes lanes :days [{:date "d1" :counts {}} {:date "d2" :counts {}} {:date "d3" :counts {}}]})
  (stops (chart f nil)) ;=> [-1 -1 0]
  (stops (chart f 0)) ;=> [0 -1 -1]
  )

(defn legend [lanes]
  [:div.flow-legend
   ;; keyed by slot: two lanes may share a name
   (for [{:keys [name slot]} (bands lanes)]
     [:span.item {:replicant/key slot}
      [:span.swatch {:style {:background (str "var(--flow-" slot ")")}}] name])])

^:rct/test
(comment
  ;; keys stay apart when two lanes share a name
  (let [h (legend [{:lane/id :a :lane/name "Same"} {:lane/id :b :lane/name "Same"}])]
    (map (comp :replicant/key second) (nth h 1)))
  ;=> [1 5]
  )

(defn table
  "Every lane, every day: the chart's values without hovering."
  [{:keys [lanes days]}]
  [:table.flow-table
   [:thead [:tr [:th "Day"] (for [l lanes] [:th {:replicant/key (:lane/id l)} (:lane/name l)])]]
   [:tbody
    (for [{:keys [date counts]} (reverse days)]
      [:tr {:replicant/key date}
       [:td date]
       (for [l lanes] [:td {:replicant/key (:lane/id l)} (str (get counts (:lane/id l) 0))])])]])
