(ns sg.flybot.lasagna.sync.entity
  "Where the entities that a read path looks up by a query are stored: which segment of the path is such a query, which stored paths it comes to in the source, in a subscriber's tree or in replica data, and whether a path is inside a value stored whole. Pure: it knows neither the registry nor `Replica`. It is given data, stored paths, and `key-of`, a fn of `[prefix query entity]` answering what an entity put at the query is stored under, nil when it does not say. What is read, merged or sent by these paths is decided by its callers. Nothing being there is `:sg.flybot.lasagna.sync/absent`, as in all of sync."
  (:require [sg.flybot.lasagna.sync.path :as path]
            sg.flybot.lasagna.sync.evaluation))

(defn ^:no-doc entity-paths
  "The stored paths that read path `path` comes to when its query at `i` finds
   the entity stored under `k`: also the fields the query looks at, without
   which it could not be found again."
  [path i k]
  (mapv #(assoc % i k) (path/with-query-fields path)))

(defn entity-query
  "Where in read path `path` an entity is looked up by something else than what
   it is stored under (see `key-of` in the namespace's doc), e.g. 1 for a
   query by slug in `:posts` where posts are stored by id. Nil when nowhere:
   the path is then the stored one. `key-of` is asked with the entity
   `{:sg.flybot.lasagna.sync/any true}`, which stands for any."
  {:examples {[(fn [_ q _] (when (:id q) q)) [:posts {:slug "x"} :title]] 1
              [(fn [_ q _] (when (:id q) q)) [:posts {:id 1} :title]] nil
              [(fn [_ q e] (when (= {:sg.flybot.lasagna.sync/any true} e) q))
               [:posts {:slug "x"}]]
                nil
              [(fn [_ q _] (when (:id q) q)) []] nil}}
  [key-of path]
  (let [path (vec path)]
    (first (filter (fn [i]
                     (let [q (nth path i)]
                       (and (map? q)
                            (not= q
                                  (key-of (subvec path 0 i)
                                          q
                                          {:sg.flybot.lasagna.sync/any
                                             true})))))
             (range (count path))))))

(defn stored-keys
  "What the entities at `prefix` that match query `q` in `data` are stored
   under, `stored` being the stored paths to look among."
  {:examples {[{:posts {1 {:slug "x"} 2 {:slug "y"}}}
               [[:posts 1 :slug] [:posts 2 :slug]] [:posts] {:slug "x"}]
                #{1}
              [{} [] [:posts] {:slug "x"}] #{}}}
  [data stored prefix q]
  (let [n (count prefix)]
    (into #{}
          (comp (filter #(< n (count %)))
                (map #(nth % n))
                (distinct)
                (filter #(sg.flybot.lasagna.sync.path/query-match
                           [(sg.flybot.lasagna.sync.path/get-path data
                                                                  (conj prefix
                                                                        %)
                                                                  nil)]
                           q)))
          stored)))

(defn source-reads
  "What source tree `src` has for read path `path`, as `[stored-path value]`
   pairs, the value `:sg.flybot.lasagna.sync/absent` where it has nothing.
   `:found` is what the path finds there, an entity found by a query under
   its id. `:left` is what became of the entities that the query found before
   but no longer finds in the source: `keys-before`, a fn of `[prefix query]`,
   answers what those it found before are stored under."
  {:examples {[(fn [_ q _] (when (:id q) q)) (fn [_ _] #{}) identity {:name "B"}
               [:name]]
                {:found [[[:name] "B"]]}
              [(fn [_ q _] (when (:id q) q)) (fn [_ _] #{}) identity {:name "B"}
               [:nope]]
                {:found [[[:nope] :sg.flybot.lasagna.sync/absent]]}
              [(fn [_ q _] (when (:id q) q)) (fn [_ _] #{}) identity {:posts []}
               [:posts {:slug "x"}]]
                {:found [] :left []}}}
  [key-of keys-before realize src path]
  (let [absent :sg.flybot.lasagna.sync/absent
        plain (fn [v] (sg.flybot.lasagna.sync.evaluation/plain realize v))
        value (fn [tree p]
                (let [v (sg.flybot.lasagna.sync.path/get-path tree p absent)]
                  (if (= absent v) v (plain v))))]
    (if-let [i (entity-query key-of path)]
      (let [prefix (subvec (vec path) 0 i)
            q (nth path i)
            found (into
                    {}
                    (map (fn [e] [(or (key-of prefix q (plain e)) q) e]))
                    (sg.flybot.lasagna.sync.path/query-matches src prefix q))]
        {:found (vec (for [[k e] found
                           p (entity-paths path i k)]
                       [p (value e (subvec p (inc i)))]))
         :left (vec (for [k (keys-before prefix q)
                          :when (not (contains? found k))
                          p (entity-paths path i k)]
                      [p (value src p)]))})
      {:found [[path (value src path)]]})))

(defn shown-paths
  "The stored paths that read paths `paths` come to in a subscriber's own tree,
   `shown` being a fn of `[path not-found]` that answers what it shows there:
   a query is the entity it finds there, under its id, and nothing when it
   finds none."
  {:examples
     {[(fn [_ q _] (when (:id q) q)) (fn [_ none] none) [[:name]]] #{[:name]}
      [(fn [_ q _] (when (:id q) q)) (fn [_ none] none) [[:posts {:slug "x"}]]]
        #{}}}
  [key-of shown paths]
  (into #{}
        (mapcat (fn [path]
                  (if-let [i (entity-query key-of path)]
                    (let [prefix (subvec (vec path) 0 i)
                          q (nth path i)
                          entity (shown (conj prefix q) nil)
                          k (when (some? entity) (key-of prefix q entity))]
                      (when k (entity-paths path i k)))
                    [path])))
        paths))

(defn may-be-above?
  "Is stored path `stored` above read path `path`, where a query in `path`
   stands for any entity it could find?"
  {:examples {[[:posts] [:posts 1]] true
              [[:posts 1] [:posts 1]] false
              [[:cards] [:posts 1]] false}}
  [stored path]
  (and (< (count stored) (count path))
       (every?
         true?
         (map (fn [a b]
                (or (= a b)
                    (and (map? a)
                         (map? b)
                         (sg.flybot.lasagna.sync.path/segments-overlap? a b))))
           stored
           path))))

(defn inside-value?
  "Is `path` inside a value that is stored whole in `data`, e.g. `[:posts 1]`
   where `[:posts]` is a list with no declared identity? `stored` is a no-arg
   fn answering the stored paths that overlap `path`.

   Below an entity that is found by a query, it is when any entity the query
   could find has such a value there: which one it finds can change."
  {:examples {[(fn [_ q _] (when (:id q) q)) {:posts [{:id 1}]}
               (fn [] [[:posts]]) [:posts 1]]
                true
              [(fn [_ q _] (when (:id q) q)) {:posts [{:id 1}]}
               (fn [] [[:posts]]) [:posts]]
                false
              [(fn [_ q _] (when (:id q) q)) {:posts [{:id 1}]}
               (fn [] [[:posts {:id 1} :id]]) [:posts {:id 1}]]
                false
              [(fn [_ q _] (when (:id q) q))
               {:posts :sg.flybot.lasagna.sync.entity/absent} (fn [] [[:posts]])
               [:posts 0]]
                true
              [(fn [_ q _] (when (:id q) q))
               {:posts :sg.flybot.lasagna.sync.entity/absent} (fn [] [[:posts]])
               [:posts {:slug "x"}]]
                true}}
  [key-of data stored path]
  (let [path (vec path)
        absent :sg.flybot.lasagna.sync/absent
        whole? (fn [p]
                 (let [v (sg.flybot.lasagna.sync.path/get-path data p absent)]
                   (not (or (= absent v) (map? v)))))]
    (if (entity-query key-of path)
      ;; entities are stored under their id, not under the query
      (boolean (some (fn [p] (and (may-be-above? p path) (whole? p))) (stored)))
      (let [outer (into #{}
                        (comp (map #(subvec path 0 %)) (filter whole?))
                        (range (count path)))]
        ;; a declared collection is no map either, but has no cell of its own
        (boolean (and (seq outer) (some outer (stored))))))))
