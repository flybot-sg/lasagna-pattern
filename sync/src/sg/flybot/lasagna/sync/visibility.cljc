(ns sg.flybot.lasagna.sync.visibility
  "What a subscriber's own data tree shows, and what it may therefore change.

   A subscriber's tree is its authorization: what the tree hides is neither
   sent to the subscriber nor overwritten by it. A `shown` fn, of
   `[path not-found]`, answers the plain value a tree shows at a path
   (`shown-by`; `tree-shown` and `shown-for` for trees whose reads may fail).
   `write-allowed?` applies the rule for reads to writes, by comparing what
   the subscriber's tree shows with what the unrestricted source has.

   It knows nothing of registries, replicas or messages: trees, scopes and
   paths come in as arguments, and it only reads them. A tree that cannot be
   read throws as `sg.flybot.lasagna.sync.evaluation/from-tree` does."
  (:require [sg.flybot.lasagna.sync.path :as path]
            [sg.flybot.lasagna.sync.evaluation :as evaluation]
            [sg.flybot.lasagna.sync.value :as value]))

(defn shown-by
  "A `shown` fn for `restrict`: the value `tree` shows at a path, as plain
   data, with `realize` applied (default `identity`)."
  ([tree] (shown-by tree identity))
  ([tree realize]
   (fn [path not-found]
     (let [v (path/get-path tree path :sg.flybot.lasagna.sync/absent)]
       (if (= :sg.flybot.lasagna.sync/absent v)
         not-found
         (evaluation/plain realize v))))))

(def ^:private write-checks
  "How many times `write-allowed?` checks a path whose source keeps moving
   under it."
  5)

(defn ^:no-doc scoped
  "A subscriber's tree under its scope."
  [{:keys [data scope]}]
  (evaluation/from-tree #(path/get-path (evaluation/data-of data) scope nil)))

(defn ^:no-doc tree-shown
  "The `shown` fn of `tree`, a subscriber's scoped tree or the source. Its
   reads are the tree's: a failure in them is the tree's (see
   `from-tree`)."
  [opts tree]
  (let [shown (shown-by tree (or (:realize opts) identity))]
    (fn [path not-found] (evaluation/from-tree #(shown path not-found)))))

(defn ^:no-doc shown-for
  "The `shown` fn of a subscription's scoped tree."
  [opts sub]
  (tree-shown opts (scoped sub)))

(defn- allowed-at?
  "`write-allowed?`'s rule, for `v`, the source's value at `path`."
  [shown source after path v]
  (if (not= :sg.flybot.lasagna.sync/absent v)
    (let [s (shown path :sg.flybot.lasagna.sync/absent)]
      (or (value/same-value? v s)
          ;; the delete exception. A path ending in a query is taken to
          ;; be an entity; sync does not know the replica's collections.
          ;; That is safe because the entity must be gone from `after`:
          ;; a tombstone that removes nothing (stamped in the past, in an
          ;; undeclared collection, or followed by a re-create) leaves
          ;; it there, and the strict rule above applies
          (and (map? (peek path))
               (map? s)
               (= :sg.flybot.lasagna.sync/absent
                  (path/get-path after path :sg.flybot.lasagna.sync/absent)))))
    (let [deepest (loop [p (pop (vec path))]
                    (if (or (empty? p)
                            (not= :sg.flybot.lasagna.sync/absent
                                  (source p :sg.flybot.lasagna.sync/absent)))
                      p
                      (recur (pop p))))]
      (or (empty? deepest)
          (not= :sg.flybot.lasagna.sync/absent
                (shown deepest :sg.flybot.lasagna.sync/absent))))))

(defn ^:no-doc write-allowed?
  "May a subscriber change `path`? The rule for reads, applied to writes:
   where the unrestricted source has a value at `path`, the subscriber's
   tree must show exactly that value, so a write never replaces anything
   the tree hides or shows differently. Both are read now (`shown` and
   `source`, see `shown-by`), so they differ only where the role does,
   not because a concurrent change is not committed yet. They are read
   one after the other, though, and a change stored in between, e.g. by
   another subscriber's accept, would make them differ: so a refusal
   reads the source again, and when it is not what the check started
   from, checks again, up to `write-checks` times. One exception:
   an entity (a path ending in a query, e.g. `[:posts {:post/id 1}]`) the
   tree shows may be removed (`after` has nothing there) even if the tree
   hides some of its fields, since a delete reveals and writes nothing
   hidden; whether this subscriber may delete it is for the accept
   function. Where the source has nothing at `path` (a new entity or
   attribute), the deepest part of `path` it has, the entity or
   collection it goes in, must be shown; what may be created is then for
   the accept function, e.g. through `wrap-mutable` collections in the
   subscriber's tree."
  [shown source after path]
  (loop [n 1]
    (let [v (source path :sg.flybot.lasagna.sync/absent)]
      (or (allowed-at? shown source after path v)
          (if (and (< n write-checks)
                   (not (value/same-value?
                          v
                          (source path :sg.flybot.lasagna.sync/absent))))
            (recur (inc n))
            false)))))
