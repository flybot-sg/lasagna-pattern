(ns sg.flybot.lasagna.sync.editscript
  "`ViewDelta` backed by editscript: a delta is an edit vector of
   `[path op value?]`, with ops `:+` `:-` `:r` (and `:s` `:sw` `:sl` when
   string diffing is on).

   Needs `juji/editscript` on the classpath; it is an optional dependency of
   sync.

   ```clojure
   (sync/registry {:delta (delta {:algo :quick})})
   (sync/client   {:delta (delta)})
   ```"
  (:require [editscript.core :as e]
            [sg.flybot.lasagna.sync :as sync]
            [sg.flybot.lasagna.sync.client-view :as client-view]))

(defn delta
  "An editscript `ViewDelta`. `opts` go to `editscript.core/diff`:

   - `:algo`        — `:a-star` (default, minimal scripts) or `:quick`
                      (much faster, larger scripts)
   - `:vec-timeout` — ms budget for vector diffs (default 1000); on timeout
                      editscript falls back to a replacement
   - `:str-diff`    — `:none` (default), `:line`, `:word` or `:character`

   For fan-out to many subscribers, `:quick` or a low `:vec-timeout` keeps
   diffing cheap; results stay correct either way."
  ([]
   (delta {}))
  ([opts]
   (reify sync/ViewDelta
     (-diff [_ old new]
       (e/get-edits (e/diff old new opts)))
     (-patch [_ old edits]
       (e/patch old (e/edits->script edits)))
     (-combine [_ edits1 edits2]
       (into edits1 edits2)))))

^:rct/test
(comment
  (def d (delta))
  ;; scripts are minimal by editscript's size measure: inserting an element
  ;; is one :+ ...
  (sync/diff d
             '{posts [{:id 1 :t "a"} {:id 3 :t "c"}]}
             '{posts [{:id 1 :t "a"} {:id 2 :t "b"} {:id 3 :t "c"}]})
  ;=> [[['posts 1] :+ {:id 2 :t "b"}]]
  ;; ... unless editing in place is smaller, as with tiny elements
  (sync/diff d [{:id 1} {:id 3}] [{:id 1} {:id 2} {:id 3}])
  ;=> [[[1 :id] :r 2] [[2] :+ {:id 3}]]
  ;; removal is explicit, so it is never confused with a nil value
  (sync/diff d {:a 1 :b nil} {:a 1}) ;=> [[[:b] :-]]
  (let [old '{posts [{:id 1 :title "a"}]}
        new '{posts [{:id 1 :title "b"} {:id 2}]}]
    (= new (sync/patch d old (sync/diff d old new))))
  ;=> true
  ;; combined deltas apply as one
  (let [a {:x 1}
        b {:x 2 :y 1}
        c {:y 2}]
    (= c (sync/patch d a (sync/combine d (sync/diff d a b) (sync/diff d b c)))))
  ;=> true
  ;; end to end through the registry and client
  (def db (atom {:posts [{:id 1}]}))
  (def s1
    (sync/subscribe (sync/registry {:delta d})
                    :s
                    {:pattern '{:posts ?posts} :data #(deref db)}))
  (swap! db update :posts conj {:id 2})
  (def s2 (sync/notify (first s1)))
  (:delta (first (second s2))) ;=> [[['posts 1] :+ {:id 2}]]
  (:result (client-view/view (reduce sync/receive
                               (sync/client {:delta d})
                               (concat (second s1) (second s2)))
                             :s))
  ;=> '{posts [{:id 1} {:id 2}]}
)
