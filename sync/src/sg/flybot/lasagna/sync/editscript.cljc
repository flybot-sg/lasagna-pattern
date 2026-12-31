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
            [sg.flybot.lasagna.sync :as sync]))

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
