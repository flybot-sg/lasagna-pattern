(ns sg.flybot.flybot-site.server.system.db.markdown-test
  (:require [clojure.test :refer [deftest is]]
            [sg.flybot.flybot-site.server.system.db.markdown :refer [parse]]))

(deftest extract-frontmatter-test
  ;; tags of another type stay as they are
  (is (= [[1 "a"] 5]
         (map #(:tags (parse (str "---\ntags: " % "\n---\n")))
           ["[1, a]" "5"]))))
