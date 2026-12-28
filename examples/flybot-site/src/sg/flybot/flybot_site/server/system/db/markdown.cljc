(ns sg.flybot.flybot-site.server.system.db.markdown
  "Markdown with YAML frontmatter parsing for post content.

   Posts are stored as markdown with YAML frontmatter:

   ```markdown
   ---
   author: Alice
   tags:
     - clojure
     - patterns
   ---

   The actual post content in markdown...
   ```

   A backup carries every field of the post in it, a client only the tags."
  (:require
   [clojure.string :as str]
   #?(:clj [clj-yaml.core :as yaml])))

(defn parse
  "Parse markdown with YAML frontmatter into a map.

   Returns {:content \"...\" :author \"...\" :tags [...] ...}
   All frontmatter fields are merged into the result."
  [markdown]
  (if (or (nil? markdown) (str/blank? markdown))
    {}
    (let [lines (str/split-lines markdown)]
      (if-not (= (first lines) "---")
        {:content markdown}
        (let [end-idx (->> (rest lines)
                           (take-while #(not= % "---"))
                           count
                           inc)
              frontmatter-str (->> (subvec (vec lines) 1 end-idx)
                                   (str/join "\n"))
              content (->> (subvec (vec lines) (+ end-idx 1))
                           (str/join "\n")
                           str/trim)
              #?@(:clj [frontmatter (yaml/parse-string frontmatter-str :keywords true)]
                  :cljs [frontmatter {}])]
          (-> frontmatter
              (assoc :content content)
              ;; Filter out nil/empty tags to prevent db errors
              (cond-> (:tags frontmatter)
                (update :tags (fn [tags] (if (sequential? tags) (vec (remove #(str/blank? (str %)) tags)) tags))))))))))

(defn extract-frontmatter
  "Post data with the tags of the frontmatter in its content, and only the body
   as content. The caller checks the tags: YAML gives them any type."
  [data]
  (if-let [content (:post/content data)]
    (let [parsed (parse content)]
      (cond-> data
        (:content parsed) (assoc :post/content (:content parsed))
        (:tags parsed) (assoc :post/tags (:tags parsed))))
    data))

^:rct/test
(comment
  (parse nil) ;=> {}
  (parse "") ;=> {}
  (parse "Hello world") ;=> {:content "Hello world"}
  (parse "---\nauthor: Alice\ntags:\n  - clojure\n  - test\n---\n\nHello world")
  ;=> {:content "Hello world" :author "Alice" :tags ["clojure" "test"]}

  ;; Empty tags are filtered out
  (parse "---\nauthor: dev\ntags:\n  - \n---\n\n")
  ;=> {:author "dev" :tags [] :content ""}

  ;; tags of another type stay as they are
  (map #(:tags (parse (str "---\ntags: " % "\n---\n"))) ["[1, a]" "5"]) ;=> [[1 "a"] 5]

  ;; the tags come from the frontmatter, the author does not
  (extract-frontmatter {:post/title "Test" :post/content "---\nauthor: Alice\ntags:\n  - clj\n---\n\nHello"})
  ;=> {:post/title "Test", :post/content "Hello", :post/tags ["clj"]}

  ;; No content, returns data unchanged
  (extract-frontmatter {:post/title "Test"})
  ;=> {:post/title "Test"}

  ;; Content without frontmatter
  (extract-frontmatter {:post/title "Test" :post/content "Hello world"})
  ;=> {:post/title "Test", :post/content "Hello world"}
  )
