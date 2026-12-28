(ns sg.flybot.playground.ui.core.views.edn-editor-interactive.editor
  "EDN editor component with syntax highlighting and rainbow parens.

   Uses parinferish to parse EDN/Clojure code and render it with
   syntax highlighting. Supports rainbow parentheses for visual
   nesting depth indication."
  (:require [parinferish.core :as paren]
            [clojure.string :as str]
            [clojure.pprint :as pp]))

;;=============================================================================
;; Token Classification
;;=============================================================================

(def ^:private rainbow-colors
  "Colors for rainbow parens - cycles through these based on nesting depth."
  ["rainbow-1" "rainbow-2" "rainbow-3" "rainbow-4" "rainbow-5" "rainbow-6"])

(defn- paren-char? [s]
  (contains? #{"(" ")" "[" "]" "{" "}"} s))

(defn- open-paren? [s]
  (contains? #{"(" "[" "{"} s))

(defn- close-paren? [s]
  (contains? #{")" "]" "}"} s))

(defn- classify-token
  "Classify a token string for syntax highlighting."
  [token-str]
  (cond
    (nil? token-str) :whitespace
    (str/blank? token-str) :whitespace
    (paren-char? token-str) :paren
    (str/starts-with? token-str ";") :comment
    (str/starts-with? token-str "\"") :string
    (str/starts-with? token-str ":") :keyword
    (str/starts-with? token-str "?") :variable  ; Pull pattern variables
    (re-matches #"-?\d+\.?\d*" token-str) :number
    (contains? #{"true" "false" "nil"} token-str) :literal
    :else :symbol))

^:rct/test
(comment
  ;; classify-token identifies keywords
  (classify-token ":foo") ;=> :keyword

  ;; classify-token identifies variables
  (classify-token "?name") ;=> :variable

  ;; classify-token identifies numbers
  (classify-token "42") ;=> :number
  (classify-token "-3.14") ;=> :number

  ;; classify-token identifies parens
  (classify-token "(") ;=> :paren
  (classify-token "}") ;=> :paren

  ;; classify-token identifies strings
  (classify-token "\"hello\"") ;=> :string

  ;; classify-token identifies comments
  (classify-token "; comment") ;=> :comment
  )

;;=============================================================================
;; Parsing
;;=============================================================================

(defn- flatten-parsed
  "Flatten parinferish parsed tree into a sequence of [type content] tuples."
  [parsed]
  (letfn [(walk [node]
            (cond
              (string? node) [[node]]
              (vector? node)
              (let [[tag & children] node]
                (cond
                  ;; Skip metadata tags, just process children
                  (keyword? tag) (mapcat walk children)
                  ;; String content
                  (string? tag) [[tag]]
                  :else (mapcat walk node)))
              :else []))]
    (mapcat walk parsed)))

(defn parse-edn
  "Parse EDN string into tokens for highlighting.
   Returns a seq of {:token string :type keyword :depth int}."
  [text]
  (when (and text (not (str/blank? text)))
    (try
      (let [parsed (paren/parse text)
            tokens (flatten-parsed parsed)]
        (loop [remaining tokens
               depth 0
               result []]
          (if (empty? remaining)
            result
            (let [[token-str] (first remaining)
                  token-type (classify-token token-str)
                  new-depth (cond
                              (and (= token-type :paren) (open-paren? token-str))
                              (inc depth)

                              (and (= token-type :paren) (close-paren? token-str))
                              depth  ; Use current depth for closing paren

                              :else depth)
                  ;; For closing parens, use depth-1 for color matching
                  effective-depth (if (and (= token-type :paren) (close-paren? token-str))
                                    (dec depth)
                                    (dec new-depth))
                  next-depth (if (and (= token-type :paren) (close-paren? token-str))
                               (dec depth)
                               new-depth)]
              (recur (rest remaining)
                     next-depth
                     (conj result {:token token-str
                                   :type token-type
                                   :depth (max 0 effective-depth)}))))))
      (catch #?(:clj Exception :cljs :default) _
        ;; On parse error, return plain text
        [{:token text :type :plain :depth 0}]))))

;;=============================================================================
;; Rendering
;;=============================================================================

(defn- token-class
  "Get CSS class for a token based on its type and depth.
   Returns a vector of class names for Replicant compatibility."
  [{:keys [type depth]}]
  (case type
    :paren ["token-paren" (get rainbow-colors (mod depth (count rainbow-colors)))]
    :comment ["token-comment"]
    :string ["token-string"]
    :keyword ["token-keyword"]
    :variable ["token-variable"]
    :number ["token-number"]
    :literal ["token-literal"]
    :symbol ["token-symbol"]
    :whitespace ["token-whitespace"]
    ["token-plain"]))

(defn highlight-edn
  "Render EDN text with syntax highlighting as hiccup.
   Returns a [:span ...] with highlighted tokens.

   Options:
   - :on-hover - callback (fn [token]) when hovering a keyword
   - :on-leave - callback (fn []) when leaving a token"
  ([text] (highlight-edn text nil))
  ([text {:keys [on-hover on-leave]}]
   (if (or (nil? text) (str/blank? text))
     [:span.edn-empty]
     (let [tokens (parse-edn text)]
       (into [:span.edn-highlighted]
             (for [{:keys [token type] :as tok} tokens]
               (if (= type :whitespace)
                 token  ; Preserve whitespace as-is
                 (let [base-attrs {:class (token-class tok)}
                       ;; Add hover handlers for keywords (schema keys)
                       attrs (if (and (= type :keyword) on-hover)
                               (assoc base-attrs
                                      :data-token token
                                      :on (cond-> {}
                                            on-hover (assoc :mouseenter #(on-hover token))
                                            on-leave (assoc :mouseleave (fn [_] (on-leave)))))
                               base-attrs)]
                   [:span attrs token]))))))))

^:rct/test
(comment
  ;; highlight-edn returns hiccup
  (first (highlight-edn "{:a 1}")) ;=> :span.edn-highlighted
  )

;;=============================================================================
;; Editor Component (read-only display)
;;=============================================================================

(defn pretty-str
  "Pretty-print a Clojure value to a string."
  [v]
  (if (nil? v)
    "nil"
    (with-out-str (pp/pprint v))))

;;=============================================================================
;; Schema Documentation Lookup
;;=============================================================================

(defn keyword-from-token
  "Parse a keyword token string like ':name' into a keyword."
  [token-str]
  (when (and token-str (str/starts-with? token-str ":"))
    (keyword (subs token-str 1))))

^:rct/test
(comment
  ;; keyword-from-token parses keywords
  (keyword-from-token ":foo") ;=> :foo
  (keyword-from-token "foo") ;=> nil
  )

(defn- malli-map-entries
  "Get entries from a Malli hiccup map schema form.
   Returns entries after the type keyword and optional props map, each
   [key], [key props], [key schema] or [key props schema]."
  [schema-form]
  (when (and (vector? schema-form) (= :map (first schema-form)))
    (let [rest-elems (rest schema-form)]
      ;; Skip properties map if present at the start
      (map #(if (vector? %) % [%])
           (if (map? (first rest-elems))
             (rest rest-elems)
             rest-elems)))))

(defn- alternatives
  "The schemas inside a list, a union, an :and, a :maybe or the values of a
   :map-of, or nil for another form."
  [schema-form]
  (when (vector? schema-form)
    (case (first schema-form)
      (:vector :sequential :set :seqable :or :and :maybe) (remove map? (rest schema-form))
      (:orn :andn :multi) (map #(if (vector? %) (last %) %) (remove map? (rest schema-form)))
      :map-of [(last schema-form)]
      nil)))

(defn- search-schema-for-field
  "Recursively search a Malli hiccup schema for a field's properties."
  [schema-form field-key]
  (let [entries (malli-map-entries schema-form)]
    (or (some (fn [[k props]]
                (when (= k field-key)
                  (if (map? props) props {})))
              entries)
        (some #(search-schema-for-field % field-key)
              (concat (map last entries) (alternatives schema-form))))))

(defn lookup-field-doc
  "Look up documentation for a field in a Malli hiccup schema.

   Malli hiccup format uses inline properties on each field entry:
   [:map {:doc \"...\"}
    [:field1 {:doc \"...\" :example ...} :type]
    [:nested {:doc \"...\"}
     [:map
      [:inner {:doc \"...\"} :type]]]]

   Searches recursively through nested map schemas.
   Returns map with :doc, :example, :deprecated, :since or nil."
  [schema field-key]
  (let [props (search-schema-for-field schema field-key)]
    (when (some #(get props %) [:doc :example :deprecated :since])
      props)))

^:rct/test
(comment
  ;; lookup-field-doc finds top-level fields in Malli hiccup format
  (let [schema [:map [:name {:doc "User name" :example "Alice"} :string]]]
    (:doc (lookup-field-doc schema :name)))
  ;=> "User name"

  ;; lookup-field-doc finds nested fields recursively
  (let [schema [:map
                [:user {:doc "User info"}
                 [:map
                  [:email {:doc "Email address"} :string]]]]]
    (:doc (lookup-field-doc schema :email)))
  ;=> "Email address"

  ;; lookup-field-doc finds fields inside vectors
  (let [schema [:map
                [:users {:doc "User list"}
                 [:vector
                  [:map
                   [:id {:doc "User ID" :example 1} :int]]]]]]
    (:doc (lookup-field-doc schema :id)))
  ;=> "User ID"

  ;; lookup-field-doc returns nil for unknown fields
  (let [schema [:map [:name {:doc "Name"} :string]]]
    (lookup-field-doc schema :unknown))
  ;=> nil

  ;; lookup-field-doc returns nil when no doc properties
  (let [schema [:map [:name :string]]]
    (lookup-field-doc schema :name))
  ;=> nil

  ;; lookup-field-doc finds fields inside vectors with props map
  (let [schema [:map
                [:users {:doc "User list"}
                 [:vector {:min 1}
                  [:map
                   [:id {:doc "User ID" :example 1} :int]]]]]]
    (:doc (lookup-field-doc schema :id)))
  ;=> "User ID"

  ;; lookup-field-doc finds fields in an :or and in the values of a :map-of
  (let [schema [:map
                [:users [:or
                         [:vector :int]
                         [:map-of [:map [:id :int]] [:map [:id {:doc "User ID"} :int]]]]]]]
    (:doc (lookup-field-doc schema :id)))
  ;=> "User ID"
  )

(defn keys-at-path
  "The keys a Malli hiccup schema declares at `path`, a path of map keys. In a
   list, a union or an :and, those of each of its schemas."
  [schema path]
  (let [entries #(mapcat malli-map-entries (tree-seq alternatives alternatives %))]
    (->> path
         (reduce (fn [forms k]
                   (for [form forms, entry (entries form) :when (= k (first entry))] (last entry)))
                 [schema])
         (mapcat entries)
         (map first)
         set)))

^:rct/test
(comment
  ;; through a :maybe, a list and the values of a :map-of
  (def api [:map
            [:guest [:map [:posts [:or {:doc "Posts"} [:vector [:map [:id :int]]] [:map-of :any :any]]]]]
            [:member {:doc "Member"} [:maybe [:map [:history [:map-of :any [:vector [:map [:tx :int]]]]]]]]])
  (map #(keys-at-path api %) [[] [:guest :posts] [:member] [:member :history] [:member :nope] [:guest :posts :id]])
  ;=> [#{:guest :member} #{:id} #{:history} #{:tx} #{} #{}]

  (keys-at-path nil [:a]) ;=> #{}

  ;; in each branch
  (let [schema [:map
                [:orn [:orn {:doc "d"} [:x [:map [:a :int]]] [:y [:map [:b {:doc "B"} :int]]]]]
                [:multi [:multi {:dispatch :t} [:x [:map [:k [:map [:c :int]]]]] [:y {:doc "d"} [:map [:k [:map [:d {:doc "D"} :int]]]]]]]
                [:and [:and [:map [:e :int]] [:fn 'fn] [:map [:f {:doc "F"} :int]]]]]]
    [(map #(keys-at-path schema %) [[:orn] [:multi :k] [:and]])
     (map #(:doc (lookup-field-doc schema %)) [:b :d :f])])
  ;=> [[#{:a :b} #{:c :d} #{:e :f}] ["B" "D" "F"]]

  ;; a bare key
  (let [schema [:map {:registry {::id :int}} ::id [:name {:doc "Name"} :string]]]
    [(keys-at-path schema []) (:doc (lookup-field-doc schema :name))])
  ;=> [#{::id :name} "Name"]
  )

(defn edn-display
  "Read-only EDN display with syntax highlighting.
   For editable version, use edn-editor from edn-editor-interactive.cljs"
  [{:keys [value placeholder class]}]
  [:div.edn-display {:class class}
   (if (str/blank? value)
     [:span.edn-placeholder placeholder]
     [:pre.edn-code (highlight-edn value)])])

;;=============================================================================
;; Autocomplete Helpers (pure, testable on JVM)
;;=============================================================================

(defn extract-context-path
  "Extract the current nesting path from text before cursor.
   Path is built from keywords that precede opening braces.
   Braces without a preceding keyword (map-key literals like {{:id 1} ...})
   are tracked but don't affect the path.

   Example: '{:users {:name'              -> [:users]
            '{:config {:features {:'      -> [:config :features]
            '{:users {{:id 1} {:name'     -> [:users]"
  [text cursor-pos]
  (let [before-cursor (subs text 0 cursor-pos)
        tokens (re-seq #":[^\s,\"{}()\[\]]+|\{|\}" before-cursor)]
    (loop [tokens     tokens
           path       []
           brace-stack []
           pending-kw nil]
      (if-let [tok (first tokens)]
        (cond
          (= tok "{")
          (if pending-kw
            (recur (rest tokens)
                   (conj path pending-kw)
                   (conj brace-stack :nesting)
                   nil)
            (recur (rest tokens)
                   path
                   (conj brace-stack :literal)
                   nil))
          (= tok "}")
          (let [brace-type (peek brace-stack)]
            (recur (rest tokens)
                   (if (= brace-type :nesting)
                     (if (seq path) (pop path) [])
                     path)
                   (if (seq brace-stack) (pop brace-stack) [])
                   nil))
          :else
          (recur (rest tokens)
                 path
                 brace-stack
                 (keyword (subs tok 1))))
        path))))

^:rct/test
(comment
  ;; extract-context-path: simple nesting
  (extract-context-path "{:users {:name" 10) ;=> [:users]

  ;; extract-context-path: deeper nesting
  (extract-context-path "{:config {:features {:" 22)
  ;=> [:config :features]

  ;; extract-context-path: indexed lookup stays at same level
  (extract-context-path "{:users {{:id 1} {:na" 21) ;=> [:users]

  ;; extract-context-path: a namespaced key
  (extract-context-path "{:member {:me/profile {:" 24) ;=> [:member :me/profile]

  ;; extract-context-path: root level
  (extract-context-path "{:" 2) ;=> []
  )

(defn get-current-keyword-prefix
  "Get the partial keyword being typed at cursor position.
   Returns {:prefix string :start-pos int} or nil."
  [text cursor-pos]
  (when (and text (pos? cursor-pos) (<= cursor-pos (count text)))
    (let [before-cursor (subs text 0 cursor-pos)
          last-colon (str/last-index-of before-cursor ":")
          prefix (when last-colon
                   (let [after-colon (subs before-cursor last-colon)]
                     (when (re-matches #":[^\s,\"{}()\[\]]*" after-colon)
                       after-colon)))]
      (when prefix
        {:prefix prefix
         :start-pos last-colon}))))

^:rct/test
(comment
  ;; get-current-keyword-prefix: typing a keyword
  (get-current-keyword-prefix "{:na" 4) ;=> {:prefix ":na" :start-pos 1}
  (get-current-keyword-prefix "{:post/ti" 9) ;=> {:prefix ":post/ti" :start-pos 1}

  ;; get-current-keyword-prefix: no keyword context
  (get-current-keyword-prefix "{foo" 4) ;=> nil
  )

(defn filter-completions
  "Filter schema keys by prefix."
  [schema-keys prefix]
  (let [prefix-lower (str/lower-case (or prefix ":"))]
    (->> schema-keys
         (filter #(str/starts-with? (str/lower-case (str %)) prefix-lower))
         (sort-by str)
         (take 10))))

^:rct/test
(comment
  ;; filter-completions: filters by prefix
  (filter-completions #{:name :email :id} ":na") ;=> [:name]

  ;; filter-completions: empty prefix returns all sorted
  (filter-completions #{:b :a} ":") ;=> [:a :b]
  )

(defn apply-completion
  "Apply selected completion, returns new text and cursor position."
  [text cursor-pos autocomplete]
  (let [{:keys [completions selected start-pos]} autocomplete
        completion (nth completions selected)
        new-text (str (subs text 0 start-pos)
                      (str completion)
                      (subs text cursor-pos))
        new-cursor-pos (+ start-pos (count (str completion)))]
    {:text new-text
     :cursor-pos new-cursor-pos}))

^:rct/test
(comment
  ;; apply-completion: replaces prefix with completed keyword
  (apply-completion "{:na}" 4
                    {:completions [:name] :selected 0 :start-pos 1})
  ;=> {:text "{:name}" :cursor-pos 6}
  )
