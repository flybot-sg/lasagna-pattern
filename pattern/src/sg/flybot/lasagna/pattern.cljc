(ns sg.flybot.lasagna.pattern
  "Public API for the lasagna pattern matching library."
  (:require [sg.flybot.lasagna.pattern.impl :as impl]
            [sg.flybot.lasagna.pattern.schema :as schema]))

;;=============================================================================
;; Core API
;;=============================================================================

(defn failure?
  "Predicate for MatchFailure records.

   MatchFailure fields:
   - :reason  - Human-readable message
   - :path    - Vector of keys/indices to failure location
   - :value   - The value that failed

   Example:
     (let [result ((match-fn {:a ?x} ?x) \"not a map\")]
       (when (failure? result)
         (:reason result)))  ;=> \"expected map, got ...\""
  [x]
  (impl/failure? x))

(defn register-var-option!
  "Register a custom option handler for extended matching variables.

   Extended vars have syntax: (?x :opt1 val1 :opt2 val2 ...)
   Each option handler receives the option value and returns a pattern to chain.

   Built-in options:
   - :when <pred>    - Add predicate check
   - :default <val>  - Substitute default for nil

   The chained pattern sits inside the variable binding, so the variable
   binds the chain's result rather than the raw matched value.

   Example - register an :extract option:
     (register-var-option! :extract
       (fn [k] (list '? :sub k)))

     ;; The option value arrives unevaluated, so pass something already
     ;; callable (a keyword here). Only (? :pred ...) resolves symbols.
     ((match-fn {:user (?n :extract :name)} ?n)
      {:user {:name \"alice\"}})  ;=> \"alice\""
  [option handler]
  (impl/register-var-option! option handler))

(defn get-schema-info
  "What `schema`, a value of the :schema option, declares at its first level.
   Throws for anything else.

   Example:
     (get-schema-info {:name :string :age :number})
     ;=> {:type :map,
     ;    :child-schema fn,
     ;    :valid-keys #{:name :age}}"
  [schema]
  (schema/get-schema-info schema))

(defmacro match-fn
  "Create a pattern-matching function. Returns body result on match, MatchFailure on failure.
   The pattern compiles each time this form runs, so make the function once, e.g. with def.

   Pattern syntax:
     ?x       - Bind to symbol x
     ?_       - Wildcard (no binding)
     ?x?      - Optional (0-1)
     ?x* ?x+  - Zero/one-or-more (lazy)
     ?x*! ?x+!- Zero/one-or-more (greedy)
     {}       - Map pattern
     []       - Sequence pattern

   Compile options (optional third argument):
     :rules   - custom rewrite rules (prepended to defaults)
     :only    - use only these rules, ignoring defaults
     :schema  - what the data may contain: (pm/schema <Malli schema>), where pm
                is sg.flybot.lasagna.pattern.malli, or a plain map such as
                {:name :string}. A pattern that asks for anything else is
                refused, and of the source data the result keeps only what the
                schema declares. A value that a transformation such as :regex,
                :sub or the :default of a variable makes from it is kept whole
                in the variables and in $, as without a schema. The functions
                of a :sub and a :when get only what the schema declares.
                An object that lists its items and is no Clojure collection
                comes out as a view that lists and looks up only that; one
                that can only be looked up in stays as it is.
                Where the schema declares a list, the view passes each lookup,
                such as by {:id 1} or by position, on to the object and trims
                the item found. Where each position has its own schema, that is
                the one of the position the object lists the item at, whatever
                the key; an item that is not listed keeps only what is declared
                by every position that can hold a value of its kind.
                A map pattern looks items up in such an object too, by position
                or by a map of fields the items declare.
                A Malli schema without pm/schema throws.
     :resolve - custom symbol resolver (fn [sym] -> value)
     :eval-fn - custom form evaluator (fn [form] -> value)
     :opaque  - (fn [v]) flags the values a match does not look into,
                see compile-pattern

   Special binding: $ is bound to the matched/transformed value.

   Examples:
     ((match-fn {:a ?a :b ?b} (+ ?a ?b)) {:a 1 :b 2})  ;=> 3
     ((match-fn [?first ?rest*] ?rest) [1 2 3])        ;=> (2 3)
     ((match-fn {:a ?x} (assoc $ :sum ?x)) {:a 1 :b 2});=> {:a 1 :b 2 :sum 1}

     ;; With a schema
     ((match-fn {:user ?u} ?u {:schema (pm/schema [:map [:user [:map [:name :string]]]])})
      {:user {:name \"alice\" :age 30}}) ;=> {:name \"alice\"}

     ;; The schema describes the source data, not what a pattern makes of it
     ((match-fn {:email (? :var ?m (? :regex #\"(.+)@(.+)\"))} ?m
                {:schema {:email :string}})
      {:email \"a@b\"}) ;=> [\"a@b\" \"a\" \"b\"]

   Failure handling:
     (let [result ((match-fn {:x ?x} ?x) \"bad\")]
       (when (failure? result)
         (:reason result)))  ; human-readable error"
  ([pattern body] `(impl/match-fn ~pattern ~body))
  ([pattern body opts] `(impl/match-fn ~pattern ~body ~opts)))

;;=============================================================================
;; Rule-based Transformation
;;=============================================================================

(defmacro rule
  "Create a transformation rule: pattern → template.

   Returns a function that:
   - On match: returns template with ?vars substituted
   - On no match: returns nil

   Examples:
     ;; Algebraic simplification
     (def double-to-add (rule (* 2 ?x) (+ ?x ?x)))
     (double-to-add '(* 2 5))  ;=> (+ 5 5)
     (double-to-add '(* 3 5))  ;=> nil"
  [pattern template]
  `(impl/rule ~pattern ~template))

(defn apply-rules
  "Apply rules recursively throughout a data structure (bottom-up).
   Each node is transformed by the first matching rule.

   Example:
     (def simplify-mul-2 (rule (* 2 ?x) (+ ?x ?x)))
     (def simplify-add-0 (rule (+ 0 ?x) ?x))

     (apply-rules [simplify-mul-2 simplify-add-0]
                  '(+ 0 (* 2 y)))
     ;=> (+ y y)"
  [rules data]
  (impl/apply-rules rules data))
