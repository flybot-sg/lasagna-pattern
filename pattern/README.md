# pattern

[![lasagna-pattern](https://img.shields.io/clojars/v/sg.flybot/lasagna-pattern.svg)](https://clojars.org/sg.flybot/lasagna-pattern) ![CI](https://github.com/flybot-sg/lasagna-pattern/actions/workflows/ci.yml/badge.svg) ![License: Unlicense](https://img.shields.io/badge/license-Unlicense-blue.svg)

Part of the [Lasagna Pattern](https://github.com/flybot-sg/lasagna-pattern) toolbox.

A pattern language to match and transform Clojure data. It only reads: no I/O, no storage, no HTTP.

## Rationale

A pattern describes *what* you want from nested data, not *how* to walk it:

- **Declarative**: a pattern has the shape of the data.
- **Variables**: a match binds values to names.
- **Constraints**: predicates and defaults filter a match.
- **Lazy data**: a map pattern works on any `ILookup`, such as a database or a collection.
- **Schema**: an optional schema, Malli or built-in, checks the pattern at compile time and trims the result.
- **Cross-platform**: `.cljc` throughout, on CLJ, CLJS and [ClojureCLR](https://github.com/clojure/clojure-clr).

## Installation

```clojure
;; deps.edn
{:deps {sg.flybot/lasagna-pattern {:mvn/version "RELEASE"}}}

;; Leiningen
[sg.flybot/lasagna-pattern "RELEASE"]
```

The only required dependency is `org.clojure/clojure`. Optional: `org.babashka/sci` (sandboxed eval, required on CLJS) and `metosin/malli` (schemas). ClojureCLR has neither: it uses `resolve`/`eval` and the built-in schema rules.

## Usage

`match-fn` and `rule` are macros: they quote their pattern, so write it without a quote.

### Basic matching

```clojure
(require '[sg.flybot.lasagna.pattern :refer [match-fn rule apply-rules failure?]])

;; the body sees the bindings
((match-fn {:name ?n :age ?a} {:name ?n :age ?a}) {:name "Alice" :age 30})
;=> {:name "Alice", :age 30}

((match-fn {:name ?n} ?n) {:name "Alice"})
;=> "Alice"

;; $ is the matched value
((match-fn {:a ?x} (assoc $ :sum ?x)) {:a 1 :b 2})
;=> {:a 1, :b 2, :sum 1}
```

### Constraints

```clojure
;; :when checks a predicate
(def adult (match-fn {:age (?a :when #(>= % 18))} ?a))
(adult {:age 25})  ;=> 25
(adult {:age 10})  ;=> MatchFailure

;; :default replaces nil
((match-fn {:name (?n :default "Anonymous")} ?n) {})
;=> "Anonymous"

;; options run in the order written
((match-fn {:a (?x :default 5 :when number?)} ?x) {})  ;=> 5
((match-fn {:a (?x :when number? :default 5)} ?x) {})  ;=> MatchFailure
```

### Map values

```clojure
;; a literal checks equality
((match-fn {:type :user} $) {:type :user :name "Alice"})
;=> {:type :user, :name "Alice"}

;; a predicate goes in :when
((match-fn {:age (?a :when even?)} ?a) {:age 30})  ;=> 30

;; (? :regex re) matches a string and gives its groups
((match-fn {:phone (? :regex #"(\d{3})-(\d{4})")} $) {:phone "555-1234"})
;=> {:phone ["555-1234" "555" "1234"]}
```

A set is not a pattern: `{:status #{:active}}` fails with "Sets are not supported as patterns".

### Sequence patterns

```clojure
((match-fn [?a ?b] [?a ?b]) [1 2])
;=> [1 2]

;; head and rest, zero or more
((match-fn [?first ?rest*] {:first ?first :rest ?rest}) [1 2 3 4])
;=> {:first 1, :rest (2 3 4)}

;; one or more
((match-fn [?items+] ?items) [1 2 3])  ;=> (1 2 3)
((match-fn [?items+] ?items) [])       ;=> MatchFailure

;; optional element, nil when absent
((match-fn [?a ?b?] [?a ?b]) [1])    ;=> [1 nil]

;; ?_ matches without binding
((match-fn [?_ ?second] ?second) [1 2])  ;=> 2

;; the same variable must bind equal values
((match-fn [?x ?x] ?x) [1 1])  ;=> 1
((match-fn [?x ?x] ?x) [1 2])  ;=> MatchFailure
```

### Transformation rules

```clojure
(def double-to-add (rule (* 2 ?x) (+ ?x ?x)))
(double-to-add '(* 2 5))  ;=> (+ 5 5)
(double-to-add '(* 3 5))  ;=> nil

;; apply-rules rewrites bottom-up
(def simplify-add-0 (rule (+ 0 ?x) ?x))
(apply-rules [double-to-add simplify-add-0] '(+ 0 (* 2 y)))
;=> (+ y y)
```

### Failures

```clojure
(let [result ((match-fn {:x ?x} ?x) "not a map")]
  (when (failure? result)
    (select-keys result [:reason :path :value])))
;=> {:reason "expected map, got java.lang.String", :path [], :value "not a map"}
```

## Pattern Syntax

### Variables

| Pattern | Description |
|---------|-------------|
| `?x` | Bind value to `x` |
| `?_` | Wildcard (match anything, no binding) |
| `?x?` | Optional (0-1 elements, sequences only) |
| `?x*` | Zero or more, as few as possible |
| `?x+` | One or more, as few as possible |
| `?x*!` | Zero or more, as many as possible |
| `?x+!` | One or more, as many as possible |

### Variable options

| Pattern | Description |
|---------|-------------|
| `(?x :when pred)` | Match only when `(pred x)` |
| `(?x :default val)` | Replace nil with `val` |
| `(?x* :take N)` | Take up to N elements. Pair with `?_*` for the rest |
| `(?_ :skip N)` | Skip exactly N elements |

Options run in the order written. On `?x*` and `?x+`, `:when` and `:default` apply to each element, and the first element that fails `:when` ends the run: `[(?x*! :when odd?) ?_*]` binds the odd elements at the start. An unknown option, or a value an option does not take, fails the pattern.

### Structural patterns

| Pattern | Description |
|---------|-------------|
| `{}` | Map pattern, on a map or any `ILookup` |
| `[]` | Sequence pattern, on any seqable |
| `{{:id 1} ?result}` | Lookup by a key that is not a keyword |
| `$` | The matched value, in a `match-fn` body |

## Map Matching

```clojure
;; on a map, $ holds the keys the pattern does not name
((match-fn {:a ?x} $) {:a 1 :b 2 :c 3})
;=> {:a 1, :b 2, :c 3}

;; any value can be a key
((match-fn {{:id 1} ?user} ?user) {{:id 1} :u})  ;=> :u
((match-fn {[0 1] ?cell} ?cell) {[0 1] :c})      ;=> :c

;; a key may not hold a variable
((match-fn {{:id ?id} ?user} ?user) {})
;=> MatchFailure, "Key holds a variable"
```

On an `ILookup` that is not a map, `$` holds only the keys the pattern names, since the matcher cannot list the others.

## Schema Validation

Optional compile-time validation using `:schema` option:

```clojure
;; require sg.flybot.lasagna.pattern.malli before you pass a Malli schema
(require '[sg.flybot.lasagna.pattern.malli])
(require '[malli.core :as m])

((match-fn {:name ?n} ?n {:schema (m/schema [:map [:name :string]])})
 {:name "alice"})
;=> "alice"

;; a map pattern on a vector needs :ilookup
(def api-schema
  (m/schema [:map [:users [:vector {:ilookup true}
                           [:map [:id :int] [:name :string]]]]]))
'{:users ?all}             ; valid with or without :ilookup
'{:users {{:id 1} ?user}}  ; valid only with :ilookup

;; a key schema in place of true checks each key
(def strict-schema
  (m/schema [:map [:users [:vector {:ilookup [:map {:closed true} [:id :int]]}
                           [:map [:id :int] [:name :string]]]]]))
'{:users {{:id "1"} ?user}}   ; fails as :pattern: "should be an integer"
'{:users {{:name "A"} ?user}} ; fails as :schema: Key not in schema
```

`[:map-of K V]` checks keys against `K` the same way. Give each other Malli form as an `m/schema`. A raw form such as `[:vector X]` inside a plain map is a schema no rule knows: it refuses map and seq patterns.

A schema also trims the result. `$` and each variable keep only what the schema declares. A variable is trimmed by the schema of the place that bound it: under `(? :or ...)`, by the alternative that matched. A union such as `[:or ...]` keeps a key one of its alternatives declares. A Malli `[:multi ...]` keeps the keys its branch for the value declares, and no key when no branch has the value's tag. A pattern may name a key of any branch: `?pw` is nil on a value whose branch does not declare `:pw`. A collection with `:ilookup` inside such a value is the exception: a pattern that names its key, such as `{:comments ?cs}`, reads the fields any branch declares for it. Give it the same fields in every branch. `:any`, `:map` and `:seq` keep a value whole. A collection where the schema declares a leaf is dropped. A failure's `:value` is nil.

```clojure
((match-fn {:user ?u} [$ ?u] {:schema {:user {:name :string}}})
 {:user {:name "Alice" :age 30}})
;=> [{:user {:name "Alice"}} {:name "Alice"}]
```

## API Reference

### Core

| Function | Kind | Signature | Description |
|----------|------|-----------|-------------|
| `match-fn` | Macro | `[pattern body]` or `[pattern body opts]` | A function that matches data and returns `body` with the bindings |
| `rule` | Macro | `[pattern template]` | A function that rewrites what matches `pattern` into `template`, else nil |
| `apply-rules` | Fn | `[rules data]` | Apply rules to every form of `data`, bottom-up |
| `failure?` | Fn | `[x]` | Predicate for MatchFailure records |

### Options (`match-fn` / `compile-pattern`)

| Option | Description |
|--------|-------------|
| `:schema` | Malli or built-in schema: checks the pattern at compile time and trims the result |
| `:rules` | Custom rewrite rules, run before the default ones |
| `:only` | Replace all default rules with these |
| `:resolve` | Custom symbol resolver `(fn [sym])` |
| `:eval-fn` | Custom form evaluator `(fn [form])` |
| `:opaque` | `(fn [v])`. A match does not look into a value it flags. Each variable under one binds an `Unknown`, and the result's `:opaque` maps the path of each such value to it. A test of one, a second binding of a variable bound to an `Unknown`, or `:not` of a match that met one fails with matcher type `:opaque`. `:or` takes any match over that failure |

### Untrusted patterns (`sg.flybot.lasagna.pattern.sandbox`)

Compile a pattern from an untrusted source, such as a client, with `sandbox/opts` merged into the options. Then `:when` takes only `safe-predicates` (type and value checks), and a `fn` form fails. Each takes any value: `pos?` of a string is false. If a predicate you add with `resolver` throws, the exception goes to the caller. `check-depth!` throws on a pattern nested deeper than 100 levels, its keys included.

| Var | Description |
|-----|-------------|
| `opts` | `{:resolve safe-resolve :eval-fn safe-eval}` |
| `safe-predicates` | Whitelisted predicate symbols |
| `resolver` | `[allowed]` → a `:resolve` fn for a custom whitelist |
| `check-depth!` | `[pattern]` or `[pattern limit]`, throws when too deep |
| `too-deep?` | Same arguments, returns a boolean |

### Extension

| Function | Signature | Description |
|----------|-----------|-------------|
| `register-var-option!` | `[key handler-fn]` | Register custom variable option (like `:when`) |
| `register-schema-rule!` | `[rule-fn]` | Register custom schema type inference |
| `get-schema-info` | `[schema]` | Query schema type and structure |

## Development

```bash
bb test pattern    # Run full test suite (Kaocha + RCT)
bb rct pattern     # Run RCT tests only
bb dev pattern     # Start REPL
bb cljs-test pattern   # Run the clojure.test suite on node
bb cljr-test pattern   # Run every suite on ClojureCLR (needs cljr)
```

See `docs/internals.md` for core forms, extension handlers, symbol resolution, and gotchas, and `docs/performance-analysis.md` for compile and match costs.
