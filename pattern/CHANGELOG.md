# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- `sg.flybot.lasagna.pattern.sandbox`: compile options for untrusted patterns (whitelisted predicates, no code evaluation, nesting limit), moved from `remote` so other components can share it - [#41](https://github.com/flybot-sg/lasagna-pattern/issues/41).
- `:opaque` compile option: `(fn [v])`. A match does not look into a value it flags, under a key or in a sequence alike. Each variable under one binds an `Unknown` (`unknown?`), and the result's `:opaque` maps the path of each such value to the value. A test of one, a second binding of a variable bound to an `Unknown`, or `:not` of a match that met one fails with matcher type `:opaque`: the match may pass or fail. `:or` takes any match over that failure - [#73](https://github.com/flybot-sg/lasagna-pattern/issues/73).
- `(? :or ...)`, `(? :not ...)`, `(? :case ...)` and `(? :var ...)` take a plain value where they take a matcher, e.g. `(? :not "open")` for `(? :not (? :val "open"))`. `:case` and `:var` take `?x` as their symbol, e.g. `(? :case ?type :a 1)` - [#80](https://github.com/flybot-sg/lasagna-pattern/issues/80).
- `compile-failure`: the failure of what `compile-pattern` returned for a pattern that does not compile or fit its schema, so a caller can refuse it before it runs anything - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- `:max-steps` compile option: a match that takes more steps through sequences fails with matcher type `:pattern`. `sandbox/opts` sets it to 1 000 000.

### Changed

- `?_*` at the end of a sequence pattern does not visit what is left, and a lazy sequence in which nothing is replaced is not copied. `[(?x* :take 3) ?_*]` realizes the first elements of a lazy sequence only, where it used to realize all. An `:opaque` value among those left is not in the result's `:opaque`.
- `sg.flybot.pullable` is now `sg.flybot.lasagna.pattern`, and its `impl`, `malli`, `schema` and `util` are under it, e.g. `sg.flybot.pullable.malli` is now `sg.flybot.lasagna.pattern.malli`. Change the namespace in each `require` - [#82](https://github.com/flybot-sg/lasagna-pattern/issues/82).
- `$` in a `match-fn` body is the matched value, not the raw input. It holds the `:default` values and the result of a transform such as `:regex`, a `:schema` trims it, and on an `ILookup` the matcher puts only the looked-up keys in it - [#64](https://github.com/flybot-sg/lasagna-pattern/issues/64).
- With a `:schema`, a bound variable held every key of its value. The matcher now drops the undeclared keys - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- A `[:map-of K V]` schema trims each value to `V` instead of passing it through whole - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- A set schema such as `[:set [:map ...]]` trims each element, as a vector schema does - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- With a `:schema`, the matcher no longer turns a list or lazy seq in `:val` into a vector - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- With a `:schema`, the matcher drops a collection where the schema declares no map or seq, such as a vector under a record schema. It used to pass it through whole - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- Give a Malli schema through `pm/schema`, e.g. `{:schema (pm/schema [:map [:name :string]])}`, with `pm` for `sg.flybot.lasagna.pattern.malli`. A plain map such as `{:name :string}` works as before. Any other schema throws. A Malli schema counted as `:any` when `sg.flybot.pullable.malli` was not loaded, so it checked and trimmed nothing. A form without `m/schema`, such as `[:map-of K V]`, was read as a built-in form that ignores `K` - [#86](https://github.com/flybot-sg/lasagna-pattern/issues/86).
- Malli `:or`, `:orn`, `:multi`, `:and`, `:ref`, registry keys, `:merge` and sequence schemas such as `[:* ...]` counted as `:any`, so they checked and trimmed nothing. A union now keeps the keys one of its alternatives declares, an `:and` keeps only what each of its schemas allows, a reference works as the schema it names, and a `:schema` or a `:ref` in a sequence schema is one element - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- A record schema checks and trims every key, not only keywords - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- A pattern element past the end of a `[:tuple ...]` schema is refused - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- A failure `:reason` holds no matched data, and with a `:schema` a failure's `:value` is nil - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- A pattern that does not compile or does not fit the schema compiles to a matcher that fails with matcher type `:pattern`, e.g. an unknown matcher type, a predicate the sandbox refuses, a seq pattern on a map, or a lookup key with a wrong value such as `{{:id "1"} ?u}` where the key schema wants an int. Only a key or position the schema does not declare stays `:schema`, with the reason `Key K not in schema` for a key. Every compile failure used to be `:schema`: a client that reads them that way must accept `:pattern` too - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- A Malli `:map-of` whose key schema is an `:or` or an `:orn` refuses a key with the reason of the alternative it is closest to, e.g. `Invalid key: [nil {:n ["should be a string"]}]`. A vector key with a nil where no alternative takes one, or a value where they take a nil, is `:schema`: `Key not in schema` - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- A lookup key with a field that the key schema of its `:map-of` does not declare fails to compile with matcher type `:schema`, unless the schema of the value hides nothing, such as `:any` or `:map`. With `[:map-of [:map [:id :int]] [:map [:name :string]]]`, declare `:x` to look up `{:id 1 :x 2}`.
- The reason of an undeclared key says what is undeclared in it, e.g. `Key not in schema: {:x ["disallowed key"]}`. A reason names a key only when it is a name or a number, as a lookup key holds data - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- A map key that holds a variable, such as `{{:id ?id} ?user}`, fails to compile with matcher type `:pattern`. The matcher looked the key up as it is, so the variable never bound - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- `?x?` outside a sequence, such as `{:a ?x?}`, fails to compile with matcher type `:pattern`. It used to match as `{:a ?x}`. Write `{:a ?x}`, which binds nil when the key is missing - [#80](https://github.com/flybot-sg/lasagna-pattern/issues/80).

### Removed

- `:ilookup`, the property of a Malli `:vector` or `:sequential`. It is ignored, so a lookup by key under it fails as `:pattern`. Use a `:map-of` - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70):

  | Before | After |
  |---|---|
  | `[:vector {:ilookup true} X]` | `[:or [:vector X] [:map-of :map X]]` |
  | `[:vector {:ilookup K} X]` | `[:or [:vector X] [:map-of K X]]` |

- `register-schema-rule!` and the built-in vector and set forms, such as `[:or ...]`, `[:optional s]`, `[:number]` and `#{:a :b}`. Write the schema in Malli, through `pm/schema`. Without Malli, `(seq-of {:id :number})`, from `sg.flybot.lasagna.pattern.schema`, replaces `[{:id :number}]` - [#86](https://github.com/flybot-sg/lasagna-pattern/issues/86).
- `sg.flybot.pullable.malli` no longer makes Malli schemas `Wireable`. `(form (pm/schema s))`, with `form` from `sg.flybot.lasagna.pattern.schema`, is the schema as data - [#86](https://github.com/flybot-sg/lasagna-pattern/issues/86).

### Fixed

- Malli schemas no longer drop a map, a list or a set that they accept: `:enum`, `:=`, `:not=`, `:andn`, `:function`, `:malli.core/default`, `empty?`, `associative?`, `indexed?`, `ifn?` and a `nil` key. `:not=`, `:function`, `associative?` and `ifn?` let every field pass - [#90](https://github.com/flybot-sg/lasagna-pattern/issues/90).
- A lookup key that the key schema cannot check, such as `"a"` with `pos?`, is refused. It threw - [#90](https://github.com/flybot-sg/lasagna-pattern/issues/90).
- A core form with an argument it does not take, such as `(? :not :admin :owner)`, `(? :or ?x even?)` or `(? :repeat (? :any) :mx 3)`, fails as `:pattern`. It ignored that argument - [#80](https://github.com/flybot-sg/lasagna-pattern/issues/80).
- A pattern that lost a part of itself fails as `:pattern`: a key twice in `(? :map ...)`, a variable under `(? :repeat ...)`, `:take` with `:skip`, `:skip` on a variable that binds, a `:take` or `:skip` value that is no count, a symbol as the function of `(? :sub ...)`, `(? :update ...)`, `(? :filter ...)` or `(? :first ...)`, a list such as `(? or 1 2)`, and `?x*` outside a sequence - [#80](https://github.com/flybot-sg/lasagna-pattern/issues/80).
- A part of a sequence, such as `?x*` or `(? :term)`, as a step of `(? :-> ...)` fails as `:pattern`. The next step got an internal value - [#80](https://github.com/flybot-sg/lasagna-pattern/issues/80).
- A sequence pattern matches a map entry or a record, e.g. `[[?k ?v]]` on `{:a 1}`. It threw - [#80](https://github.com/flybot-sg/lasagna-pattern/issues/80).
- `:when` and `:default` on `?x*`, `?x+` and `?x?` apply to each element, e.g. `[(?x* :when odd?)]`. They dropped the quantifier, so the variable matched exactly one element - [#80](https://github.com/flybot-sg/lasagna-pattern/issues/80).
- `:default` on `?x?` applies when the element is missing: `[?a (?b? :default 0)]` on `[1]` binds `b` to 0. It bound nothing. The options after `:default` apply to the default, and the ones before it do not run. `$` holds no element for it - [#87](https://github.com/flybot-sg/lasagna-pattern/issues/87).
- `(? :var ?_ 1)` and `(? :case ?_ :a 1)` fail with a reason that says they need a name - [#87](https://github.com/flybot-sg/lasagna-pattern/issues/87).
- `(?x+ :take 0)` fails with a reason about `:take`. It named `:repeat`, which is not in the pattern - [#87](https://github.com/flybot-sg/lasagna-pattern/issues/87).
- `(? :seq ...)` takes any pattern or plain value as an element, as a vector does. `(? :seq ?x)` bound an internal value - [#80](https://github.com/flybot-sg/lasagna-pattern/issues/80).
- With a `:schema`, `(? :sub :secret)` read a key the schema does not declare, from a map under a leaf or under a union with a leaf such as `[:or :string [:map [:name :string]]]`. `(? :sub f)` now needs a function there, else the pattern fails as `:pattern` - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- With a `:schema`, a variable bound at two places, such as `{:a ?x :b ?x}`, compares what the schema declares at both. A difference in a field the schema does not declare failed the match, so a client could test that field - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- With a Malli `:multi` schema, a value kept the keys that any branch declares, and a pattern could read or test them. It now has the keys of its own branch, or of `:malli.core/default`, and none when no branch has its tag - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- With `:opaque`, a flagged value in a `[:tuple ...]` matched with a variable-length element, such as `[?a ?r*]`, was dropped without a trace. The result's `:opaque` holds it - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- In `sandbox/safe-predicates`, `pos?`, `neg?`, `zero?`, `even?`, `odd?` and `empty?` are false for a value they do not take, such as `(?n :when pos?)` on a string, so `:or` takes its next alternative. They threw - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- A literal or nil given as the whole pattern fails with matcher type `:pattern`. Calling the result threw - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- The `:reason` of a `:regex` failure no longer holds the string - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- A failure inside a sequence element holds its path, such as `[1 :a]` for `[?x {:a 2}]` on `[1 {:a 3}]`, and a binding conflict in a map holds its key. The path was nil - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- A variable with an option no handler knows, such as `(?x :whne pos?)`, or with an option and no value, fails to compile with matcher type `:pattern`. The matcher dropped the option and bound any value - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- Under a `:schema`, `(? :or ...)`, `(? :not ...)` and `(? :case ...)` compile. They failed with "Schema violation: pattern :or vs schema :map". Each variable is trimmed by the schema of the place that bound it, so under `:or` by the alternative that matched - [#76](https://github.com/flybot-sg/lasagna-pattern/issues/76).
- A `[:tuple ...]` schema trims each element to the schema at its position. It used the first position's schema for every element - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- A greedy var with an option, such as `(?x*! :take 2)`, compiles. It threw "No value supplied for key: :greedy" - [#67](https://github.com/flybot-sg/lasagna-pattern/issues/67).
- A schema violation message shows each type with one colon, such as `pattern :map vs schema :string`. It showed two - [#67](https://github.com/flybot-sg/lasagna-pattern/issues/67).
- A type mismatch reason names `nil`, as in `expected map, got nil`. It ended on "got" with nothing after it - [#67](https://github.com/flybot-sg/lasagna-pattern/issues/67).
- Data in a pattern stays as written: the value of a variable's option such as `:default`, `(? :val ...)`, a predicate and a `:case` key. `{:a (?x :default [])}` bound `x` to `(? :seq (? :term))`, and a `:case` key such as `{}` bound its symbol to a function. A rule of the `:rules` option no longer applies in an option's value - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- With a `:schema`, a test of a whole value, such as `(? :val {:a 1})` or `(? :pred empty?)`, sees only what the schema declares. Under a union with a leaf such as `[:or :string [:map [:a :int]]]`, it saw every key, so a client could test the others. A `(? :-> ...)` that starts with a matcher of seq elements, such as `(? :one ...)`, is refused there - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- A symbol that starts with `?` but is no variable, such as `?x!` or `?x?*`, fails to compile with matcher type `:pattern`, as does a `:default` or a `:case` key that holds a variable. Such a symbol matched as a plain value - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).
- A list pattern on a map gives a vector when it changes an entry to another kind of value. It threw - [#100](https://github.com/flybot-sg/lasagna-pattern/issues/100).
- With a `:schema`, `:when`, `:default`, `(? :pred ...)` and `(? :val nil)` work where the schema declares a map, a list or a union. They failed with a schema violation - [#98](https://github.com/flybot-sg/lasagna-pattern/issues/98).

## [0.1.4] - 2026-09-25

### Added

- Runs on [ClojureCLR](https://github.com/clojure/clojure-clr); `bb cljr-test pattern` runs both suites there. Malli and SCI stay JVM/JS only - [#34](https://github.com/flybot-sg/lasagna-pattern/issues/34).
- `{:ilookup <key-schema>}` and `[:map-of <key-schema> V]` reject a non-conforming lookup key at compile time. Schema rules can return `:key-error` - [#38](https://github.com/flybot-sg/lasagna-pattern/issues/38).

### Changed

- Malli `[:map-of K V]` is typed as a map, not `:any`, so value patterns are checked against `V` - [#38](https://github.com/flybot-sg/lasagna-pattern/issues/38).

### Fixed

- `bb test pattern` runs the clojure.test suite again, through kaocha; it had run RCT only since kaocha was dropped - [#36](https://github.com/flybot-sg/lasagna-pattern/issues/36).

## [0.1.3] - 2026-02-27

### Fixed

- Schema violations return `:schema-violation` (HTTP 403) instead of `:execution-error` (HTTP 500) — `compile-pattern` returns a failing matcher instead of throwing `ExceptionInfo`

## [0.1.2] - 2026-02-23

### Changed

- Installation documented with Clojars coordinates (`sg.flybot/lasagna-pattern`) instead of a git dependency

## [0.1.1] - 2026-02-23

### Fixed

- `sg.flybot.pullable.malli` marked `^:no-doc` — hidden from the cljdoc API listing

## [0.1.0] - 2026-02-19

### Added

- Core pattern DSL: `match-fn`, `rule`, `apply-rules`
- Variable binding (`?x`), wildcards (`?_`), optional (`?x?`), quantifiers (`?x*`, `?x+`)
- Map matching with passthrough semantics and ILookup support
- Sequence matching with zipper-based traversal and backtracking
- Extended variable options: `:when`, `:default`, `:take`, `:skip`
- Schema validation system with built-in and Malli integration
- Cross-platform CLJ/CLJS support via `.cljc`
- SCI-based sandboxed evaluation
- Extensible rewrite rules and matcher registry
