# Pattern Internals

The parts of `pattern` below the [README](../README.md): the core forms patterns compile to, the extension handlers, how symbols in patterns are resolved, and a few gotchas.

## Core forms

`match-fn` rewrites the sugar syntax into `(? :type ...)` forms and compiles those into matcher functions. The forms can also be written directly in a pattern:

| Form | Description |
|---|---|
| `(? :pred fn)` | Predicate match |
| `(? :val value)` | Exact value equality |
| `(? :any)` | Match anything |
| `(? :var sym matcher)` | Bind the matcher's result to `sym` |
| `(? :map k1 m1 k2 m2 ...)` | Map matcher |
| `(? :seq m1 m2 ...)` | Sequence matcher (zipper-based) |
| `(? :or m1 m2 ...)` | First successful alternative |
| `(? :not matcher)` | Negation |
| `(? :case [sym] k1 m1 ...)` | Case dispatch |
| `(? :-> m1 m2 ...)` | Chain matchers |
| `(? :sub [matcher] fn)` | Transform the value with `fn` |
| `(? :update fn)` | Apply `fn` to the value |
| `(? :regex pattern)` | Regex match, returns groups |
| `(? :filter pred [sym])` | Filter sequence elements |
| `(? :first pred [sym])` | First matching element |
| `(? :one matcher)` | One element, in sequence context |
| `(? :optional matcher)` | Optional element, in sequence context |
| `(? :repeat matcher :min N [:max N] [:as sym] [:greedy])` | Repeat with bounds |
| `(? :term)` | Assert end of sequence |

`:or`, `:not`, `:case` and `:var` take a plain value where they take a matcher: `(? :or "open" ?s)`, `(? :not nil)`. They refuse a plain symbol there. `:case` and `:var` take `?x` or `x` as `sym`. Write `(? :pred even?)` for a predicate and `(? :val x)` for a symbol.

## Extension handlers

- `register-var-option!` takes a keyword and a handler `(fn [option-value] -> pattern)`. The handler gets the value as written, and may return sugar such as `{:a ?a}`. The returned pattern is chained after the base matcher and inside the variable binding, so the variable binds the chain's result rather than the raw value; this is how `:when` and `:default` are implemented. Example: `(register-var-option! :extract (fn [k] (list '? :sub k)))` enables `(?x :extract :name)`, binding `?x` to the `:name` of the matched value.
- `register-schema-rule!` takes `(fn [schema] -> {:type kw, :child-schema fn, :valid-keys set, :key-error fn, :resolve fn} | nil)`. `:type` is `:map`, `:seq` or `:any`; any other type, such as `:string`, is a leaf, which holds no keys or elements. `:child-schema` maps a key or index to its sub-schema, `:valid-keys` restricts the keys of a record schema, and `:key-error` returns nil for a valid key, `{:sg.flybot.pullable.schema/undeclared why}` when the schema does not declare the key (a `:schema` failure, `why` naming what it lacks or nil), or why a declared key has a wrong value (a `:pattern` failure). `:positional? true` marks a schema whose `:child-schema` takes an element's position in the data, as a tuple does; it returns nil past the last position. `:resolve` maps a value to the info that describes it, for a union that tells its alternatives apart by the value, as Malli `:multi` does. Rules are tried last-registered first. A schema no rule knows is the leaf `:unknown`.
- With a schema, the matcher keeps only what the schema declares, in `$`, in each variable and in `restrict-vars`. It drops a collection where the schema declares a leaf, and keeps a value whole under `:any` or a `:map` or `:seq` that declares no keys or elements. A union (`union-info`) keeps a key or element that one of its alternatives declares. Alternatives of different kinds, such as a string or a map, stay apart, and a value meets the alternatives of its own kind. A `:multi` (`tagged-info`) checks a pattern against all its branches and trims a value to its own branch before the match, so a test such as `{:pw "x"}` cannot see a key the branch does not declare.

## Symbol resolution

Symbols inside `:when` predicates and function forms are resolved in this order:

1. The `:resolve` / `:eval-fn` options, when given.
2. SCI, when `org.babashka/sci` is on the classpath. This is detected on CLJ only; on CLJS, SCI has to be wired through `:resolve` / `:eval-fn`.
3. `clojure.core/resolve` and `eval`, on CLJ only.

`(? :pred ...)`, which is what `:when` compiles to, is the only form that resolves its argument. On CLJS with neither SCI nor `:resolve`, compiling such a predicate throws; a pattern without one needs no resolver.

## Gotchas

- **`(? :term)` in hand-written sequences.** Vector patterns append it automatically. A hand-written `(? :seq ...)` must end with it, or the matcher will not require the whole sequence to be consumed.
- **`?rest*` returns a list.** Quantified bindings are lists, not vectors. Use `(vec ?rest)` in the body when a vector is needed.
- **Only `(? :pred ...)` resolves symbols.** `(? :sub ...)`, `(? :update ...)`, `(? :filter ...)` and `(? :first ...)` accept any `ifn?`, and a symbol is `ifn?`. So `(? :sub clojure.string/upper-case)` in a quoted pattern applies the *symbol* as a lookup function and yields `nil` instead of resolving it. Pass a value that is already callable: a function object, or a keyword for field extraction. Under a `:schema` other than `:any`, `(? :sub ...)` takes only a function object, as a keyword would read a key the schema does not declare.
