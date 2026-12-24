# Performance

## Compile once

Compiling a pattern costs about 50 times a match. A small map pattern took about 19 µs to compile and match, and 0.4 µs to match once compiled. `match-fn` compiles when its form runs, so keep the function and call it many times:

```clojure
(def m (match-fn {:a ?a :b {:c ?c}} [?a ?c]))  ; compiles once
(m {:a 1 :b {:c 2}})                            ;=> [1 2]
```

## Cost by pattern

| Pattern | Cost |
|---|---|
| A literal, `(? :pred f)` | One check, plus the cost of `f` |
| `{k p ...}` | One lookup per key the pattern names |
| `[p ...]` | One step per element, through a zipper |
| `(? :or p ...)` | The alternatives in order, up to the first match |
| `?x*`, `?x+`, `(? :repeat ...)` | Each length it can take, with the rest of the pattern matched for each |

## Backtracking

A variable-length element tries each length it can take. Several of them in one sequence multiply. On a vector it does not match, `[?a+ ?b+ ?c+ :end]` took 47 ms at 50 elements, 0.44 s at 100 and 6.6 s at 200.

- Put a fixed element between two variable-length ones when you can.
- Put the alternative that matches most often first in `(? :or ...)`.
- `sandbox/check-depth!` limits nesting, not this: a client pattern of this shape can take seconds.

## Lazy sequences

A trailing `?_*` walks every element left. `[(?_ :skip 2) (?page* :take 3) ?_*]` on a lazy seq of 10 000 elements realized all of them to return 3. Page the data at its source.
