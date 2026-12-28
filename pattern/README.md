# pattern

[![lasagna-pattern](https://img.shields.io/clojars/v/sg.flybot/lasagna-pattern.svg)](https://clojars.org/sg.flybot/lasagna-pattern) ![CI](https://github.com/flybot-sg/lasagna-pattern/actions/workflows/ci.yml/badge.svg) ![License: Unlicense](https://img.shields.io/badge/license-Unlicense-blue.svg)

Part of the [Lasagna Pattern](https://github.com/flybot-sg/lasagna-pattern) toolbox.

`pattern` lets you pull what you want from nested data. You write a pattern that has the same shape as the data, and each `?name` in it takes the value found at that place.

You can try it in your browser, on the [pull-playground](https://pattern.flybot.sg).

## Installation

```clojure
;; deps.edn
{:deps {sg.flybot/lasagna-pattern {:mvn/version "RELEASE"}}}

;; Leiningen
[sg.flybot/lasagna-pattern "RELEASE"]
```

## Pull some data

Let's take a blog post:

```clojure
(require '[sg.flybot.lasagna.pattern :refer [match-fn failure?]])

(def post
  {:title  "A wizard is never late"
   :author {:name "Gandalf" :email "gandalf@shire.me"}
   :tags   ["wizard" "time" "shire"]
   :stats  {:views 120 :likes 42}})
```

`match-fn` takes a pattern and a body, and returns a function. We call this function on the data, and we get the body with all the `?name` filled in:

```clojure
(def summary
  (match-fn {:title ?title :author {:name ?author}}
    {:post ?title :by ?author}))

(summary post)
;=> {:post "A wizard is never late", :by "Gandalf"}
```

It also works on a database, if it is behind a [collection](../collection). The key is then the query, such as `{{:id 1} {:title ?title}}`.

## Conditions and defaults

Put a value in the pattern, and the data must have the same one:

```clojure
((match-fn {:title ?title :author {:name "Gandalf"}} ?title) post)
;=> "A wizard is never late"
```

Put a variable in parentheses to give it a condition or a default value:

```clojure
((match-fn {:stats {:likes (?likes :when #(> % 10))}} ?likes) post)
;=> 42

((match-fn {:subtitle (?subtitle :default "none")} ?subtitle) post)
;=> "none"
```

If something does not match, you get a `MatchFailure` that says where:

```clojure
(def result
  ((match-fn {:author {:name "Saruman"}} "found him") post))

(failure? result) ;=> true
(:path result)    ;=> [:author :name]
```

## Lists

A vector is matched by position. Use `*` to take the rest of the list:

```clojure
((match-fn {:tags [?tag ?others*]} {:main ?tag :others ?others}) post)
;=> {:main "wizard", :others ("time" "shire")}
```

| Variable | What it takes |
|---|---|
| `?x` | One element |
| `?x?` | One element or none |
| `?x*` | Any number of elements |
| `?x+` | At least one element |
| `?_`, `?_*` | The same, when you do not need the value |

## Other forms

For what you cannot write with a map or a vector, there are the forms that start with `?`:

| Form | What it does |
|---|---|
| `(? :or "open" "draft")` | Accepts one of these |
| `(? :not nil)` | Accepts everything but this |
| `(? :regex #"(.+)@(.+)")` | Matches a string, and gives you the groups |

For instance, to pull the title only if the post is open or a draft:

```clojure
((match-fn {:title ?title :status (? :or "open" "draft")} ?title)
 {:title "Mellon" :status "draft"})
;=> "Mellon"
```

## Schema

With a [Malli](https://github.com/metosin/malli) schema, you choose what a pattern can read. Add `metosin/malli` to your project, and put `pm/schema` around your schema:

```clojure
(require '[sg.flybot.lasagna.pattern.malli :as pm])

(def schema
  (pm/schema [:map [:users [:vector [:map [:id :int] [:name :string]]]]]))

((match-fn {:users ?all} ?all {:schema schema})
 {:users [{:id 1 :name "Gandalf" :password "mellon"}]})
;=> [{:id 1, :name "Gandalf"}]
```

The password is not in the schema, so it never comes out.

Write a map as a `:map` or a `:map-of`, not as a `:seqable` or an `:every`. Put a `:map` beside a custom type that checks a map, such as `[:and [:map [:id :int]] :app/row]`. Otherwise the map reads as nil.

If you want to accept patterns from a client, use [remote](../remote). It checks them with your schema, and runs them in a sandbox.

## Rewrite rules

You can also use a pattern to rewrite some data, for instance some code:

```clojure
(require '[sg.flybot.lasagna.pattern :refer [rule apply-rules]])

(def double-to-add (rule (* 2 ?x) (+ ?x ?x)))
(def remove-zero   (rule (+ 0 ?x) ?x))

(apply-rules [double-to-add remove-zero] '(+ 0 (* 2 y)))
;=> (+ y y)
```

## ClojureScript

In ClojureScript, a condition such as `:when pos?` needs the `:resolve` option, a function that takes the symbol and returns the function. For `:when #(> % 10)`, add `:eval-fn`, for instance with [SCI](https://github.com/babashka/sci).

## Development

```bash
bb test pattern   # run the tests
bb dev pattern    # start a REPL
```
