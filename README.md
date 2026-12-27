# <img src="examples/pull-playground/resources/public/favicon.svg" width="32" height="32" alt="Lasagna Pattern logo" style="vertical-align: middle;"> Lasagna Pattern

[![lasagna-pattern](https://img.shields.io/clojars/v/sg.flybot/lasagna-pattern.svg)](https://clojars.org/sg.flybot/lasagna-pattern)
[![lasagna-collection](https://img.shields.io/clojars/v/sg.flybot/lasagna-collection.svg)](https://clojars.org/sg.flybot/lasagna-collection)
[![lasagna-remote](https://img.shields.io/clojars/v/sg.flybot/lasagna-remote.svg)](https://clojars.org/sg.flybot/lasagna-remote)

![CI](https://github.com/flybot-sg/lasagna-pattern/actions/workflows/ci.yml/badge.svg)
![Pull Playground](https://github.com/flybot-sg/lasagna-pattern/actions/workflows/pull-playground-deploy.yml/badge.svg)
![Flybot Site](https://github.com/flybot-sg/lasagna-pattern/actions/workflows/flybot-site-deploy.yml/badge.svg)
![License: Unlicense](https://img.shields.io/badge/license-Unlicense-blue.svg)

Lasagna Pattern is a set of 3 Clojure(Script) libraries that allows you to design your API in one endpoint and read/write to it using only one pull pattern! `pattern` lets you query your data, `collection` lets you wrap your writes in a "DataSource" and `remote` lets you use the pattern on collections and send it over the wire.

*Why "lasagna"? Because the three libraries are layers on top of each other.*

You can try it right now on the [pull-playground](https://pattern.flybot.sg). Its remote mode pulls live data from our website [flybot.sg](https://www.flybot.sg).

## Pattern

`pattern` is our DSL to query some data in deeply nested data structures, check it, and bind it the way we want.

There are quite a few libraries that came up with their own pull pattern over the years, notably [Datomic pull](https://docs.datomic.com/query/query-pull.html) and [juxt/pull](https://github.com/juxt/pull) (more on them in [Credits](#credits)).

Our idea is to have the pattern shape follow the original data being queried and also be able to bind parts of the different branches of this data structure at the same time. If the data sits behind a database, you can think of it as doing multiple database queries at one call site, just getting back part of the results returned by your db on each branch and binding them locally.

For instance:

```clojure
(require '[sg.flybot.lasagna.pattern :refer [match-fn]])

(def post
  {:title  "A wizard is never late"
   :author {:name "Gandalf" :email "gandalf@shire.me"}
   :tags   ["wizard" "time" "shire"]
   :stats  {:views 120 :likes 42}})

((match-fn {:title  ?title
            :author {:name ?author}
            :stats  {:likes ?likes}}
   {:post ?title :by ?author :likes ?likes})
 post)
;=> {:post "A wizard is never late", :by "Gandalf", :likes 42}
```

You noticed that the bindings starting with `?` are placeholders that will hold the data being pulled, and that the pattern really reads like the data being pulled.

There are many features available in the pattern DSL, for instance you can do this:

```clojure
((match-fn {:subtitle (?subtitle :default "none")        ; default value
            :tags     [?tag ?others*]                    ; first and rest
            :stats    {:likes (?likes :when #(> % 10))}} ; condition
   {:subtitle ?subtitle :main-tag ?tag :other-tags ?others :likes ?likes})
 post)
;=> {:subtitle "none", :main-tag "wizard", :other-tags ("time" "shire"), :likes 42}
```

A vector is matched by position, so we need `?others*` to take the rest of the tags. And if one branch does not match, let's say the post only has 5 likes, the whole match fails and returns a `MatchFailure` that tells you where and why.

So far we pulled from a map, but your data probably lives in a database (we use [Datahike](https://github.com/replikativ/datahike) for our website, for instance).

To **read** from it, we did not invent a protocol, we rely on the ones Clojure already has: `get` works on anything that implements `ILookup`, `seq` on anything that implements `Seqable`, and `count` on anything that implements `Counted`, not only on maps and vectors. So if you implement these three on top of your database, the same patterns work on it. Here, `conn` is our Datahike connection:

```clojure
(require '[datahike.api :as d])

(defn find-post [conn id]
  (d/q '[:find (pull ?e [* {:author [*]}]) .
         :in $ ?id
         :where [?e :id ?id]]
       @conn id))

(defn all-posts [conn]
  (->> (d/q '[:find [(pull ?e [* {:author [*]}]) ...]
              :where [?e :id]]
            @conn)
       (sort-by :id)))

(def posts
  (reify
    clojure.lang.ILookup ; to read one post
    (valAt [_ {:keys [id]}] (find-post conn id))
    (valAt [this query not-found] (or (.valAt this query) not-found))

    clojure.lang.Seqable ; to list the posts
    (seq [_] (seq (all-posts conn)))

    clojure.lang.Counted ; to count the posts
    (count [_] (count (all-posts conn)))))
```

To read one post, the key `{:id 1}` is the query:

```clojure
((match-fn {{:id 1} {:title ?title :author {:name ?author}}
            {:id 2} {:title ?next-title}}
   {:post ?title :by ?author :next ?next-title})
 posts)
;=> {:post "A wizard is never late", :by "Gandalf", :next "Fly, you fools"}
```

To list them, we use a vector as usual, with `?_*` to ignore the rest of the posts:

```clojure
((match-fn [{:title ?first} {:title ?second} ?_*]
   {:first ?first :second ?second})
 posts)
;=> {:first "A wizard is never late", :second "Fly, you fools"}
```

And `(count posts)` gives 2, like on any Clojure collection.

To play with the different patterns, we have a [pull-playground](https://pattern.flybot.sg) with lots of examples for you to try.

And for more details about the patterns, please read the [pattern/README](./pattern/README.md).

## Collections

Now that we have a way to **read** nested data, let's look at a way to **write** data.

In the example above, we had to `reify` `ILookup`, `Seqable` and `Counted` by hand, and we can still only read. `collection` splits the work in two:

- **`DataSource`** is a protocol that you implement. It says how to read and write in your database.
- **`Collection`** is a type that we provide. It takes your `DataSource` and implements `ILookup`, `Seqable` and `Counted` on top of it, so you do not have to `reify` them yourself. For the writes, it adds `mutate!`.

So the only thing to implement is `DataSource`, with its 5 methods:

```clojure
(defprotocol DataSource
  (fetch [this query])        ; the item that matches the query, or nil
  (list-all [this])           ; all the items
  (create! [this data])       ; the created item, with its generated fields
  (update! [this query data]) ; the updated item, or nil
  (delete! [this query]))     ; true if deleted, false otherwise
```

Here it is for Datahike. The two reads are the functions we already wrote for the `reify`, and `next-id` is a small function that gives the next free id:

```clojure
(require '[sg.flybot.lasagna.collection :as coll])

(defrecord Posts [conn]
  coll/DataSource
  ;; read
  (fetch [_ {:keys [id]}]
    (find-post conn id))
  (list-all [_]
    (all-posts conn))
  ;; write
  (create! [_ post]
    (let [id (next-id conn)]
      (d/transact conn [(assoc post :id id)])
      (find-post conn id)))
  (update! [_ {:keys [id]} post]
    (when (find-post conn id)
      (d/transact conn [(assoc post :id id)])
      (find-post conn id)))
  (delete! [_ {:keys [id]}]
    (if (find-post conn id)
      (do (d/transact conn [[:db/retractEntity [:id id]]]) true)
      false)))
```

Then we pass it to `coll/collection`, which returns a `Collection`. Each call on it ends up in one of your 5 methods:

```clojure
(def posts (coll/collection (->Posts conn)))

;; read
(get posts {:id 1}) ; calls fetch
(seq posts)         ; calls list-all
(count posts)       ; calls list-all, and counts the items

;; write
(coll/mutate! posts nil {:title "You shall not pas"})      ; calls create!, the new post has the id 3
(coll/mutate! posts {:id 3} {:title "You shall not pass"}) ; calls update!, to fix the typo
(coll/mutate! posts {:id 3} nil)                           ; calls delete!
```

For the reads, these are the Clojure functions we already know: `get` goes through `ILookup`, `seq` through `Seqable` and `count` through `Counted`.

For the writes, there is no Clojure protocol that does exactly what we want: create, update and delete the items of a database. So we added our own, with one function, `mutate!`. It takes a query and a value, and just looks at which one is `nil` to call the right method. In short, this is all it does:

```clojure
(mutate! [_ query value]
  (cond
    (nil? query) (create! data-source value)
    (nil? value) (delete! data-source query)
    :else        (update! data-source query value)))
```

If you change your database one day, you write another `DataSource`, and the code that uses `posts` stays the same.

Now, not everybody should be able to write. So we can wrap a `Collection` in another type that reads the same way, but restricts the writes:

- `(coll/read-only posts)` only reads, there is no `mutate!` on it.
- `(coll/wrap-mutable posts f)` calls your function `f` on each `mutate!`, so you decide what to write.

For instance, here a user can only edit their own posts:

```clojure
(defn posts-of [user]
  (coll/wrap-mutable posts
    (fn [posts query value]
      (cond
        (nil? query)
        (coll/mutate! posts nil (assoc value :author {:name user}))

        (= user (get-in posts [query :author :name]))
        (coll/mutate! posts query value)

        :else
        (coll/error :forbidden "Not your post")))))

(coll/mutate! (posts-of "Saruman") {:id 1} {:title "Mine now"})
;=> {::coll/error {:type :forbidden, :message "Not your post"}}
```

Saruman cannot edit Gandalf's post: `mutate!` returns the error, it does not throw. If he creates a post, it is saved under his name, whatever author he sends. And we did not have to touch `Posts` at all.

For more details about the collections, please read the [collection/README](./collection/README.md).

The patterns of the first section can read a `Collection` as is. However, `match-fn` only reads, and `mutate!` does one write at a time. With `remote`, the same pattern can hold both the reads and the writes.

## Remote

`remote` lets you use your **patterns** on your **collections**, reads and writes included, so you can have your entire API be a pullable data structure.

It also serves this API over HTTP with a single Ring endpoint: the client sends a pattern, and gets back the data it asked for.

### Patterns on collections

Let's add top-level keys for the roles to our blog posts example, and reuse the `posts` and `posts-of` from the previous section.

So a guest can only read the posts, and a member can also write their own. `api` takes the request, so it knows the user, and returns under `:data` what this user can access:

```clojure
(require '[sg.flybot.lasagna.remote :as remote])

(defn api [{:keys [user]}]
  {:data {:guest  {:posts (coll/read-only posts)}
          :member (if user
                    {:posts (posts-of user)}
                    (coll/error :forbidden "Log in first"))}})
```

In a pattern, the key `{:id 1}` describes a read. A key can also describe a write. We call it a write key, and it is just the two arguments of `mutate!` in a vector, `[query value]`:

| Key in the pattern | Operation | What it calls |
|---|---|---|
| `{:id 1}` | read | `(get posts {:id 1})` |
| `[nil {:title "You shall not pass"}]` | create | `(coll/mutate! posts nil {:title "You shall not pass"})` |
| `[{:id 2} {:title "Fly, you fools!"}]` | update | `(coll/mutate! posts {:id 2} {:title "Fly, you fools!"})` |
| `[{:id 2} nil]` | delete | `(coll/mutate! posts {:id 2} nil)` |

There is no `create-post`, `update-post` or `delete-post` endpoint, the key says which operation to run. So one single pattern can read a post as a guest and create another one as a member:

```clojure
(def pattern
  '{:guest  {:posts {{:id 1} {:title ?title :author {:name ?author}}}}
    :member {:posts {[nil {:title "You shall not pass"}] {:id ?new-id}}}})
```

`match-fn` only knows how to read, so a write key means nothing to it. That is why `remote` first separates the writes from the reads in your pattern, then runs them one after the other:

1. **Write.** `remote` takes the write key out of the pattern. It was under `:member` then `:posts`, so it gets the collection at the same place in `:data`, which is `(posts-of user)`, and calls `mutate!` on it with the two parts of the key.
2. **Match what was written.** `mutate!` returns the new post, and `remote` matches it with the pattern under the write key, `{:id ?new-id}`. This is how we get the new id in the same request.
3. **Read.** The rest of the pattern, `{:guest {:posts {{:id 1} ...}}}`, only has reads now. So it is a normal pattern, and `remote` matches it with `:data`, like `match-fn` would do.

The reads come last, so if you read `posts` in the same request, you see what was just written. And if you put a write key under `:guest`, the write is refused, because a read-only collection has no `mutate!`.

### Execute the pattern

`execute` calls your API directly from Clojure, without HTTP. There is no request in this case, so we give the user ourselves: `api` is called with the `:context` map, here `{:user "Gandalf"}`:

```clojure
(remote/execute api pattern {:context {:user "Gandalf"}})
;=> {title "A wizard is never late", author "Gandalf", new-id 3}
```

To serve the same API over HTTP, wrap your Ring `handler` with `wrap-api`. This time, `api` is called with the Ring request, and your authentication middleware is the one that adds the `:user` to it:

```clojure
(def app (remote/wrap-api handler api {:path "/api"}))
```

There is only one endpoint, and the client sends the pattern as is. If nobody is logged in, the pattern above gets this response:

```clojure
{title  "A wizard is never late"
 author "Gandalf"
 :errors [{:code :forbidden, :reason "Log in first", :path [:member]}]}
```

The guest branch still answers, only the member branch is refused.

This is how our website [flybot.sg](https://www.flybot.sg) works, and you can have a look at its [source](./examples/flybot-site).

This was just an example for a blog, but you can use `execute` with whatever system you want.

For more details about remote, please read the [remote/README](./remote/README.md).

## Validation

The pattern shape is validated internally.

Domain validation is optional but strongly advised: without a schema, a client can read and write everything you put in `:data`. We write the schema with [Malli](https://github.com/metosin/malli), an optional dependency that you add to your project.

For our blog, we need three small schemas:

```clojure
;; what a client gets back
(def Post
  [:map
   [:id :int]
   [:title :string]
   [:author [:map [:name :string]]]])

;; what a client sends to find a post
(def PostQuery
  [:map {:closed true} [:id :int]])

;; what a member sends to write a post
(def PostInput
  [:map {:closed true} [:title :string]])
```

`Post` does not mention the email of the author, so the email never comes out, even if the client pulls the whole post. The two others are `:closed`, so any extra key is refused: a member cannot send an `:author` for instance.

A write is a lookup key `[query value]`, so we describe it like any other key, with a `:tuple`. Here are all the keys a member can use on the posts:

```clojure
(def post-keys
  [:or
   PostQuery                       ; read a post
   [:tuple :nil PostInput]         ; create a post
   [:tuple PostQuery PostInput]])  ; update a post
```

Then we write the schema of the API, which has the same shape as `:data`, with one `pm/schema` around it. The posts are a list, or a post for each of these keys:

```clojure
(require '[sg.flybot.lasagna.pattern.malli :as pm])

(def api-schema
  (pm/schema
   [:map
    [:guest
     [:map
      [:posts
       [:or
        [:vector Post]
        [:map-of PostQuery Post]]]]]
    [:member
     [:map
      [:posts
       [:or
        [:vector Post]
        [:map-of post-keys Post]]]]]]))
```

So a guest can only read the posts, and a member can also create and update them. We did not write any line for a delete, which would be `[:tuple PostQuery :nil]`, so nobody can delete a post.

All that is left is to return `:schema api-schema` next to `:data` in the `api` function:

| The client sends | It gets |
|---|---|
| `{:guest {:posts {{:id 1} ?post}}}` | the post, without the email |
| `{:member {:posts {[nil {:title 42}] ?_}}}` | an error, the title "should be a string" |
| `{:member {:posts {[{:id 1} nil] ?_}}}` | an error, the key is "not in schema" |

Since a write is just a key, the same schema checks the reads and the writes. And `remote` checks the whole pattern before it runs anything, so if one part is refused by the schema, nothing is written.

To see what your schema lets a client do, and what is too open in it, call [`scan`](./remote/README.md#check-a-schema) in the REPL or in a test.

## Installation

Each component is published independently to Clojars:

```clojure
;; deps.edn - pick the layer you need
{:deps
 {sg.flybot/lasagna-pattern    {:mvn/version "RELEASE"}   ;; pattern only
  sg.flybot/lasagna-collection {:mvn/version "RELEASE"}   ;; collection only
  sg.flybot/lasagna-remote     {:mvn/version "RELEASE"}}} ;; all three
```

## Platforms

| | Clojure | ClojureScript | [ClojureCLR](https://github.com/clojure/clojure-clr) |
|---|:---:|:---:|:---:|
| `pattern` | ✓ | ✓ | ✓ |
| `collection` | ✓ | ✓ | ✓ |
| `remote` | ✓ | ✓ | |

## Sync [WIP]

`sync` is work in progress and not yet released, but the idea is to keep the result of a pattern up to date on the client. The client subscribes to a pattern once, and the server sends it an update each time the data changes, so there is no need to pull again.

A client can also keep its own copy of the data, so it can read and edit it offline, and send its edits once it is back online.

You can have a look at our [kanban](./examples/kanban) example, and for more details, please read the [sync/README](./sync/README.md).

## Development

To set up the repository and run the tests, see [CONTRIBUTING](./CONTRIBUTING.md#development).

### Components

Each component versions and releases independently, so each keeps its own changelog.

| Component | Description | Changelog |
|-----------|-------------|-----------|
| [pattern](./pattern) | The pattern DSL, to query and bind nested data | [CHANGELOG](./pattern/CHANGELOG.md) |
| [collection](./collection) | Read and write your database like a Clojure collection | [CHANGELOG](./collection/CHANGELOG.md) |
| [remote](./remote) | Patterns on collections, in Clojure or over HTTP | [CHANGELOG](./remote/CHANGELOG.md) |
| [sync](./sync) | Keeps the result of a pattern up to date on the client (not released yet) | [CHANGELOG](./sync/CHANGELOG.md) |
| [flybot-site](./examples/flybot-site) | The source of our website [flybot.sg](https://www.flybot.sg) | [CHANGELOG](./examples/flybot-site/CHANGELOG.md) |
| [pull-playground](./examples/pull-playground) | The playground, to try the patterns in the browser | [CHANGELOG](./examples/pull-playground/CHANGELOG.md) |
| [kanban](./examples/kanban) | A kanban board that uses `sync` | [CHANGELOG](./examples/kanban/CHANGELOG.md) |

### Documentation

| Document | Contents |
|----------|----------|
| [CONTRIBUTING.md](./CONTRIBUTING.md) | How to set up the repository, file an issue and open a pull request |
| [remote/docs/SPECIFICATION.md](./remote/docs/SPECIFICATION.md) | The wire protocol between the client and the server, with all the error codes |
| [remote/docs/SYNC.md](./remote/docs/SYNC.md) | Sync over WebSockets or Server-Sent Events |
| [sync/lasagna-sync-design.md](./sync/lasagna-sync-design.md) | The design of `sync` |

## Credits

- **[Datomic pull](https://docs.datomic.com/query/query-pull.html)**: queries Datomic entities with a vector of attributes, an early example of a pull API.
- **[juxt/pull](https://github.com/juxt/pull)** (Malcolm Sparks): our starting point, the same idea for any Clojure map.
- **[robertluo/pull](https://github.com/robertluo/pull)**: a fork of `juxt/pull` with shadow attributes, wildcards and stealth keys.
- **[lasagna-pull](https://github.com/flybot-sg/lasagna-pull)**: our previous version, which brought the named variables (`?x`) and the Malli validation.
- **[remote-pull](https://github.com/robertluo/remote-pull)**: the HTTP transport of `lasagna-pull`.
- **[Specter](https://github.com/redplanetlabs/specter)**: composes paths to walk and change nested data.
- **[Meander](https://github.com/noprompt/meander)**: a general term rewriting system, with patterns that also look like the data.

## License

[UNLICENSE](./UNLICENSE) - Public domain.
