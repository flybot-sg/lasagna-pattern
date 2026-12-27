# collection

[![lasagna-collection](https://img.shields.io/clojars/v/sg.flybot/lasagna-collection.svg)](https://clojars.org/sg.flybot/lasagna-collection) ![CI](https://github.com/flybot-sg/lasagna-pattern/actions/workflows/ci.yml/badge.svg) ![License: Unlicense](https://img.shields.io/badge/license-Unlicense-blue.svg)

Part of the [Lasagna Pattern](https://github.com/flybot-sg/lasagna-pattern) toolbox.

`collection` lets you read and write your database like a Clojure collection. There are two parts:

- **You write a `DataSource`.** It is a protocol with 5 methods that say how to read and write in your database.
- **We provide the `Collection`.** It takes your `DataSource`, and gives you `get`, `seq` and `count` to read, and `mutate!` to write.

## Installation

```clojure
;; deps.edn
{:deps {sg.flybot/lasagna-collection {:mvn/version "RELEASE"}}}

;; Leiningen
[sg.flybot/lasagna-collection "RELEASE"]
```

## Write your DataSource

These are the 5 methods that you write for your database:

| Method | What it must return |
|---|---|
| `(fetch this query)` | The item, or nil. The query is a map, such as `{:id 1}` |
| `(list-all this)` | All the items |
| `(create! this data)` | The new item, with its id |
| `(update! this query data)` | The updated item, or nil if there is none |
| `(delete! this query)` | `true` if it deleted something, `false` if not |

The [root README](../README.md#collections) shows how to write them for Datahike, and you can also look at the [posts of our website](../examples/flybot-site/src/sg/flybot/flybot_site/server/system/db/post.cljc).

If you do not have a database yet, we provide one `DataSource`, `atom-source`, which keeps the items in an atom. We use it in the examples below.

## Use the Collection

Give your `DataSource` to `coll/collection`, and you get a `Collection`:

```clojure
(require '[sg.flybot.lasagna.collection :as coll])

(def source
  (coll/atom-source {:initial [{:id 1 :title "A wizard is never late" :author "Gandalf"}
                               {:id 2 :title "Fly, you fools" :author "Gandalf"}]}))

(def posts (coll/collection source))
```

From now on, you only use `posts`. You never call the 5 methods yourself, the `Collection` does it for you:

| You call | It runs your method |
|---|---|
| `(get posts {:id 1})` | `fetch` |
| `(seq posts)` | `list-all` |
| `(count posts)` | `list-all`, and counts the items |
| `(coll/mutate! posts nil {:title "Mellon"})` | `create!`, because there is no query |
| `(coll/mutate! posts {:id 1} {:title "Mellon"})` | `update!` |
| `(coll/mutate! posts {:id 1} nil)` | `delete!`, because there is no value |

For instance:

```clojure
(get posts {:id 1})
;=> {:id 1, :title "A wizard is never late", :author "Gandalf"}

(coll/mutate! posts nil {:title "You shall not pas" :author "Gandalf"})
;=> {:title "You shall not pas", :author "Gandalf", :id 3}

(coll/mutate! posts {:id 3} {:title "You shall not pass"})
;=> {:title "You shall not pass", :author "Gandalf", :id 3}

(coll/mutate! posts {:id 3} nil)
;=> true

(count posts)
;=> 2
```

By default, you find an item by its `:id`. If you want to use another key, or several, give them to `collection`:

```clojure
(def users
  (coll/collection
   (coll/atom-source {:id-key :user/id :initial [{:user/id 1 :user/email "gandalf@shire.me"}]})
   {:id-key  :user/id
    :indexes #{#{:user/id} #{:user/email}}}))

(get users {:user/email "gandalf@shire.me"})
;=> {:user/id 1, :user/email "gandalf@shire.me"}
```

## Choose who can write

You usually do not want everybody to write. We provide two functions that wrap a `Collection`, so you do not have to change your `DataSource`.

If nobody can write, use `read-only`:

```clojure
(def public-posts (coll/read-only posts))
```

If it depends on the user, use `wrap-mutable`. The reads stay the same, but each `mutate!` calls a function that you write, with the collection, the query and the value. Here, a user can only change their own posts:

```clojure
(defn posts-of [user]
  (coll/wrap-mutable posts
    (fn [posts query value]
      (cond
        (nil? query)
        (coll/mutate! posts nil (assoc value :author user))

        (= user (:author (get posts query)))
        (coll/mutate! posts query value)

        :else
        (coll/error :forbidden "Not your post")))))

(coll/mutate! (posts-of "Saruman") {:id 1} {:title "Mine now"})
;=> {::coll/error {:type :forbidden, :message "Not your post"}}
```

## Values that are not a list

Some values are not a list of items, such as the profile of a user. For these, you do not need a `DataSource`: put the values in a map, and give it to `lookup`. If a value needs a query, put it in a `delay`, and the query only runs if somebody reads this value:

```clojure
(def me
  (coll/lookup {:name       "Gandalf"
                :post-count (delay (count posts))}))

(:name me)       ;=> "Gandalf"
(:post-count me) ;=> 2
```

## Next step

To use your collections from a browser or another service, have a look at [remote](../remote).

## Development

```bash
bb test collection   # run the tests
bb dev collection    # start a REPL
```
