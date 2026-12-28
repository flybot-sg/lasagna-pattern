# remote

[![lasagna-remote](https://img.shields.io/clojars/v/sg.flybot/lasagna-remote.svg)](https://clojars.org/sg.flybot/lasagna-remote) ![CI](https://github.com/flybot-sg/lasagna-pattern/actions/workflows/ci.yml/badge.svg) ![License: Unlicense](https://img.shields.io/badge/license-Unlicense-blue.svg)

Part of the [Lasagna Pattern](https://github.com/flybot-sg/lasagna-pattern) toolbox.

With `remote`, your whole API is one Clojure map on one endpoint. The client sends a [pattern](../pattern) that reads and writes your [collections](../collection), and gets back only the values it asked for.

## Installation

```clojure
;; deps.edn
{:deps {sg.flybot/lasagna-remote {:mvn/version "RELEASE"}}}

;; Leiningen
[sg.flybot/lasagna-remote "RELEASE"]
```

It brings `pattern` and `collection` with it.

## Serve your API

Let's take some blog posts:

```clojure
(require '[sg.flybot.lasagna.collection :as coll]
         '[sg.flybot.lasagna.remote :as remote])

(def posts
  (coll/collection
   (coll/atom-source {:initial [{:id 1 :title "A wizard is never late" :author "Gandalf"}
                                {:id 2 :title "Fly, you fools" :author "Gandalf"}]})))
```

Your API is a function that takes the Ring request and returns your data:

```clojure
(defn api [request]
  {:data {:posts posts}})
```

Add it to your Ring handler:

```clojure
(def app (remote/wrap-api handler api {:path "/api"}))
```

That is all for the server. In the REPL, you can try a pattern without HTTP:

```clojure
(remote/execute api '{:posts {{:id 1} {:title ?title}}})
;=> {title "A wizard is never late"}
```

## Call it

From Clojure:

```clojure
(require '[sg.flybot.lasagna.remote.client :as client])

(def pull (client/connect "http://localhost:8080/api"))

(pull '{:posts {{:id 1} {:title ?title}}})
;=> {title "A wizard is never late"}
```

From a browser, `POST` `{:pattern ...}` to `/api` with `js/fetch`, in transit or EDN. Our website does it in the function [`pull!`](../examples/flybot-site/src/sg/flybot/flybot_site/ui/core.cljc).

## Read and write

In a pattern, a map is a read, and a vector `[query value]` is a write:

```clojure
;; list
(remote/execute api '{:posts [{:title ?first} {:title ?second}]})
;=> {first "A wizard is never late", second "Fly, you fools"}

;; create
(remote/execute api '{:posts {[nil {:title "You shall not pas" :author "Gandalf"}] {:id ?id}}})
;=> {id 3}

;; update
(remote/execute api '{:posts {[{:id 3} {:title "You shall not pass"}] {:title ?title}}})
;=> {title "You shall not pass"}

;; delete
(remote/execute api '{:posts {[{:id 3} nil] ?deleted}})
;=> {deleted true}
```

If a pattern has reads and writes, the writes run first, so the reads see the new data. A write must be alone in its map: you cannot also read a post under the same `:posts`, but you can read under another key.

To reuse a pattern with different values, use parameters:

```clojure
(remote/execute api '{:posts {{:id $id} {:title ?title}}} {:params {:id 2}})
;=> {title "Fly, you fools"}
```

## Roles

Put each role at the top of your API, and return an error for the ones that the user does not have:

```clojure
(defn api [{:keys [user]}]
  {:data {:guest {:posts (coll/read-only posts)}
          :admin (if (= :admin (:role user))
                   {:posts posts}
                   (coll/error :forbidden "Admin only"))}})
```

`user` comes from your authentication middleware.

## Schema

Without a schema, a client can read and write everything in `:data`. So for a public API, write a [Malli](https://github.com/metosin/malli) schema with what is allowed. Add `metosin/malli` to your project:

```clojure
(require '[sg.flybot.lasagna.pattern.malli :as pm])

(def Post     [:map [:id :int] [:title :string] [:author :string]])
(def ById     [:map {:closed true} [:id :int]])
(def NewPost  [:map {:closed true} [:title :string]])

(def schema
  (pm/schema
   [:map
    [:posts
     [:or
      [:vector Post]                  ; list the posts
      [:map-of
       [:or
        ById                          ; read a post
        [:tuple :nil NewPost]         ; create a post
        [:tuple ById NewPost]]        ; update a post
       Post]]]]))

(defn api [request]
  {:data   {:posts posts}
   :schema schema})
```

Everything that is not in the schema is refused. Here nobody can delete a post, because there is no line for it. Do not forget `:closed` on what the client sends. Without it, the client can add its own fields when the schema of the item hides nothing, such as `:map` or `:any`.

### Check a schema

`scan` tells you what a client can do with your schema, and warns you if something looks too open. We advise you to use it in a test. The test fails when a change of the schema opens a new list or a new write:

```clojure
(require '[sg.flybot.lasagna.remote.malli :refer [scan]])

(scan schema)
;=> {:allowed {[:posts] #{:list :read :create :update}}, :warnings []}
```

## Errors

If the schema refuses one part of a pattern, the whole request is refused, and nothing runs.

If a role or a collection refuses it, the client still gets the other parts. Over HTTP, the errors are next to them:

```clojure
{title   "A wizard is never late"
 :errors [{:code :forbidden, :reason "Admin only", :path [:admin]}]}
```

With `remote/execute`, these errors are in the metadata of the result, under `:sg.flybot.lasagna.remote/errors`.

The error codes and their HTTP status are in the [specification](./docs/SPECIFICATION.md).

## Wire formats

Transit (JSON and MessagePack) and EDN work by default. For CBOR, or for your own types, use the `:formats` option of `wrap-api`, with the formats of `sg.flybot.lasagna.remote.format`.

## Sync over WebSockets or Server-Sent Events (optional)

With [sync](../sync), a browser can stay connected to your server and see the changes as they happen. It is not released yet. To try it, read [how to set it up](./docs/SYNC.md).

## Development

```bash
bb test remote   # run the tests
bb dev remote    # start a REPL
```
