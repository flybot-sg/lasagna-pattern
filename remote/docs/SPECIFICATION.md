# Remote Pull Protocol Specification

The wire protocol of the remote pull API. For usage, see the [README](../README.md).

## Error Codes

| Code | HTTP Status | Description |
|------|-------------|-------------|
| `:invalid-request` | 400 | Malformed request structure |
| `:decode-error` | 400 | Failed to decode request body |
| `:schema-violation` | 403 | Pattern asks for a key or position the schema does not declare, or uses a lookup key of a form its key schema does not take |
| `:forbidden` | 403 | A collection refuses the read or the write, e.g. a write on a read-only one |
| `:invalid-pattern` | 422 | Pattern does not compile, does not fit the schema, e.g. a lookup key with a wrong value, or is nested deeper than 100 levels |
| `:binding-conflict` | 422 | Same variable bound to different values |
| `:match-failure` | 422 | Pattern failed to match data |
| `:invalid-query` | 422 | A key the collection cannot answer, such as a query with no index |
| `:invalid-mutation` | 422 | A collection refuses the value of a write, with `(coll/error :invalid-mutation ...)` |
| `:not-found` | 404 | No such endpoint, or a write on a collection or an item that does not exist |
| `:method-not-allowed` | 405 | Wrong HTTP method |
| `:execution-error` | 500 | Server error during pattern execution |
| `:encode-error` | 500, or 200 when a write ran | Response cannot be encoded in the negotiated format |

A success, partial success included, is 200. A full error takes the status of its first error's code. The `:codes` map of the api-fn's `:errors` gives the status of a [collection](../../collection/README.md#errors) error's `:type` that is not in the table. A code with no status gives 500.

## Partial success

An error value fails its own path only. When another path succeeds, the response is a partial success: status 200, the bindings, and `:errors` for the failed paths. When no variable resolves and no write runs, the response is a full error.

A read that does not match (422) or throws (500) fails all the reads. So does a test of an error value, such as `{:role :admin}` where `:role` is an error, or a variable bound at an error and again elsewhere: the pattern cannot tell whether they hold, and the error is the reason.

## Writes

A write is a lookup key `[query value]`, each part a map or nil. The value pattern reads the result back.

| Key | Operation |
|-----|-----------|
| `[nil value]` | create |
| `[query value]` | update |
| `[query nil]` | delete |

```clojure
{:posts {[nil {:post/title "Hi"}] {:post/id ?id}}}
```

A write key is the only key of its map, in maps nested from the root, so a request does not read the collection it writes. It may read any other key: `{:posts {[nil {:post/title "Hi"}] {:post/id ?id}} :config ?c}`. A write key anywhere else, such as next to another key, under `:or` or in a sequence, makes the pattern `:invalid-pattern` (422). So does one under a schema that picks its branch from the value, such as a Malli `:multi`: remote does not check a write against that branch.

Remote compiles every part of the pattern first: when one does not compile or the schema refuses it, no write runs. It then runs the writes, and then matches the reads, so a read sees the writes.

A write fails its own path when it is refused or throws, or when the path to it or its read-back throws, or its read-back does not match the result. The `:path` of its error leaves out the write key, which holds the data of the write: `[:posts]`, or `[:posts :post/id]` in its read-back. Data that is not a `Mutable` collection, a plain map included, refuses every write with `:forbidden`. A path that holds nothing refuses it with `:not-found`, and so does an update or a delete that matches no item. When a write ran, the response is a partial success, even with no variable.

Writes in one request run in no fixed order. Send writes that depend on each other, such as a create and then an update of the same item, in separate requests.

## Headers

**Request:**
- `Content-Type`: Encoding of request body (default: `application/transit+json`)
- `Accept`: Preferred response encoding (default: `application/transit+json`)

**Response:**
- `Content-Type`: Encoding of response body
- `Allow`: (405 only) Allowed methods for endpoint

## Schema

`GET /_schema` returns `{:schema s}` with the api-fn's `:schema` as data (a function in it, such as a `:fn` check, is the symbol `fn`), and `:sample` when the api-fn gives one. It answers 404 when there is no schema.

Malli properties, such as `:doc`, go to the client with the schema. Remote reads only `:ilookup`. Add any other property your clients need.

```clojure
(def api-schema
  {:user  (m/schema [:map {:doc "Current user"}
                     [:name {:doc "Display name"} :string]])
   :posts (m/schema [:vector {:ilookup true :doc "Blog posts"} post-schema])})
```

`:ilookup` on a `:vector` or `:sequential` allows a lookup by key, such as `{{:id 1} ?post}`. Without it, such a pattern fails to compile. `true` takes any map as key, so a write under it is `:schema-violation`. With a key schema in place of `true`, e.g. `{:ilookup [:map {:closed true} [:id :int]]}`, `{{:id "1"} ?post}` fails with `:invalid-pattern`, and `{{:slug "a"} ?post}` with `:schema-violation`. `[:map-of <key-schema> <value-schema>]` does the same.

The root schema can be a plain map, as above, so middleware can `assoc` keys to it. Give each value as an `m/schema`. No rule knows a raw form such as `[:vector post-schema]`, so a pattern under it fails or binds nil. Metadata on the root map does not reach the client.

### Schema Wire Format

Malli schemas serialize naturally to Transit and EDN:

| Wire Format | Malli Type | Meaning |
|-------------|------------|---------|
| `:string` | `:string` | String value |
| `:int`, `:double` | `:int`, `:double` | Numeric values |
| `:keyword` | `:keyword` | Keyword value |
| `:boolean` | `:boolean` | Boolean value |
| `:any` | `:any` | Any value |
| `[:vector schema]` | `:vector` | Sequence of schema |
| `[:map [:k schema] ...]` | `:map` | Map with typed keys |
| `[:or ...]` | `:or` | Union of schemas |
| `[:enum ...]` | `:enum` | Enum (set of allowed values) |
| `[:maybe schema]` | `:maybe` | Optional/nullable |

Documentation properties are inline with each field entry. Clients that don't need documentation can ignore the properties maps.

## Grammar

```ebnf
request     = "{" ":pattern" pattern [":params" params] "}"
pattern     = map-pat | seq-pat | variable | var-opts | core-form | literal | param
map-pat     = "{" (key pattern)* "}"
seq-pat     = "[" pattern* "]"
variable    = "?" name ["?" | "*" | "+" | "*!" | "+!"]
var-opts    = "(" variable (option value)* ")"
option      = ":when" | ":default" | ":take" | ":skip"
core-form   = "(" "?" keyword arg* ")"
param       = "$" name
key         = literal | write-key
write-key   = "[" "nil" map "]" | "[" map (map | "nil") "]"
literal     = string | number | keyword | boolean | nil | map | vector
params      = "{" (keyword literal)* "}"
name        = symbol-chars
```

A key holds no variable, but may hold a `param`. A `param` with no value in `params` is `:invalid-pattern`. In place of a pattern, its value is compared as a whole: one that looks like a pattern, such as `?x` or `{}`, does not work as one, and it does not match a `Collection`. In a key, an option or an argument such as `:min $n`, it is used as is. `?_` matches without binding. `core-form` is one of the core forms in [pattern internals](../../pattern/docs/internals.md#core-forms), such as `(? :or ...)`. The sandbox limits a `:when` predicate to `safe-predicates`.
