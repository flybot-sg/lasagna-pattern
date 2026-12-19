# Remote Pull Protocol Specification

Reference specification for the remote pull wire protocol. For usage and API docs, see the [README](../README.md).

## Error Codes

| Code | HTTP Status | Description |
|------|-------------|-------------|
| `:invalid-request` | 400 | Malformed request structure |
| `:decode-error` | 400 | Failed to decode request body |
| `:schema-violation` | 403 | Pattern asks for a key or position the schema does not declare, or uses a lookup key of a form its key schema does not take |
| `:invalid-pattern` | 422 | Pattern does not compile or does not fit the schema, e.g. a lookup key with a wrong value |
| `:binding-conflict` | 422 | Same variable bound to different values |
| `:match-failure` | 422 | Pattern failed to match data |
| `:not-found` | 404 | Resource/endpoint not found |
| `:method-not-allowed` | 405 | Wrong HTTP method |
| `:execution-error` | 500 | Server error during pattern execution |

Custom error codes from the `:errors` config (e.g., `:forbidden`, `:not-found`) are mapped to HTTP status via the `:codes` map in the api-fn response.

[collection](../../collection) reports its own refusals as `{:error {:type .. :message ..}}`: an API that sets its own `:detect` must also recognize that shape.

## HTTP Status Codes

| Status | Condition |
|--------|-----------|
| 200 | Successful operation |
| 400 | Malformed request (invalid syntax, decode error) |
| 403 | Forbidden (schema violation, access denied) |
| 404 | Not found (unknown endpoint, missing schema) |
| 405 | Wrong HTTP method |
| 422 | Unprocessable content (invalid pattern, binding conflict, match failure) |
| 500 | Server error (execution error) |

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

An `{:error ...}` value on another path gives a partial success: status 200, the variables and `:errors`. A write next to it runs.

A failure on another path fails the whole request: a key that does not match (422) or throws (500). A write may already have run, depending on the order of the keys, and the response does not say so. Send a write with nothing else that can fail.

A write runs wherever it sits in the pattern, even under `:not`. In a sequence pattern, it runs on each element the matcher tries: `{:cols [?a* {[nil v] {:ok 2}} ?b*]}` writes to every collection in `:cols` until one returns `{:ok 2}`.

## Headers

**Request:**
- `Content-Type`: Encoding of request body (default: `application/transit+json`)
- `Accept`: Preferred response encoding (default: `application/transit+json`)

**Response:**
- `Content-Type`: Encoding of response body
- `Allow`: (405 only) Allowed methods for endpoint

## Schema Documentation

Schema documentation uses Malli's hiccup syntax with inline properties on each field entry.

### Property Keys

**Map-level properties:**

| Key | Type | Description |
|-----|------|-------------|
| `:version` | string | Schema version for client compatibility and cache invalidation |
| `:doc` | string | Human-readable description of the schema |

**Field-level properties:**

| Key | Type | Description |
|-----|------|-------------|
| `:doc` | string | Human-readable description of the field |
| `:deprecated` | boolean/string | Mark as deprecated, optionally with migration note |
| `:example` | any | Example value |
| `:since` | string | Version when field was added |
| `:optional` | boolean | Mark field as optional (Malli built-in) |

**Collection-level properties (on `:vector`, `:sequential`, etc.):**

| Key | Type | Description |
|-----|------|-------------|
| `:ilookup` | `true` or key schema | Enables indexed lookup patterns `{{:query} ?result}`; a key schema also checks keys |
| `:operations` | map | Documents CRUD operations (for tooling/introspection) |

### Examples

Map schema with field docs:

```clojure
(def user-schema
  (m/schema
    [:map {:doc "User account information"}
     [:id {:doc "Unique identifier" :example 12345} :int]
     [:name {:doc "Display name"} :string]
     [:email {:doc "Primary email address"} :string]
     [:role {:doc "User role" :example :admin} [:enum :admin :editor :viewer]]
     [:legacy {:doc "Legacy role field" :deprecated "Use :role instead" :optional true} :string]]))
```

Collection schema with ILookup and operation docs:

```clojure
(def posts-collection-schema
  (m/schema
    [:vector {:ilookup true
              :doc "Blog post collection"
              :operations {:list   "Returns all posts"
                           :get    "Lookup by {:id n}"
                           :create "Provide {:title :content}"
                           :update "Partial updates supported"
                           :delete "Returns deleted post"}}
     post-schema]))
```

The `:ilookup` property tells the pattern compiler that this collection supports indexed lookup patterns like `{{:id 1} ?post}`. Without this annotation, such patterns are rejected at compile time. With a key schema instead of `true`, e.g. `{:ilookup [:map {:closed true} [:id :int]]}`, `{{:id "1"} ?post}` fails with `:invalid-pattern`, and `{{:slug "a"} ?post}` with `:schema-violation`. `[:map-of <key-schema> <value-schema>]` does the same.

Nested schema:

```clojure
(def api-schema
  (m/schema
    [:map {:version "2.0.0" :doc "API root"}
     [:user {:doc "Current user profile"}
      [:map
       [:name {:doc "Display name"} :string]
       [:email {:doc "Primary email"} :string]]]
     [:posts {:doc "Blog posts collection"}
      posts-collection-schema]]))
```

API root schemas can also be plain Clojure maps (not Malli schemas) to allow middleware to `assoc` additional keys. Give each value as an `m/schema`: no rule knows a raw form such as `[:vector post-schema]`, so a pattern under it is refused or binds nil. Use Clojure metadata for root-level properties.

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
pattern     = map-pat | seq-pat | variable | literal | param
map-pat     = "{" (key pattern)* "}"
seq-pat     = "[" pattern* "]"
variable    = "?" name ["?" | "*" | "+"]
param       = "$" name
key         = keyword | map-pat | write-key
write-key   = "[" "nil" map "]" | "[" map (map | "nil") "]"
literal     = string | number | keyword | boolean | nil | map | vector
params      = "{" (keyword literal)* "}"
name        = symbol-chars
```
