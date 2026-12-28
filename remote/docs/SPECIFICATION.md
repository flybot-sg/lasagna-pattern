# Protocol

This page is for people who write a client for `remote`. To use `remote` in Clojure, read the [README](../README.md).

## Requests

| Request | What it does |
|---|---|
| `POST /api` | Runs a pattern |
| `GET /api/_schema` | Returns the schema, if there is one |

The body of the `POST` has the pattern, and the values of its parameters if it has some:

```clojure
{:pattern {:posts {{:id $id} {:title ?title}}}
 :params  {:id 1}}
```

`Content-Type` is the format of the body, and `Accept` is the format you want back: `application/transit+json`, `application/edn` or `application/transit+msgpack`.

## Responses

The body has the value of each variable, and the keys are symbols:

```clojure
{title "A wizard is never late"}
```

If something is refused, there is also a list of errors. The `:path` says which part of the pattern it is about:

```clojure
{title   "A wizard is never late"
 :errors [{:code :forbidden, :reason "Admin only", :path [:admin]}]}
```

The status is 200 if a part worked. If nothing worked, it is the status of the first error.

## Error codes

| Code | Status | When |
|---|---|---|
| `:invalid-request` | 400 | There is no pattern in the body |
| `:decode-error` | 400 | The body does not match its `Content-Type` |
| `:schema-violation` | 403 | The schema does not allow it |
| `:forbidden` | 403 | The user is not allowed to do it |
| `:not-found` | 404 | There is no such URL, no item to update or delete, or no collection to write to. To read a missing item gives nil, with a 200 |
| `:method-not-allowed` | 405 | It is not a `POST`, or a `GET` for the schema |
| `:invalid-pattern` | 422 | The pattern is not valid |
| `:match-failure` | 422 | The data does not match the pattern |
| `:binding-conflict` | 422 | The same variable has two different values |
| `:invalid-query` | 422 | The collection cannot search with this key |
| `:invalid-mutation` | 422 | The collection refuses this value |
| `:execution-error` | 500 | The code of the server threw an exception |
| `:encode-error` | 500 | The response cannot be written in this format |

A server can also have its own codes.
