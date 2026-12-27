# Flybot Site

This is the code of [flybot.sg](https://www.flybot.sg), the website of our company, where the employees write the blog posts. It is also the biggest example of what you can do with Lasagna Pattern: the browser reads and writes everything with patterns, on one endpoint.

| Library | What the site does with it |
|---|---|
| [collection](../../collection) | Puts the posts, the users and the roles of [Datahike](https://github.com/replikativ/datahike) behind collections, so a member can only edit their own posts |
| [remote](../../remote) | Serves the API to the browser, and checks every pattern with a schema |
| [pattern](../../pattern) | Is what `remote` uses to match the patterns |

## Run it on your machine

You need [Babashka](https://github.com/babashka/babashka), Clojure and Node. From the root of the repository, start a REPL:

```bash
bb dev examples/flybot-site
```

Then start the server:

```clojure
(user/start!)
```

The database is in memory, with some example posts, and you are logged in as Alice, who has all the roles.

For the frontend, start shadow-cljs in the same REPL, and open http://localhost:3000:

```clojure
(require '[shadow.cljs.devtools.server :as shadow-server]
         '[shadow.cljs.devtools.api :as shadow])

(shadow-server/start!)
(shadow/watch :app)
```

## The API

Each role is a key at the top of the API:

| Role | Who has it | What it can do |
|---|---|---|
| `:guest` | Everybody | Read the posts |
| `:member` | An employee who is logged in | Write their own posts |
| `:admin` | A member chosen by an owner | Write any post |
| `:owner` | The emails in `BLOG_OWNER_EMAILS` | Manage the users and their roles |

You can try it in the REPL:

```clojure
(require '[sg.flybot.lasagna.remote.client :as client])

(def pull (client/connect "http://localhost:8080/api"))

;; read a post
(pull '{:guest {:posts {{:post/id 1} ?post}}})

;; create a post
(pull '{:member {:posts {[nil {:post/title "New" :post/content "Hi"}] {:post/id ?id}}}})

;; list the users
(pull '{:owner {:users ?users}})
```

## Where to look in the code

Everything is in `src/sg/flybot/flybot_site`:

- `server/system/api.clj` is the API, with the roles and the schema. Start with this one.
- `server/system/db/post.cljc` is the `DataSource` of the posts.
- `server/system.clj` starts the database and the server.
- `ui/core.cljc` sends the patterns from the browser.

## Configuration

On your machine, you do not need any. For production, all the environment variables are in [.env.example](./.env.example).

## Tests

```bash
bb test examples/flybot-site
```

## Deployment

Change the version in `resources/version.edn`, merge it, then run this. The CI does the rest:

```bash
bb tag examples/flybot-site
```
