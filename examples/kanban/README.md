# Kanban

A kanban board for the plans and progress of many projects. It is the example app for [`sync`](../../sync) and the sync side of [`remote`](../../remote), as [flybot-site](../flybot-site) is for the pull API. Several people work on the same boards, cards change often, and each person sees only their own projects.

The design and its rationale are in [DESIGN.md](./DESIGN.md). **Status:** phase 1 of the design, the board, is built. Offline storage works too; progress history and connectors (GitHub) are not built yet.

## How the components are used

| Component | Usage |
|---|---|
| [sync](../../sync) | Each browser holds an lww replica of the projects and cards it may see, edits it, and gets other people's edits pushed |
| [remote](../../remote) | The sync server and client over Server-Sent Events (`remote.sync.sse`); the pull API for projects and members |
| [collection](../../collection) | Pull API collections, with Malli-validated writes |
| [pattern](../../pattern) | The board subscription `'{:projects ?projects :cards ?cards}` and every pull |

## What happens on an edit

1. Dragging a card is `conn/change!` on the browser's replica (`board/move-card`). It shows at once and is saved in `localStorage`.
2. The change goes to the server over SSE. `sync` checks it against what the user's tree shows.
3. The accept function (`system.sync/make-accept`) asks the user's tree for the transaction (`tx-for`): only editors and admins of the card's project may write, only card attributes, validated with `board/card-schema`. It writes the changed attributes in one Datahike transaction.
4. Other members' browsers get the change pushed. A refused change rolls back in the browser that made it.

Offline, edits stay pending (the header shows how many) and are sent on reconnect.

## Quick start

Commands run from the repository root unless noted. The backend needs JDK 11+ (Datahike), and the frontend needs Node.

```bash
cd examples/kanban && npm ci
bb dev examples/kanban          # nREPL with shadow-cljs
```

In the REPL:

```clojure
(user/start!)                   ; dev mode: Ann logged in, a demo project seeded, port 8080
(require '[shadow.cljs.devtools.server :as server] '[shadow.cljs.devtools.api :as shadow])
(server/start!)
(shadow/watch :app)             ; http://localhost:3000, proxying to 8080
```

Or build the frontend once (`bb release` in `examples/kanban`) and open http://localhost:8080.

Dev mode logs every request in as the configured user. To try two users, use `:dev-with-oauth2` with two Google accounts.

## Configuration

As flybot-site, from environment variables or a config map (`server/system/cfg.clj`):

| Variable | Description |
|---|---|
| `KANBAN_MODE` | `prod` (default), `dev`, `dev-with-oauth2` |
| `KANBAN_PORT`, `KANBAN_BASE_URL` | HTTP port (8080), base URL for OAuth redirects |
| `DATAHIKE_BACKEND`, `DATAHIKE_PATH`, `DATAHIKE_ID` | `mem` (default) or `file` |
| `GOOGLE_CLIENT_ID`, `GOOGLE_CLIENT_SECRET` | Google OAuth, required in `prod` and `dev-with-oauth2` |
| `KANBAN_OWNER_EMAILS` | Comma-separated emails granted every app role at first login |
| `KANBAN_ALLOWED_EMAILS` | Regex of emails allowed to log in |
| `SESSION_SECRET`, `SESSION_TIMEOUT` | 32 hex characters, required in `prod`; idle timeout in seconds |
| `KANBAN_SEED` | `true` to seed a demo project for the dev user |

## Access

| Who | Can |
|---|---|
| Any logged-in user | Create a project (becoming its admin) |
| Project viewer | See its board |
| Project editor | Add, edit, move and archive its cards |
| Project admin | All of the above; rename it, change its lanes, manage its members |

A member can be added once they have logged in, and a project always keeps at least one admin. Adding, removing or changing a member resyncs their open boards; logging out, or a session timing out, closes the user's sync connections. A timeout is noticed at the session's next request, so an idle tab keeps its open board until then.

## Pull API

```clojure
'{:member {:me ?me}}                                                   ; identity, memberships
{:member {:projects {nil {:project/name "X"}}}}                        ; create a project
{:member {:projects {{:project/id id} {:project/lanes [...]}}}}        ; change lanes (admin)
'{:member {:members {{:project/id id} ?ms}}}                           ; members
{:member {:members {nil {:project/id id :user/email e :member/role :editor}}}} ; add (admin)
{:member {:members {{:project/id id :user/id u} nil}}}                 ; remove (admin)
```

Cards are not in the pull API: they are written only over sync.

## Layout

```
src/sg/flybot/kanban/
├── board.cljc              shared: replica layout, card schema, ranks, board edits
├── server/
│   ├── system.clj          fun-map system, Jetty
│   └── system/
│       ├── cfg.clj         config
│       ├── db.clj          Datahike schema, reads, card transactions
│       ├── auth.clj        oie, Google OAuth (as flybot-site)
│       ├── sync.clj        trees, accept, the sync server
│       └── api.clj         pull API: me, projects, members
└── ui/
    ├── core.cljs           state atom, actions, pull client, sync connection
    └── core/
        ├── state.cljc      UI state functions
        └── views.cljc      Replicant views
```

## Tests

```bash
bb test examples/kanban
```

RCT in the source files, `api_test.clj` (two admins demoting each other at once), `sync_test.clj` (several users against the sync server: reads by membership, refused writes, concurrent tags), and `system_test.clj` (the dev system on Jetty: the pull API over HTTP, the board over SSE with the JVM client).
