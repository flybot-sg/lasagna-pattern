# Kanban

A kanban board for the plans and progress of many projects. It is the example app for [`sync`](../../sync) and the sync side of [`remote`](../../remote), as [flybot-site](../flybot-site) is for the pull API. Several people work on the same boards, cards change often, and each person sees only their own projects.

The design and its rationale are in [DESIGN.md](./DESIGN.md). **Status:** phases 1-5 of the design are built: the board, offline edits, progress, the connector framework, and a GitHub issues connector.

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

## Progress

The plan is the lanes; progress is cards moving through them, read back from Datahike's history. Every card transaction records who made it (`:tx/by`), so nothing else is kept.

- **Card history**: a card's dialog lists its moves, archiving and restoring, with who and when.
- **Progress view**: per project, how many cards each lane held at the end of each day (a cumulative flow, as stacked columns), over the last 14, 30 or 90 days in the reader's time zone. Above it: cards done in the last 7 days, the median lead time from creation to the last lane, and the cards in progress. A table view lists every value.
- Lanes are ordered stages, so the chart wears one hue from light (the first lane) to dark (the last), validated to keep each step apart. Five steps is as many as stay distinct: a project with more lanes shows its first, its middle ones together, and its last; the table keeps every lane.

The dev seed moves its demo cards over the last three weeks, so the view has something to show.

## Connectors

The app's database is the source of truth; an external tracker, such as GitHub issues, is a mirror that can be connected, removed or replaced with nothing lost. A connector (`server/connector.clj`) runs inside the server as a sync client of its project, over an in-process transport (`server/connector/local.clj`), so its writes pass the same accept function as a browser's. It may create cards in its project and change only the attributes it mirrors, and history names it as their author.

- **Inbound**: an external item becomes a card the first time it is seen, in the lane it names or the first lane. After that, what changed outside is changed on the card. A late event is dropped; a repeated one, or our own write coming back, changes nothing.
- **Outbound**: when a linked card's mirrored fields differ from what the external item has, all of them are written out. Cards made in the app are not exported.
- **Reconcile**: on start and every five minutes, items changed outside since the last reconcile go through inbound, then every linked card through outbound. This catches missed webhooks, downtime and failed writes.

A kind of connector implements the `Connector` protocol (`mirrored`, `inbound`, `outbound!`, `reconcile!`) and is registered in the system's `::connector-factories`. `connector_test.clj` runs the framework against a fake tracker.

A project's admins manage its connectors in its **Settings** panel: add one, change its config, remove it (its cards stay). Each shows whether it is running, when it last reconciled, and the last thing that failed. The panel offers only the kinds the server can run. A connector reads its project's lanes as it starts, so changing the lane ids, or which lane is first, starts it again.

### GitHub

`server/connector/github.clj` mirrors a project to a repo's issues through a GitHub App (DESIGN.md §9.8). An issue's title, body and labels are the card's title, body, lane and tags: a `lane:<lane>` label gives the lane, and a closed issue is in the done lane. Issues with the `kanban` label or a lane label become cards; one without a lane label goes to the first lane, and no label is written to it. A connector set to import open issues also takes every open issue that the repo's owner, a member or a collaborator opened, labelled or not; strangers' issues on a public repo stay out. Pull requests never become cards. Moving a card writes its labels in one request, and moving it to done closes the issue.

To set it up:

1. Create a GitHub App with Issues read and write and Metadata read permissions, subscribed to the Issues and Label events, with a webhook secret. Either webhook content type works; JSON is GitHub's default. Its webhook URL is `https://<your server>/hooks/github`; in development, a [smee.io](https://smee.io) channel.
2. Generate its private key, and install it on the repos to mirror.
3. Point `KANBAN_GITHUB_APP` at an EDN file, kept out of the repo:
   ```clojure
   {:app-id 123456 :private-key "/path/to/app.pem" :webhook-secret "..."
    :repos #{"acme/web" "acme-labs/*"}}
   ```
   `:repos` lists the repos a project's admin may connect, `owner/*` any repo of that owner; without it, none. Anyone who creates a project is its admin, and the App may be installed on repos they shouldn't read.
   Without it, `user/start!` uses `~/.config/flybot-kanban/github-app.edn` when that exists.
4. Connect a project in its Settings panel, by repo (or `(user/add-github! project-id "owner/repo")` at the REPL). The lane labels and the import label are created on the repo, and again for lanes added later.
5. In development, forward the channel: `npx smee-client --url <channel> --target http://localhost:8080/hooks/github`.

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
| `KANBAN_GITHUB_APP` | Path to the GitHub App's EDN config; GitHub connectors run when set |

## Access

| Who | Can |
|---|---|
| Any logged-in user | Create a project (becoming its admin) |
| Project viewer | See its board |
| Project editor | Add, edit, move and archive its cards |
| Project admin | All of the above; rename it, change its lanes, manage its members and connectors (the Members and Settings panels) |

A member can be added once they have logged in, and a project always keeps at least one admin. A lane that unarchived cards are in can't be removed; renaming a lane keeps its id. Adding, removing or changing a member resyncs their open boards; logging out, or a session timing out, closes the user's sync connections. A timeout is noticed at the session's next request, so an idle tab keeps its open board until then.

## Pull API

```clojure
'{:member {:me ?me}}                                                   ; identity, memberships
{:member {:projects {[nil {:project/name "X"}] '?p}}}                   ; create a project
{:member {:projects {[{:project/id id} {:project/name n :project/lanes [...]}] '?p}}} ; rename, change lanes (admin)
'{:member {:members {{:project/id id} ?ms}}}                           ; members
{:member {:members {[nil {:project/id id :user/email e :member/role :editor}] '?_}}} ; add (admin)
{:member {:members {[{:project/id id :user/id u} nil] '?_}}}           ; remove (admin)
'{:member {:connectors {{:project/id id} ?cs}}}                         ; connectors, with status (admin)
{:member {:connectors {[nil {:project/id id :connector/system :github
                             :connector/config {:repo "o/r"}}] '?c}}}   ; add (admin)
{:member {:connectors {[{:connector/id c} {:connector/config {...}}] '?c}}} ; change config (admin)
{:member {:connectors {[{:connector/id c} nil] '?_}}}                   ; remove, cards stay (admin)
'{:member {:connectors/systems ?ss}}                                     ; kinds the server runs
'{:member {:cards/history {{:card/id id} ?events}}}                     ; a card's moves
'{:member {:projects/flow {{:project/id id :days 30 :offset 480} ?f}}}  ; cards per lane per day
```

Cards are not in the pull API: they are written only over sync.

## Layout

```
src/sg/flybot/kanban/
├── board.cljc              shared: replica layout, card schema, ranks, board edits
├── server/
│   ├── system.clj          fun-map system, Jetty
│   ├── connector.clj       Connector protocol, inbound, outbound, reconcile
│   ├── connector/
│   │   ├── local.clj       in-process sync transport
│   │   └── github.clj      GitHub App auth, issue mapping, webhooks
│   └── system/
│       ├── cfg.clj         config
│       ├── db.clj          Datahike schema, reads, card transactions, links
│       ├── auth.clj        oie, Google OAuth (as flybot-site)
│       ├── sync.clj        trees, accept, the sync server
│       ├── progress.clj    card history and flow, from Datahike's history
│       └── api.clj         pull API: me, projects, members, connectors, progress
└── ui/
    ├── core.cljs           state atom, actions, pull client, sync connection
    └── core/
        ├── state.cljc      UI state functions
        ├── chart.cljc      the flow chart
        └── views.cljc      Replicant views
```

## Tests

```bash
bb test examples/kanban
```

RCT in the source files (the flow arithmetic and chart geometry among them), `api_test.clj` (two admins demoting each other at once; history and flow through the API; lanes renamed, reordered and refused while holding cards; connectors added, changed, refused, run again on new lanes and removed), `sync_test.clj` (several users against the sync server: reads by membership, refused writes, concurrent tags), `connector_test.clj` (the connector framework against a fake tracker: import, webhooks, late and echoed events, writes out, retries, removal, unknown lanes, status, a restart), `github_test.clj` (the App's key and JWT, webhook signatures, and a project mirrored to a fake GitHub API: import rule, labels written at once, done and reopen, tokens kept, 304s), and `system_test.clj` (the dev system on Jetty: the pull API over HTTP, the board over SSE with the JVM client).
