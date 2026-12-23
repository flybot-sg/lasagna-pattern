# Kanban: Design

A kanban board for tracking the plan and progress of many projects. It is the example app for [`sync`](../../sync) and the sync side of [`remote`](../../remote), in the same way that [flybot-site](../flybot-site) is the example for the pull API. Several people work on the same boards at once, cards change often, and each person may see a different set of projects. Live updates, offline edits and structural authorization are all needed here.

**Status:** phases 1-5 are built: the board, offline edits, progress, the connector framework and the GitHub connector, with project settings for admins. See the [README](./README.md).

## 1. Goals and non-goals

Goals:

- Boards for many projects. Each project has its own lanes, and each card sits in one lane.
- The app's own Datahike database is the source of truth.
- Every client sees changes live and can keep editing offline: `sync` in `:replica` mode over `remote.sync`.
- Authorization is per project and structural: each user's data tree shows only their own projects.
- Optional connectors that mirror a project to an external tracker, with GitHub first. Removing a connector loses no data.

Non-goals, for now:

- Collaborative editing of card text. A card's body is one last-writer-wins value.
- Comments, notifications and attachments.
- Running more than one server process (see §12).
- Connectors other than GitHub. The connector interface is designed to allow them.

## 2. Principles

- **We own the data.** External systems are mirrors. They can be connected, disconnected or replaced, and the app keeps working with nothing lost.
- **There is one write path.** Every change to a card, whether it comes from a browser or from a connector, is a sync `:change` that passes through the same accept function, the same authorization and the same conflict resolution.
- **Authorization is structural.** Each subscriber's data tree is built from its session, and writes go through that tree's collections, as they do in flybot-site.
- **The plan is not an entity.** The lanes are the plan, and a card moving between lanes is the progress. The history of those moves comes from Datahike's history, not from a table of its own.

## 3. Architecture

```
 browser (Replicant)                                   server (JVM, fun-map system)
 ┌────────────────────────┐   SSE (or WS)   ┌──────────────────────────────────────────────┐
 │ sync.connection        │◀──────────────▶│ remote.sync server (Hub)                     │
 │  replica (lww)         │                 │   :data   session → role tree                │
 │  local-storage store   │                 │   :accept proposal → one Datahike tx         │
 └────────────────────────┘                 │        ▲                                     │
 browser ── pull API (/api) ──────────────▶│ remote make-handler: projects, members,      │
                                            │   connectors, history (notify!/resync!)     │
                                            │        ▲ local transport (in-process)        │
                                            │ connector client (sync.connection, replica)  │
                                            │   ▲ inbound: webhooks, reconcile             │
                                            │   ▼ outbound: listener → GitHub API          │
                                            │                                              │
                                            │ Datahike  ◀── source of truth                │
                                            └──────────────────────────────────────────────┘
```

| Concern | Carried by |
|---|---|
| Cards: reading, editing, moving, creating, archiving | `sync`, `:replica` mode |
| Projects: reading them and their lane configuration | `sync`, same subscription, read-only |
| Projects, memberships and connectors: writing | Pull API (`remote` `make-handler`), then `notify!` or `resync!` |
| Progress: lane history, cumulative flow | Pull API, computed from Datahike history |
| Login, roles | As in flybot-site (oie, Google OAuth) |

## 4. Data model (Datahike)

`user` and `role` come from flybot-site unchanged. New entities:

| Entity | Attributes | Notes |
|---|---|---|
| project | `:project/id` (string UUID, unique), `:project/name`, `:project/lanes` | `:project/lanes` is a vector such as `[{:lane/id :backlog :lane/name "Backlog"} …]`. A vector is one LWW leaf. |
| member | `:member/project`, `:member/user`, `:member/role` (`:viewer`, `:editor` or `:admin`) | Unique on project and user. |
| card | `:card/id` (string UUID, unique), `:card/project`, `:card/title`, `:card/body`, `:card/lane`, `:card/rank`, `:card/tags`, `:card/archived?`, `:card/created-by`, `:card/created-at`, `:card/updated-by` | `:card/tags` has cardinality many. `:card/project` is the project's id string. |
| connector | `:connector/id`, `:connector/project`, `:connector/system` (`:github`), `:connector/config` | `:config` holds the repo, lane labels and import rule (§9.8). |
| link | `:link/card`, `:link/connector`, `:link/ref` (e.g. `"org/repo#42"`), `:link/synced`, `:link/pushing`, `:link/seen`, `:link/remote-at` | Private to the connector. It is never synced to clients (§9.4). |

Design points:

- **Card ids come from the client** (a random UUID), so a card created offline has its final id straight away. `(conj cards card)` on the replica is enough.
- **The lane is an attribute, not a tag.** If the lane were a tag in an add-wins set, two concurrent moves would leave the card with two lane tags. As a last-writer-wins attribute, the card always ends up in exactly one lane. A lane label such as `lane:doing` belongs to the GitHub connector's mapping only.
- **Cards are archived, never deleted.** With lww, deleting an entity loses to a concurrent edit stamped later, which brings the card back with only that one attribute (see the sync design, §9). Archiving is an ordinary LWW write. Hard deletion is an admin action in the pull API.
- **Fields the server owns.** The tree's `cards` collection sets `:card/created-by`, `:card/created-at` and `:card/updated-by`. It refuses any client write to them.

## 5. Data trees and authorization

The canonical source and the replica layout are shared by the server and every client:

```clojure
(def layout
  {:collections {[:projects] :project/id
                 [:cards]    :card/id}
   :types       {'[:cards ?_ :card/tags] :set}})

;; source: unrestricted, the same layout
{:projects (projects-coll conn) :cards (cards-coll conn)}
```

Each connection's `:data` fn builds a tree from its request:

```clojure
(defn role-tree [conn request]
  (let [uid (session-user request)]
    {:member {:projects (member-projects conn uid)      ; read-only
              :cards    (member-cards conn uid)}}))      ; read: cards of own projects
```

- `member-cards` shows only cards whose project the user belongs to. Writing needs `:editor` or `:admin` on the card's project, and on its new project too when a card is moved between projects. The API schema checks the writes, with `collection.malli/lookup-key-schema`.
- A viewer's write throws in the collection, the accept function rejects it, and the client rolls the change back. No separate permission code is needed in the sync layer.
- Projects are read-only in the tree. They are created and configured through the pull API, which calls `server/notify!` with `[['?_ :projects {:project/id id}]]`.
- When membership changes, the pull API calls `remote-sync/resync!` for that user's clients, so revoked projects are dropped from their replicas.
- **Client ids.** `sse/wrap-sync` gets `:client-id (fn [req] (str "user:" uid "/" client-param))`. Connectors use the id `connector:<id>`, which no network request can produce (§9.2).

There is one flat `:cards` collection, with no per-project collections. lww declares collections at fixed paths, so a collection nested under each project would need a declaration per project.

## 6. Subscriptions

**Browser:** one replica subscription.

```clojure
(conn/subscribe! c :board '{:projects ?projects :cards ?cards}
                 {:mode :replica :scope [:member]}
                 render! (fn [_]))
```

The view picks the current project's cards and groups them by lane, sorted by `:card/rank`. The read-set is `[:cards]`, so every change to any card runs every subscription's `restrict` step. Only cells the subscriber's tree shows are ever sent. This is coarse but correct, and cheap for a few thousand cards (sync design, §9: about 0.05 ms per `notify` at 100k entities).

**Progress** uses the pull API, not a subscription: `'{:member {:cards/history {{:card/id id} ?moves}}}` gives a card's lane changes with their times and authors. `'{:member {:projects/flow {{:project/id id} ?flow}}}` gives card counts per lane over time. Both come from `(d/history db)` on `:card/lane` and `:card/archived?`, as flybot-site's `:posts/history` does. Each card transaction records its author as `:tx/by` on the transaction entity, so history knows who made each change without keeping anything else. A card that moved to another project counts in its current one.

## 7. Write path

A proposal can touch several cards (in the first cut, one drag touches one card). The accept function first checks every write through the subscriber's tree, then transacts once:

```clojure
(defn accept [{:keys [tree] :as proposal} cb]
  (try
    (let [tx (tx-for (:cards tree) proposal)]  ; authorizes; throws when forbidden or invalid
      (d/transact conn tx)
      (cb {:result :ok}))
    (catch Exception e
      (cb {:error {:type :rejected :message (ex-message e)}}))))
```

`tx-for` (in `system.sync`) is the batch form of `mutate!` on the tree's `:cards`. It writes **only the attributes in `paths`**, never whole entities. Accept functions can run concurrently, each one starting from the state before the others commit, so writing a whole entity would undo a concurrent change to another attribute.

`:card/tags` is an add-wins set. It is persisted as a difference: the elements in `after` but not `before` are added and the ones removed are retracted, never written as the `after` value. If it were written whole, two concurrent tag additions would overwrite each other. The sync design gives the same rule for counters.

## 8. Ordering cards

`:card/rank` is a fractional-index string generated on the client, between the keys of the card's new neighbours. If two clients insert at the same spot concurrently they produce equal ranks, and the card id breaks the tie. `:card/lane` and `:card/rank` are separate LWW leaves, so two concurrent moves of the same card can leave it with one move's lane and the other's rank. The result is still a valid order, because ranks compare across lanes.

## 9. Connectors

### 9.1 Interface

```clojure
(defprotocol Connector
  (mirrored   [c])                               ; the card attributes it mirrors, e.g. #{:card/title :card/lane}
  (inbound    [c event])                         ; external event → [{:ref r :remote-at t :fields {card-attr v}}]; pure
  (outbound!  [c ref fields cb])                 ; write every mirrored field of a card; cb {:result} or {:error}
  (reconcile! [c since cb]))                     ; items changed since `since` (nil: all); cb {:result {:items :at}}
```

The framework speaks card attributes only. How they map to the external item is each connector's own business, and most of it is data. For GitHub (§9.8):

```clojure
{:card/title    {:field :title}
 :card/body     {:field :body}
 :card/lane     {:labels :lane :state :closed}  ; a lane label, e.g. "lane:doing"; closed is the done lane
 :card/tags     {:labels :other}                ; every label that is not a lane label
}
```

`:card/archived?` is not mirrored to GitHub: archiving a card is the app's own business, and closing an issue already means done.

`:card/rank` is not mirrored, because external trackers have no order. It stays in the app.

An item marked `:import? false` becomes a card only if it is linked already: GitHub marks issues without the import label or a lane label, unless `:import-open?` takes them (§9.8). A lane the project does not have, or none, is the project's first lane, for an import or a linked card alike. Whether a lane changed is decided on the item's own value, so the card's lane is written back to the item, as for an import. An item marked `:no-lane? true` names no lane at all, e.g. an issue without a lane label: it is imported into the first lane, taken as its own, so nothing is written back, and a linked card keeps its lane. Moving the first lane elsewhere moves none of those cards.

`:remote-at`, `since` and `:at` are epoch milliseconds. `since` may go back: an item that could not be taken in (refused, or its project not yet loaded) moves it back to just before the item, so the next reconcile asks for it again.

A project's admins add, change and remove connectors through the pull API's `:connectors` collection: `connector/add!`, `update!` and `remove!` start, run again or stop them to match. A config the connector's factory refuses changes nothing. Each connector keeps its status in memory: whether it has its project, when it last reconciled, and the last step that failed (`:start`, `:subscribe`, `:reconcile`, `:inbound` or `:outbound`), with when and why; only the most recent error is kept, as the log has the rest. A connector reads its project's lanes as it starts, so a change of the project's lane ids runs its connectors again (`connector/restart!`); a rename of a lane, keeping its id, does not.

Every step that waits on someone else ends exactly once: `outbound!` by its callback, by throwing, or after a minute without an answer, which frees the card and clears `:link/pushing`. A first subscription that fails is tried again. A connector that cannot start is logged and left out, and the server still starts.

`outbound!` gets every mirrored field, not only those that changed: a tracker that writes some of them together, as GitHub does labels, needs them all, and writing what is already there is harmless. Only linked cards are written out; a card made in the app is not exported (it could be, as a later step). The time of the last reconcile is kept in memory, so a restart reconciles everything once.

### 9.2 The connector is a sync client

Each connector runs inside the server process as a `remote-sync/connect` client, with its own replica (actor `connector:<id>`) and an **in-process transport**. That transport is a channel pair that calls `transport/opened!` and `transport/received!` on the hub on one side and the client's `on-message` on the other. Messages are not encoded. The request passed to `opened!` is `{::connector id}`, so the server's `:data` fn builds the connector's tree:

```clojure
{:connector {:cards (connector-cards conn connector-id)}}  ; cards of the connector's project; writes only mapped fields
```

The connector therefore gets the browsers' accept function, authorization and LWW/HLC merging, with no second write path. Its writes set `:card/updated-by` to `connector:<id>` through the tree, so the accept function knows who wrote them without trusting the delta's `:actor`.

The transport lives in the example first. It could move into `remote` later, as `remote.sync.local`.

### 9.3 Inbound: external to app

1. The webhook arrives and its signature is verified. `inbound` turns it into items.
2. For each item, the connector finds the link by `:ref`. When there is none and the item matches the import rule, it creates a card and a link.
3. If `:remote-at` is older than `:link/remote-at`, the item is dropped. This covers late deliveries. An item as old as the last one seen is dropped only when its fields equal those then seen, `:link/seen`: GitHub's times are whole seconds, so a second edit within the second has the same time and is taken. Comparing such an item with `:link/synced` instead would not do: a copy fetched before our write landed has the old fields at the old time, and once the write has moved `:link/synced` on, it would read as a change outside and undo the write. An event that says more than the item's state, such as GitHub's reopen, gives `:listed` too, the fields as a reconcile would list them, and those are what `:link/seen` keeps.
4. A field is ignored when it equals `:link/synced` or `:link/pushing`, because it is our own write coming back. Every other changed field becomes `conn/change!` on the connector's replica.
5. On ack, `:link/synced` and `:link/remote-at` are updated. On reject, the connector logs it, and the next reconcile tries again.

### 9.4 Outbound: app to external

The connector's subscription listener receives its cards each time they change. For each linked card, it compares the mapped fields with `:link/synced`. Changed fields are written to `:link/pushing` and then sent with `outbound!`. On success they move to `:link/synced`. On failure `:link/pushing` is cleared, and the next reconcile retries.

Link state is the connector's own bookkeeping, so the connector writes it straight to Datahike, outside sync. No client ever reads it.

### 9.5 Reconcile

On start, and every few minutes after, `reconcile!` lists the external items changed since the last reconcile, using conditional requests. The items go through §9.3. Then the outbound comparison of §9.4 runs over every linked card. This catches missed webhooks, server downtime and outbound failures.

### 9.6 Conflicts

An inbound change is stamped by the connector's HLC **when it arrives**, not when it happened outside. A webhook delayed past a newer edit made in the app therefore wins. The check in step 3 bounds this to events newer than the last one seen, which leaves a small window, documented in §12. The external system's own conflicts, such as two edits made on GitHub, are settled before the webhook is sent.

### 9.7 Disconnecting

Deleting a connector deletes its connector entity and its links, and the cards stay. Moving to another tracker means connecting a different connector and importing or linking by ref.

### 9.8 GitHub

- **A GitHub App**, installed on the organisations or repos to mirror. It needs read and write access to issues and read access to metadata. It calls the API with installation tokens and verifies each webhook with HMAC-SHA256 (`X-Hub-Signature-256`). It subscribes to the `issues` and `label` events. Private repos work the same way as public ones.
- **The App's credentials** are server config, never in the database: `KANBAN_GITHUB_APP` names an EDN file with `:app-id`, `:private-key` (the path to the App's `.pem`), `:webhook-secret` and `:repos`, the repos connectors may mirror (`owner/repo`, or `owner/*` for any of an owner's). Anyone can create a project and so administer its connectors, and the App may be installed on repos they shouldn't read: a repo outside `:repos` is refused, and without `:repos` every one is. The server signs a JWT with the key and trades it for installation tokens, kept until five minutes before they expire and fetched one at a time.
- `:connector/config`: `{:repo "org/repo" :lane-labels {:backlog "lane:backlog" …} :import-label "kanban" :import-open? false :done-closes? true :done-lane :done}`. Only `:repo` is needed: the installation is always looked up from the repo, never configured, and lane labels default to `lane:<lane>` for each of the project's lanes. Any `lane:<x>` label names lane `x`. Lane labels and the import label that don't exist are created when the connector starts, which it does again, in the background, when the set of the project's lane ids, or its first lane, changes. A project has at most one connector to a repo. Starting clears `:link/pushing` left by a run stopped mid-write, so the write's value coming back is not taken for our own. Lane ids never change once made: the settings panel derives a new lane's id from its name, never one the project's cards are still in, and short enough for its label (45 characters), and a rename changes only `:lane/name`, so a lane's label stays. A config outside this shape is refused.
- **Webhooks** arrive at `POST /hooks/github`, before any session middleware. A delivery whose `X-Hub-Signature-256` doesn't match the body is refused, and without a secret none is taken. An `issues` event goes to the connectors of its repo; a `label` event, a label renamed or deleted, makes them reconcile. A deleted or transferred issue leaves its card as it is.
- **Reconcile** lists `GET /repos/{repo}/issues?state=all&sort=updated&since=…`, skipping pull requests. GitHub's `since` is whole seconds and inclusive, so nothing is missed; an issue seen again is dropped by step 3. A first page unchanged since the last call is answered 304 through its ETag, which costs no rate limit.
- **Labels are written together:** setting an issue's labels replaces all of them in one request, so the lane label and the tags change atomically.
- **Import rule:** issues carrying the import label or any lane label become cards. With `:import-open?`, off by default, so does every open issue whose `author_association` is `OWNER`, `MEMBER` or `COLLABORATOR`: on a public repo, a stranger's issue does not reach the board. An issue without a lane label, and not closed into done, names no lane (`:no-lane?`): imported into the first lane, it gets no label written back, so connecting a repo with many open issues sends no burst of label writes, and its card stays where it is after, even when the lanes are reordered. Removing an issue's lane label leaves its card where it is.
- **Moving to `:done`** closes the issue when `:done-closes?` is set, and a closed issue is in the done lane whatever its labels. An open issue given the done lane's label also moves its card to done. Reopening the issue (the webhook's `reopened` action) moves the card to the lane its labels name, or to the first lane when that is still the done lane or there is none; a reopen seen only by a reconcile, its webhook missed, leaves the card in done until the issue is given another lane label. Its other labels never move it: an issue without a lane label names no lane, which keeps the card's. `:done-closes?` is off when the project has no done lane, so a closed issue is never reopened by being imported into another lane, and when the done lane is the first lane, so an open issue without a lane label is never closed by landing in it.
- **Development:** GitHub can't reach `localhost`, so the App's webhook URL is a smee.io channel, forwarded with `npx smee-client --url <channel> --target http://localhost:8080/hooks/github`. smee forwards GitHub's bytes and signature unchanged, so deliveries verify as in production.

## 10. Server

The system is built with fun-map, as in flybot-site. Proposed namespaces, under `sg.flybot.kanban`:

```
server/system.clj          fun-map system: db, sync server, http, connectors
board.cljc                 shared with the browser: replica layout, card schema, ranks, board edits
server/system/db.clj       schema, conn, reads, card transactions
server/system/auth.clj     oie + Google OAuth, as flybot-site
server/system/api.clj      pull API: projects, members, connectors, history, flow
server/system/sync.clj     registry, :data (role trees), tx-for, accept, client ids
server/connector.clj       Connector protocol, link bookkeeping, inbound/outbound/reconcile
server/connector/local.clj in-process Transport
server/connector/github.clj  GitHub App auth, webhooks, API
ui/…                       Replicant board, sync connection, pull client
```

The sync registry uses `lww/replica` with layout §5 and actor `"server"`, plus `sync/memory-history`. A scheduled task calls `server/expire!`; another, every 30 seconds, calls `ksync/read-unread!`, which reads the source again where a database failure left it unread (#52). SSE is the default transport (async Jetty), and WebSocket is offered at a second path.

## 11. Client

- Replicant, as in flybot-site. A `sync.connection` from `remote-sync/connect` over `sse/transport`, with `lww/replica` (actor = the client id) and `store/local-storage-store`.
- The client id is kept in `localStorage` next to the store, so a reload resumes instead of taking a fresh snapshot.
- A project's admins have a Members panel and a Settings panel. Settings edits a draft of the name and lanes, saved as one pull API write; a lane shows how many unarchived cards are in it, and one with cards can't be removed. Below, the project's connectors, with their status, and a form to add one of the kinds the server runs (`:connectors/systems`).
- On start: `:on-restore` attaches the `:board` listener and renders the saved replica, online or not. `:on-status` drives an offline indicator. Pending changes show a marker on their cards. A reject rolls the change back and shows a toast.
- Dragging a card is `(conn/change! c :board #(-> % (assoc-in [:cards {:card/id id} :card/lane] lane) (assoc-in [:cards {:card/id id} :card/rank] rank)) cb)`.
- On logout, the client clears the store and calls `close!`. After a login or role change it calls `reconnect!`.

## 12. Limits and risks

- **One server process.** The canonical replica and the SSE streams live in memory. Running several processes would need sticky sessions plus a shared registry, which is out of scope.
- **The canonical replica holds every card** that any subscription reads, which in practice means all of them. That is fine up to tens of thousands.
- **A late webhook can overwrite a newer app edit** (§9.6).
- **Card bodies are LWW.** When two people edit the same body at once, one edit is lost.
- **`:card/tags` keeps a tag for every add and remove** (lww `:set`), so it grows with its history.
- **An idle session's board stays open.** The idle timeout is noticed at the session's next request, which closes its sync connections. Until then, an idle tab with its stream open keeps getting pushes.
- **Revoking a membership needs a resync.** Until the user reconnects or is resynced, a client keeps what it already holds.
- **Rank keys grow** when cards are inserted at the same spot again and again. A rebalancing pass in the pull API can rewrite them if that ever matters.

## 13. Rollout

1. **Board.** Schema, collections, auth, the pull API for projects and members, the sync server over SSE, and the Replicant board with drag and drop. Dev mode auto-logs in, as in flybot-site.
2. **Offline.** The local-storage store, restore, the pending markers and the offline indicator.
3. **Progress.** Card history and per-project flow from Datahike history.
4. **Connector framework.** The in-process transport, the connector client, link bookkeeping and reconcile, tested against a fake connector.
5. **GitHub.** App auth, webhooks, the label mapping and import.

## 14. Open questions

- Should the in-process transport move into `remote` as `remote.sync.local` once the connector works?
- Should one connector client serve every project with a GitHub connector, or should there be one client per connector? The design above uses one per connector, which keeps each tree and actor small.
- Should GitHub assignees map to users? That would need a link between users and GitHub logins.
