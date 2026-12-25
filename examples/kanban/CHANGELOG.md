# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- Project settings: a project's admins rename it, add, rename, reorder and remove its lanes, and manage its connectors from a Settings panel next to Members, instead of the REPL or raw pull API calls. A lane still holding cards can't be removed, and the panel says how many it has; renaming a lane keeps its id, and so its GitHub label. Each connector shows its repo, whether it is running, its last reconcile and its last error; GitHub connectors are added by repo, changed and removed there, with their cards kept. The pull API gains a `:connectors` collection, and lane changes start a project's connectors again so new lane labels are created. Only repos in the GitHub App config's new `:repos` can be connected, and `:installation-id` is no longer accepted in a connector's config - [#57](https://github.com/flybot-sg/lasagna-pattern/issues/57).

- GitHub connector: a project's cards mirrored to a repo's issues through a GitHub App. Issues with the `kanban` label or a lane label become cards, and with `:import-open?` every open issue the repo's owner, members or collaborators opened; title, body, lane (a `lane:<lane>` label) and tags (the other labels) go both ways, and done closes the issue. Edits arrive by signed webhooks at `/hooks/github` and by reconciles that cost a 304 when nothing changed. Configured with `KANBAN_GITHUB_APP` - [#55](https://github.com/flybot-sg/lasagna-pattern/issues/55).

- Connector framework: a project's cards can be mirrored to an external tracker, imported from it, kept in step both ways, and reconciled after missed events or failures. The app stays the source of truth; no tracker ships yet - [#49](https://github.com/flybot-sg/lasagna-pattern/issues/49).

- Progress: a card's dialog shows its moves with who and when, and each project has a progress view with cards per lane over the last 14, 30 or 90 days, cards done in the last week, median lead time and cards in progress - [#47](https://github.com/flybot-sg/lasagna-pattern/issues/47).

- Project boards: lanes and cards that every member sees change live, edits that show at once and are kept while offline, and per-project viewer, editor and admin roles. Log in with Google, as on flybot-site - [#45](https://github.com/flybot-sg/lasagna-pattern/issues/45).

### Changed

- `GET /_schema` sends one Malli form, `[:map [:member ...]]`. It sent a map of role to schema - [#86](https://github.com/flybot-sg/lasagna-pattern/issues/86).
- The API and the UI use write keys. The API schema declares the writes of projects, members and connectors, so a write it refuses, such as deleting a project, never runs - [#70](https://github.com/flybot-sg/lasagna-pattern/issues/70).

### Fixed

- The pull API checked no pattern against its schema and trimmed no response, because the server did not load `sg.flybot.pullable.malli` - [#65](https://github.com/flybot-sg/lasagna-pattern/issues/65).
- Changing a project's lanes is no longer refused forever once an unarchived card sits in a lane removed earlier - [#57](https://github.com/flybot-sg/lasagna-pattern/issues/57).
- A change that could not be saved, e.g. because the database failed, is kept and sent again instead of being undone, and a board that cannot be read for a moment is kept instead of emptied - [#51](https://github.com/flybot-sg/lasagna-pattern/issues/51).
- A database failure while the board's source is read no longer stops updates and acks for everyone; boards and changes wait for it, the source is read again every 30 seconds until it can be, and the failure is logged as `::data-unavailable` - [#52](https://github.com/flybot-sg/lasagna-pattern/issues/52).

