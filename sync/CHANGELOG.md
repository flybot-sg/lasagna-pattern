# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- `run`: run a pattern and get its variable bindings as plain data, with errors as data.
- `ViewDelta` protocol with `diff`, `patch` and `combine`; `replace-delta` is the dependency-free default.
- `sg.flybot.pullable.sync.editscript`: edit-script view deltas, enabled by adding the optional `juji/editscript` dependency.
- Patterns are sandboxed by default with `sg.flybot.pullable.sandbox`, as in `remote`.
- `reads` and `affected?`: a pattern's read-set, worked out from the pattern alone, and whether changed paths can affect it. `notify` takes `:changes` and re-runs only the affected subscriptions.
- `Replica` protocol, with `sg.flybot.pullable.sync.lww/replica` as the default: last-writer-wins per leaf, ordered by a hybrid logical clock (`sg.flybot.pullable.sync.hlc`).
- `handle`: apply a client message (`:subscribe`, `:unsubscribe`, `:resync`) to the registry.
- `sg.flybot.pullable.sync.connection`: async client for `:view` subscriptions with single callbacks and listeners; resyncs automatically when a push does not apply.
- `:view` subscriptions: a pure server registry (`registry`, `subscribe`, `notify`, `resync`, `unsubscribe`) that returns messages to send, and a pure client (`client`, `receive`, `view`, `stale`) with version checks.
