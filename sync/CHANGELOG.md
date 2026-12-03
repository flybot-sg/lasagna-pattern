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
- `:view` subscriptions: a pure server registry (`registry`, `subscribe`, `notify`, `resync`, `unsubscribe`) that returns messages to send, and a pure client (`client`, `receive`, `view`, `stale`) with version checks.
