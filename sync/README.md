# sync

Part of the [Lasagna Pattern](https://github.com/flybot-sg/lasagna-pattern) toolbox.

Keeps the result of a pattern up to date somewhere else as the underlying data changes: subscriptions, view deltas and optional CRDT replicas, built on `pattern`. Pure data, no I/O, CLJ and CLJS (no ClojureCLR). Sync never changes your source data; you own mutations and storage and tell sync what changed.

> **Status:** under design, not yet released. See [lasagna-sync-design.md](./lasagna-sync-design.md).

## Installation

Not yet published. The planned coordinates are `sg.flybot/lasagna-sync`.

Optional dependencies, each enabled by requiring its namespace:

| Dependency | Namespace | Enables |
|---|---|---|
| `juji/editscript` | `sg.flybot.pullable.sync.editscript` | Minimal edit-script view deltas instead of full replacement |
| `io.github.robertluo/fun-map` | `sg.flybot.pullable.sync.fun-map` | Lazy replica data for patterns |
