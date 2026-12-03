(ns sg.flybot.pullable.sync
  "Keep the result of a pattern up to date somewhere else as the underlying
   data changes.

   Built on `sg.flybot.pullable` and following its design: data in, data out,
   no I/O. Sync never changes the user's source data; the user owns mutations
   and storage and tells sync what changed.

   Each moving part is a protocol with a replaceable default:

   - `ViewDelta` — diff/patch/combine pattern results (default: full
     replacement; editscript in `sync.editscript`, optional dep)
   - `Replica`   — entity model and merge (default: per-attribute LWW + HLC;
     lazy data via fun-map in `sync.fun-map`, optional dep)
   - `History`   — deltas by version, catch-up
   - `Store`     — async client persistence (callbacks)

   See `lasagna-sync-design.md` in the repository for the design.")
