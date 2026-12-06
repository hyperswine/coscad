# Manifold is the only geometry backend

**Status:** Decision, 2026-12-05, by the owner. The code change described below is done in the same change
as this page.

## Decision

CoScad is no longer interested in an OCCT backend. The pinned Manifold kernel, fed by CoScad's own
tessellation, is the only geometry backend, for good. No second backend is planned, optional or otherwise,
and the code no longer keeps a place for one. Needs that were listed as reasons to try OCCT (fillets on edges
formed by booleans, STEP exchange) are not goals of CoScad. If one of them becomes a goal later, it needs a
new decision; it does not reopen the old proposal.

## What this supersedes

The older pages stay as they are. The docs are a chronological record. This page overrides the parts of them
that kept another backend open:

- [OCCT-BACKEND](2026-10-26-OCCT-BACKEND.md) (2026-10-26): the whole proposal for an opt-in OCCT backend,
  and its 2026-11-09 header note that "OCCT remains an optional future experiment". The proposal is closed.
  Its spike results remain as history.
- [BACKEND-REVIEW](2026-11-09-BACKEND-REVIEW.md) (2026-11-09): the recommendation to "consider OCCT as an
  optional capability", the two table rows that say "Prototype OCCT", and the section "Integration cost and
  acceptance". The rest of its recommendation stands: keep Manifold, fix demonstrated failures with
  regression cases, and improve tessellation controls and diagnostics first.
- [FEA-AND-BACKEND](2026-10-17-FEA-AND-BACKEND.md) (2026-10-17): "Stage 2: one backend interface", with
  selection by `--backend=` and `COSCAD_BACKEND`, and "Stage 5: lighter, or our own", which left a later
  kernel replacement open. There is no backend interface and no selection. Stages 1, 3 and 4 were carried out
  and stand.
- [FEA-BACKEND-EXPERIMENTS](2026-10-26-FEA-BACKEND-EXPERIMENTS.md) (2026-10-26): its wording about a
  "default backend switch" described the move from OpenSCAD to native. That move finished in 1.6.0.0
  ([OPENSCAD-RETIRED](2026-10-29-OPENSCAD-RETIRED.md)). No further switch is pending.
- [CLEANUP-SURVEY](2026-12-05-CLEANUP-SURVEY.md) (2026-12-05): the open question about `data Backend = Native`
  is answered here. The type is removed.

## What follows in code

- The `Backend` type (`data Backend = Native`) and `defaultBackend` are removed from
  `src/Coscad/Backend.hs`. Nothing passes a backend value any more.
- Functions that took the value lose the parameter: `renderShape`, `processStress`, `processNextLayout`.
- Pairs that became identical are merged under the shorter name. `renderPartWith` is now `renderPart`.
  `processCheckWithBackend` and `processCheckInBackend` are now `processCheckWith` and `processCheckIn`.
  `processPlanWithBackend` and `processPlanSummaryWithBackend` are now `processPlan` and `processPlanSummary`.
  `processSiteWithBackend` is now `processSite`. `processNextWithBackend` is now `processNextWith`.
- `backendName` is a constant, `"native"`. It is still written wherever it was written before.
- `parseBackend` keeps its messages and returns no value on success.

Behaviour is unchanged:

- `--backend=native` and the earlier spelling `--backend=native-experimental` are still accepted on `stl`,
  `next`, `site`, `plan`, `stress` and `check`, so old scripts keep working. The flag is checked and dropped.
- `--backend=openscad` is still an error, with the same message that names the retirement and the `.scad`
  export. An unknown name and a repeated flag are still errors, with the same messages.
- `coscad capabilities --json` prints the same `default_backend` and `backends` values (`native`).
  `coscad doctor` prints the same geometry line.
- The `geometry_backend` field in the `next` manifest and in stress reports still says `native`. The
  `geometry backend: native` line of `coscad check` is still printed.
- No geometry code changed.

## What is not changed

- OpenSCAD stays where [OPENSCAD-RETIRED](2026-10-29-OPENSCAD-RETIRED.md) left it. It is an optional test
  oracle (`test/Oracle`, skipped when OpenSCAD is not installed) and `.scad` is an export format. It is not a
  backend and cannot be selected.
- The kernel pin in `native-kernel.lock.json` and the vendored sources are untouched.
- The module name `Coscad.Backend` is kept. It holds the tessellation and the calls into the kernel.
