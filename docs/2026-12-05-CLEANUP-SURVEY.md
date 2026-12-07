# Cleanup survey: what the feature accretion review leaves out

**Status:** Survey and proposal, 2026-12-05, at `712d0ff`. Nothing here is done unless marked.
**Companion to:** [FEATURE-ACCRETION-REVIEW](2026-12-04-FEATURE-ACCRETION-REVIEW.md), which covers load cases, the
manufacturing manifest, profile evaluation, the `.scad` sidecar and shape constructors. This page lists
what that review does not: files and code that can go or merge without changing what CoScad does.

How it was made: a read-only sweep of the tree (cabal module lists against imports, `git ls-files`
against `.gitignore`, greps over the Sol scripts and docs). The counts marked *checked* were re-run by
hand; the rest are the sweep's and should be re-counted before acting.

## Safe now (no decision needed)

| # | What | Evidence | Size |
|---|---|---|---|
| 1 | Sol scripts that call Python helpers which no longer exist. They cannot run. `scripts/`: center-coupons, render-editor-icons, fea-reference, pipeline-lock, verify-prepared, shelf-bracket-workflow, prepare-projects, slice-mass; `models/`: bolted-glider-balanced (build, slice, provenance), print-in-place-globe (build, finalize, v2-threaded/build), orbit-tower-v2/slice. | `grep -lE 'python3\|\.py"'` over the `.sol` files finds 17 (*checked*); `git ls-files '*.py' '*.sh'` is empty (*checked*) | 15 scripts, about 1,090 lines, plus `ci-actions.lock.json` and the parts of `scripts/sol-workflows.md` that describe them. **Decided 2026-12-05:** keep them as unfinished ports and finish them; every script moves to Sol 0.18.0 (in progress). **2026-12-06:** all 101 `.sol` files pass `sol --check` on 0.18.0, none runs a Python helper, and CI pins 0.18.0. Still unported, each stopping with a message naming what is missing: the globe builds' mesh checks, slice preparation and toolpath checks; the balanced glider's verifier; `fea-reference`'s independent reference kernels; `prepare-projects`' project exporter; `verify-prepared`'s package reader. **Done 2026-12-06:** all six are ported and run, each checked against the outputs the Python versions left ([SOL-PORTS-FINISHED](2026-12-06-SOL-PORTS-FINISHED.md)). |
| 3 | `gearArgs`, `floatArgs`, `flightArgs` were the same function. **Done 2026-12-05:** one `reportArgs` in `app/Main.hs`, same usage messages, suite green. Still open: `mass` has its own overwrite guard where `instances` uses `protectInputs`. **Done 2026-12-06:** `mass -o` uses the report commands' shared output path and guard. | `Main.hs:165-178` | small |
| 4 | `Coscad.Stress.Tetra`, `Stress.Cad`, `Stress.Experiment` are exposed by the library but imported only by `test/Tier/Experiments.hs`. Move them to the test suite or an internal sublibrary. | cabal exposed-modules against imports | 712 lines. **Not done; the premise was wrong (checked 2026-12-05):** the sweep read `src/`, `app/` and `test/` only. The `coscad-experiments` executable (`experiments/Main.hs`) imports all three, and they import `Coscad.Stress.Linear`, which the library keeps hidden, so they stay where they are. |
| 5 | CI: a one-entry matrix with a redundant `if`; the apt + Haskell setup + cache block copied into three jobs; `no-openscad` repeats a full build that the `test` job could cover before it installs OpenSCAD. | `.github/workflows/ci.yml`, `release.yml` | one composite action, one fewer Linux build per push. **Done 2026-12-06:** `.github/actions/setup-haskell` (GHC, cabal and the cache, keys unchanged) replaces the block in `ci.yml` and `release.yml`. The `release.yml` changes are in the `build` job. The v1.6.0.0 ARM64 one-shot workflow was removed on 2026-12-07: it called the Python packager that is no longer in the tree. `ci.yml` has one Linux job with no matrix. It builds once, runs the full suite with no OpenSCAD installed (and checks that the skip is announced), then installs OpenSCAD + BOSL2 and runs only the oracle tiers through the new `coscad-test --oracle-only`. That mode fails when no OpenSCAD is found. Locally it ran 396 checks in 2 min 35 s. The cached build took 5 s, so the saving was a whole second suite run (about 8 min of runner time per push), not the build. Found on the way: Debian's OpenSCAD is 2021.01, so "native backend compared with OpenSCAD" (needs 2025.05) has always been skipped in CI; it runs locally. |
| 6 | Docs index: `docs/README.md` misses SOL-ONLY and RELEASE-JOURNEY (FEATURE-ACCRETION-REVIEW and this page were added 2026-12-05); `check-docs.sol` does not check the index. Living pages that still name deleted `.py`/`.sh` files: `vscode/README.md:57`, `scripts/sol-workflows.md:286`, `.gitignore:49`, `scripts/test-manual-layout.cjs:1`, `experiments/topological/README.md`. `deploy/README.md` lists cmake and pkg-config though the kernel is vendored. | greps | about 10 files. **Done 2026-12-05**, except that `check-docs.sol` still does not check the index, and `scripts/sol-workflows.md` goes with the scripts' port. **Done 2026-12-06:** `check-docs.sol` fails when a dated page is missing from the index; `sol-workflows.md` names only 0.18.0. |
| 7 | Sol helpers copied per file: `ps` (7 copies), JSON `field`/`number` getters (9 and 8), `query`/`command` process helpers (7 and 6), `env` (4), `save` (4). Homes: `models/lib/num.sol` and one shared json/process library. | `grep -nE '^(ps\|field\|number\|query\|command\|env\|save)( [a-z_]+)+ *='` | about 45 one-liners in 25 files **Done 2026-12-06:** `N.ps` in `models/lib/num.sol` and `realOf`, `real`, `field`, `query`, `command`, `env` in the new `models/lib/tools.sol`; the 30 files that had a copy keep a one-line alias. Copies that behaved differently stay (`belt-prop-drive`'s 4-place `ps`, the trimmed `query`s). Checked by re-running the affected scripts ([SOL-PORTS-FINISHED](2026-12-06-SOL-PORTS-FINISHED.md)). |
| 8 | `stdlib/validation-summary.json` and `stdlib/example-validation.json`: 2026-11-02 snapshots nothing reads. `coscad.cabal:110` indentation. | grep | 2 files. **Done 2026-12-05.** |

## Needs the owner's decision

- **The unrunnable Sol scripts (item 1).** They were added after the Sol-only cut on purpose (`934ba9b`), so
  they may be ports still to finish, and `README.md` advertises `scripts/slice-mass.sol`. Delete, or keep as
  unfinished work.
- **`data Backend = Native`** (`src/Coscad/Backend.hs:32`): a type with one value, passed through 15 modules
  and about 75 places. Its own comment says it is kept "so command-line and library signatures stay stable and
  a future backend has a place to go", and [BACKEND-REVIEW](2026-11-09-BACKEND-REVIEW.md) keeps optional OCCT
  open. Removing it reverses that choice; the `--backend=native` flag could stay either way.
  **Decided and done 2026-12-05:** no OCCT backend, the type is removed, the flag stays. See
  [MANIFOLD-ONLY](2026-12-05-MANIFOLD-ONLY.md).

- **Generated files that are tracked although `.gitignore` excludes them.** `git ls-files -ci --exclude-standard`
  lists 184 (*checked*): 71 STL, 61 3MF, 24 G-code, 21 JSON, 4 SCAD. The sweep puts them at about 392 MB of
  working tree. Some are the record of a physical print, so this is per folder: untrack, move to a release
  asset, or keep. History should not be rewritten either way.
  **Decided and done 2026-12-05:** generated files are not tracked; report files are. 161 files were
  untracked and left on disk (71 STL, 61 3MF, 24 G-code, 4 SCAD, one stress-report asset), and the 21
  JSON reports stay. The 4 SCAD are the ones `.gitignore` excludes; the `_next_` scenes under `models/`,
  which it deliberately keeps, are still tracked. History is not rewritten.
- **A fresh clone cannot pass the tweezers' analysis check.** `models/long-tweezers/v2/fea/spring.json` (19 MB)
  is tracked; `close.json`, `tip.json` and `side.json` are not (*checked*), though `v2/print.json` requires
  them. Step 1 of the review replaces those three with one `cases.json`; the same question applies to it:
  track a 20 MB report, or have the driver accept a small summary with the source hash.
- **One Sol version.** CI and `README.md` pin 0.17; `docs/2026-11-30-PRINT-DRIVER.md:85` says the print driver
  needs 0.15 because 0.17 cannot resolve `sol/lib/json`; four other pages say 0.13.1. 26 scripts import
  `sol/lib/json`; three already use `std/jsondoc`. Porting the 26 gives one version, but it changes the
  dispatch path, so it needs a re-slice comparison and should not ride along with anything else.
- **Slicer preset copies.** 105 per-model `presets/` folders; 101 of the `machine.json` copies are identical to
  the shared ones in `models/presets/`. PRINT-DRIVER keeps old jobs as records on purpose. A hash reference
  would keep the record without the copies.
- **Ten leftover `dispatch.sol` one-shots.** Nine refuse to send again (they have a `print-run.json`); eight
  point at packages that exist only on this machine. Fold each into its record, or leave as history.
- **The agent skill.** `~/.claude/skills/coscad/SKILL.md` lags `docs/SKILL.md` (no functions, `repeat`, `let`),
  and a `coscad:coscad` plugin still describes CoScad as compiling to OpenSCAD with BOSL2. Nothing syncs them.

## Suggested order

Items 6 and 8 first, and item 1 once decided: they only delete or correct, and they shrink what every later
change has to read. Then 3 to 5, each with the test suite as the gate. Item 7 after the Sol version question is settled, since
it touches the same imports.

## Done 2026-12-06, bed limits and the living print docs

The four shared machine presets already covered X1C, P1S, A1 and X2D. What was wrong was the text
that called 250 mm the height of an A1, an X1 and a P1, and the manufacturing page still telling
you to run `scripts/bambu-slice.py`. Published volumes, checked the same day: X1C, P1S and A1 are
256 × 256 × 256 mm; Studio's stock X1C and P1S profiles in this repo are 250 mm tall (a 6 mm Z-hop
buffer; the cutter is a separate 18 × 28 mm corner, applied from `bed_exclude_area` on 2026-12-06);
the A1 profile is 256;
the X2D main nozzle is 256 × 256 × 260 and the auxiliary/dual volume
is 235.5 × 256 × 256. The X2D profile says height 261 and its last bed corner is `"0x256 "` with a
trailing space. The driver trims the space and enforces the profile, including the two-nozzle overlap.
The default `plate` height stays 250. Details: [presets/README](../models/presets/README.md).

`test/diagnostics/README.md` no longer tells you to run the removed `probe-diagnostics.py`.

## Left for the owner

Not done here, on purpose:

- **Item 5, the duplicated CI setup.** Left undone by the bed-limit pass, because the
  `no-openscad` job was also the proof that the suite passes with the oracle switched off.
  **Done on main the same day:** one Linux job builds once, runs the full suite with the oracle
  off, then runs only the oracle tiers (`--oracle-only`).
- **Item 7, copied Sol one-liners.** Left undone by the bed-limit pass. The copies were not
  identical. **Done on main the same day:** they live once, in `models/lib/tools.sol` and
  `models/lib/num.sol`, along with the last six Sol ports
  ([SOL-PORTS-FINISHED](2026-12-06-SOL-PORTS-FINISHED.md)).
- **Per-model `presets/` and `machine.json` copies, and the ten `dispatch.sol` one-shots.** They are
  the record of jobs that were sliced or sent. PRINT-DRIVER keeps those folders. A hash reference
  would shrink them; deleting them would not.
- **Slicer logs and the large generated `.scad` beside printed models** (the v2 globe's expanded
  meshes, the water-tank evidence dumps, `long-tweezers/v2/fea/spring.json`). Notes in the model
  READMEs cite them. Untracking is the same decision as the 2026-12-05 generated-file pass, which
  already chose to keep report files.
- **Rewriting the X2D profile** from 261 mm down to the published 260, or stripping the trailing
  space in the export. The driver tolerates both. Changing the export can change a later slice.
- **Which nozzle a one-filament X2D job will use.** The driver keeps the whole bed for one filament.
  A job that actually prints on the auxiliary nozzle alone still has to stay at x ≥ 20.5 and within
  256 mm, and nothing checks that until the spool map is known.
