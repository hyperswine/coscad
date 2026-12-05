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
| 1 | Sol scripts that call Python helpers which no longer exist. They cannot run. `scripts/`: center-coupons, render-editor-icons, fea-reference, pipeline-lock, verify-prepared, shelf-bracket-workflow, prepare-projects, slice-mass; `models/`: bolted-glider-balanced (build, slice, provenance), print-in-place-globe (build, finalize, v2-threaded/build), orbit-tower-v2/slice. | `grep -lE 'python3\|\.py"'` over the `.sol` files finds 17 (*checked*); `git ls-files '*.py' '*.sh'` is empty (*checked*) | 15 scripts, about 1,090 lines, plus `ci-actions.lock.json` and the parts of `scripts/sol-workflows.md` that describe them |
| 3 | `gearArgs`, `floatArgs`, `flightArgs` were the same function. **Done 2026-12-05:** one `reportArgs` in `app/Main.hs`, same usage messages, suite green. Still open: `mass` has its own overwrite guard where `instances` uses `protectInputs`. | `Main.hs:165-178` | small |
| 4 | `Coscad.Stress.Tetra`, `Stress.Cad`, `Stress.Experiment` are exposed by the library but imported only by `test/Tier/Experiments.hs`. Move them to the test suite or an internal sublibrary. | cabal exposed-modules against imports | 712 lines |
| 5 | CI: a one-entry matrix with a redundant `if`; the apt + Haskell setup + cache block copied into three jobs; `no-openscad` repeats a full build that the `test` job could cover before it installs OpenSCAD. | `.github/workflows/ci.yml`, `release.yml` | one composite action, one fewer Linux build per push |
| 6 | Docs index: `docs/README.md` misses SOL-ONLY and RELEASE-JOURNEY (FEATURE-ACCRETION-REVIEW and this page were added 2026-12-05); `check-docs.sol` does not check the index. Living pages that still name deleted `.py`/`.sh` files: `vscode/README.md:57`, `scripts/sol-workflows.md:286`, `.gitignore:49`, `scripts/test-manual-layout.cjs:1`, `experiments/topological/README.md`. `deploy/README.md` lists cmake and pkg-config though the kernel is vendored. | greps | about 10 files |
| 7 | Sol helpers copied per file: `ps` (7 copies), JSON `field`/`number` getters (9 and 8), `query`/`command` process helpers (7 and 6), `env` (4), `save` (4). Homes: `models/lib/num.sol` and one shared json/process library. | `grep -nE '^(ps\|field\|number\|query\|command\|env\|save)( [a-z_]+)+ *='` | about 45 one-liners in 25 files |
| 8 | `stdlib/validation-summary.json` and `stdlib/example-validation.json`: 2026-11-02 snapshots nothing reads. `coscad.cabal:110` indentation. | grep | 2 files |

## Needs the owner's decision

- **The unrunnable Sol scripts (item 1).** They were added after the Sol-only cut on purpose (`934ba9b`), so
  they may be ports still to finish, and `README.md` advertises `scripts/slice-mass.sol`. Delete, or keep as
  unfinished work.
- **`data Backend = Native`** (`src/Coscad/Backend.hs:32`): a type with one value, passed through 15 modules
  and about 75 places. Its own comment says it is kept "so command-line and library signatures stay stable and
  a future backend has a place to go", and [BACKEND-REVIEW](2026-11-09-BACKEND-REVIEW.md) keeps optional OCCT
  open. Removing it reverses that choice; the `--backend=native` flag could stay either way.

- **Generated files that are tracked although `.gitignore` excludes them.** `git ls-files -ci --exclude-standard`
  lists 184 (*checked*): 71 STL, 61 3MF, 24 G-code, 21 JSON, 4 SCAD. The sweep puts them at about 392 MB of
  working tree. Some are the record of a physical print, so this is per folder: untrack, move to a release
  asset, or keep. History should not be rewritten either way.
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
