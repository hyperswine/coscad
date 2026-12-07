# Style and safety audit · 7 December 2026

Kind: catalogue only. No code was changed in the audit, and this pull request adds documentation only. It is the per-repo extract of a survey of the hyperswine fpr/Sol trees (ARI-53), measured against fprisc's own style docs.

Scanned from this repo's origin default branch at `9ba870792ed9` (`9ba870792ed976a1fa03a0ff93f11aa12f0f2409`), 6–7 December 2026, Australia/Sydney (AEDT, UTC+11).

**Later the same day.** `models/captive-spring-demo/check-spring.sol` and `models/captive-spring-demo/larger/check-spring.sol` are parameter lists for `models/lib/spring-check.sol`. The tables below still describe the two full copies this scan read.

## Summary

Coscad is a Sol-heavy models and tools tree (114 `.sol` files, no `.fpr`). The scan produced **172** findings, **124** of them duplicate helpers copied across model directories: `fmin` in 21 files, `fmax` in 17, `realOf` in 13. One file (`models/print-in-place-globe/toolpaths.sol`) still has a blanket `unsafe program.` header; 36 files carry explicit `: unsafe` signatures.

The tree barely uses the proof surface: **3** measures and **2** preconditions in the whole repo, and no file is on the effects profile. There are 5 functions of 60 lines or more and 5 hand-rolled counting loops. Pipelines are already common (304 `|>` lines).

| severity | findings |
|---|---|
| high | 32 |
| med | 122 |
| low | 18 |
| **total** | **172** |

| category | high | med | low | total |
|---|---|---|---|---|
| `unsafe-blanket` | 1 | 0 | 0 | 1 |
| `unsafe-sig` | 0 | 24 | 12 | 36 |
| `hand-loop` | 0 | 0 | 5 | 5 |
| `effects-coverage` | 0 | 0 | 1 | 1 |
| `duplicate-helper` | 31 | 93 | 0 | 124 |
| `long-function` | 0 | 5 | 0 | 5 |

Scanner totals for this repo (line or file counts, not finding rows):

| measure | count |
|---|---|
| `.sol` files | 114 |
| Explicit `: unsafe` signatures | 209 |
| `measure` lines | 3 |
| Precondition lines | 2 |
| `|>` pipeline lines | 304 |
| `error` calls | 356 |
| Bare HAL name lines | 8 |

## Style basis

The ideal style is taken from fprisc's own docs and from its best-written modules (`core/prelude.fpr`'s blessed list schemes, `std/list.fpr`'s measured range schemes). These pages live in [hyperswine/fprisc](https://github.com/hyperswine/fprisc):

| Source | Rule |
|---|---|
| [`docs/archive/2026-09-02-DESIGN_PATTERNS.md`](https://github.com/hyperswine/fprisc/blob/main/docs/archive/2026-09-02-DESIGN_PATTERNS.md) §5 | Recursion schemes and `\|>` wherever possible. Explicit recursion is the exception and should be justifiable on the spot. Prefer builtin composition; do not spam helpers. |
| DESIGN_PATTERNS §2–§4, §6 | Data-last argument order so values pipe; one config record with `Module.defaults`; MVU, with effects as data returned from `update`; `Str.*` over bare HAL names (D1, proposed); one spelling per operation (D2). |
| [`docs/2026-11-29-STYLE-SWEEP.md`](https://github.com/hyperswine/fprisc/blob/main/docs/2026-11-29-STYLE-SWEEP.md) | Receive loops belong on `Sys.loop`; two-arm Bool `case` becomes `if`; drop blanket `unsafe module.` headers; replace prelude aliases with std. |
| [`docs/2026-09-19-PROFILES.md`](https://github.com/hyperswine/fprisc/blob/main/docs/2026-09-19-PROFILES.md) | `unsafe base.` is the blanket marker; `profile base, effects.` turns on effects and coeffects; a file with no header is Base. |
| [`docs/2026-11-29-PRECONDITIONS-SWEEP.md`](https://github.com/hyperswine/fprisc/blob/main/docs/2026-11-29-PRECONDITIONS-SWEEP.md) | Turn argument-validation `Err` into preconditions; replace `unsafe` structural walks with `measure`. |
| [`docs/2026-12-02-SURFACE-ERGONOMICS-IMPACT-ANALYSIS.md`](https://github.com/hyperswine/fprisc/blob/main/docs/2026-12-02-SURFACE-ERGONOMICS-IMPACT-ANALYSIS.md) | Prefer measured `List.foldRange` / `mapRange` / `buildRange` (and the planned `Int.foldRange` / `Int.times`) over hand loops. |
| [`docs/2026-11-25-STDLIB-DEPRECATIONS.md`](https://github.com/hyperswine/fprisc/blob/main/docs/2026-11-25-STDLIB-DEPRECATIONS.md), `compiler/Infer/Builtins.hs:86` | Deprecated std module aliases were removed in v0.17.0. `intMax` / `intMin` are refused in new commits (Int is arbitrary-precision in v1.0). |

## Findings

Findings are grouped by category, then by severity. A category with 40 or fewer rows is shown in full; larger ones give the count and the highest-severity examples. Every count below was taken from the audit tables; nothing was invented.

### `unsafe-blanket` (1: 1 high)

A file-level `unsafe program/module/base/extbase` header marks every binding unsafe and hides real unsafety (STYLE-SWEEP, PROFILES).

Default suggested fix: Move to `profile base, effects.` and give only the genuinely unsafe functions explicit signatures

| file:line | severity | what's wrong | suggested fix | effort |
|---|---|---|---|---|
| `models/print-in-place-globe/toolpaths.sol:33` | high | Blanket `unsafe program.` marks every binding unsafe and hides real unsafety | Move to `profile base, effects.` and give only the genuinely unsafe functions explicit signatures | M |

### `unsafe-sig` (36: 24 med, 12 low)

Functions that carry an explicit `: unsafe` signature. Prefer a `measure` or precondition so the checker can prove the function, or a measured std scheme.

Default suggested fix: Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme

| file:line | severity | what's wrong | suggested fix | effort |
|---|---|---|---|---|
| `models/bolted-glider-balanced/build.sol:14` | med | 2 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/bolted-glider-balanced/design.sol:202` | med | 4 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/bolted-glider-balanced/structural/wing-gauges.sol:26` | med | 3 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/bolted-glider-balanced/verify.sol:103` | med | 3 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/bolted-glider-light/shell/slice-study.sol:6` | med | 1 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/bolted-glider-light/slice-study-common.sol:81` | med | 10 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/bolted-glider-light/slice-study.sol:5` | med | 1 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/bolted-glider-light/tube-reinforced/slice-study.sol:7` | med | 1 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/bolted-glider-light/tube/slice-study.sol:7` | med | 1 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/bolted-glider-light/tube/structural/compare.sol:55` | med | 25 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/captive-spring-demo/check-spring.sol:112` | med | 9 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/captive-spring-demo/larger/check-spring.sol:112` | med | 9 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/lib/mesh-check.sol:100` | med | 9 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/mk3-light-balanced/ribbed/prep-study.sol:3` | med | 1 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/pla-bow-launcher/search.sol:54` | med | 2 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/pla-bow-launcher/sim.sol:290` | med | 3 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/print-in-place-globe/build.sol:17` | med | 1 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/print-in-place-globe/prepare.sol:72` | med | 6 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/print-in-place-globe/pyjson.sol:41` | med | 3 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/print-in-place-globe/v2-threaded/build.sol:20` | med | 1 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/print-in-place-globe/verify.sol:49` | med | 4 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/print-in-place-globe/workflow.sol:8` | med | 2 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/spiral-launcher/study.sol:59` | med | 1 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `models/spring-launcher-study/study.sol:116` | med | 6 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/center-coupons.sol:19` | low | 2 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/fea-reference.sol:92` | low | 12 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/finish-manual.sol:39` | low | 6 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/lib/fea.sol:90` | low | 11 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/lib/package.sol:33` | low | 18 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/lib/pins.sol:52` | low | 8 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/lib/project3mf.sol:72` | low | 11 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/lib/stl.sol:116` | low | 3 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/pipeline-lock.sol:59` | low | 8 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/prepare-projects.sol:105` | low | 10 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/sol-only-check.sol:9` | low | 1 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |
| `scripts/verify-prepared.sol:46` | low | 4 function(s) carry explicit `: unsafe` signatures (first at this line) | Give each a `measure`/precondition so the checker proves it, or move it behind a measured std scheme | M |

### `hand-loop` (5: 5 low)

A hand-rolled counting loop (`i + 1` against a bound). Prefer measured `List.foldRange`/`mapRange` or the planned `Int.foldRange`.

Default suggested fix: Use `List.foldRange`/`mapRange` (measured) or the planned `Int.foldRange`

| file:line | severity | what's wrong | suggested fix | effort |
|---|---|---|---|---|
| `models/belt-prop-drive/build.sol:126` | low | `pinHole` is a hand-rolled counting loop (i + 1 against a bound) | Use `List.foldRange`/`mapRange` (measured) or the planned `Int.foldRange` | S |
| `models/bolted-glider-light/slice-study-common.sol:140` | low | `spanEnd` is a hand-rolled counting loop (i + 1 against a bound) | Use `List.foldRange`/`mapRange` (measured) or the planned `Int.foldRange` | S |
| `models/lib/mesh-check.sol:224` | low | `nameEnd` is a hand-rolled counting loop (i + 1 against a bound) | Use `List.foldRange`/`mapRange` (measured) or the planned `Int.foldRange` | S |
| `models/print-in-place-globe/toolpaths.sol:68` | low | `digitsEnd` is a hand-rolled counting loop (i + 1 against a bound) | Use `List.foldRange`/`mapRange` (measured) or the planned `Int.foldRange` | S |
| `scripts/lib/package.sol:114` | low | `digitsEnd` is a hand-rolled counting loop (i + 1 against a bound) | Use `List.foldRange`/`mapRange` (measured) or the planned `Int.foldRange` | S |

### `effects-coverage` (1: 1 low)

How many files opt into `profile base, effects.` and how many effect, coeffect or pure annotations exist.

Default suggested fix: Move libraries to the effects profile and annotate effects/coeffects, narrowest first

| file:line | severity | what's wrong | suggested fix | effort |
|---|---|---|---|---|
| (repo) | low | 0 of 0 .fpr files are on `profile base, effects.`; 0 effect/coeffect/pure annotations in total | Move libraries to the effects profile and annotate effects/coeffects, narrowest first | L |

### `duplicate-helper` (124: 31 high, 93 med)

The same top-level name is defined in three or more non-test files. Some hits are sibling modules that share an API name (`open`, `stop`); treat the raw count as an upper bound.

Default suggested fix: Keep one definition in a shared module (or use the std/prelude one) and import it

This category is too large for a full table here. Showing 30 examples (20 of 31 high, 10 of 93 med). 94 further sites are counted in the summary table.

| file:line | severity | what's wrong | suggested fix | effort |
|---|---|---|---|---|
| `models/belt-prop-drive/build.sol` | high | `base` is defined in 8 files: models/belt-prop-drive/build.sol, models/captive-spring-demo/build.sol, models/captive-spring-demo/larger/build.sol, models/captive-spring-demo/three-bed/build.sol, models/sg90-rack/build.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/belt-prop-drive/build.sol` | high | `output` is defined in 7 files: models/belt-prop-drive/build.sol, models/bolted-glider-balanced/provenance.sol, models/bolted-glider-light/slice-study-common.sol, scripts/build-manual.sol, scripts/lib/pins.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/belt-prop-drive/build.sol` | high | `pitch` is defined in 7 files: models/belt-prop-drive/build.sol, models/captive-spring-demo/build.sol, models/captive-spring-demo/larger/build.sol, models/print-in-place-globe/v2-threaded/generate.sol, models/sg90-rack/build.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/belt-prop-drive/build.sol` | high | `poly` is defined in 11 files: models/belt-prop-drive/build.sol, models/bolted-glider-balanced/design.sol, models/captive-spring-demo/three-bed/build.sol, models/long-tweezers/design.sol, models/long-tweezers/v2/design.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/assembly.sol` | high | `num` is defined in 8 files: models/bolted-glider-balanced/assembly.sol, models/lib/bambu.sol, models/lib/glider-flight.sol, models/mk3-light-balanced/ribbed/flight.sol, models/pla-bow-launcher/glider.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/assembly.sol` | high | `parts` is defined in 7 files: models/bolted-glider-balanced/assembly.sol, models/orbit-tower-v2/slice.sol, models/pla-bow-launcher/build.sol, models/print-in-place-globe/build.sol, models/print-in-place-globe/finalize.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/assembly.sol` | high | `real` is defined in 12 files: models/bolted-glider-balanced/assembly.sol, models/bolted-glider-balanced/verify.sol, models/lib/bambu.sol, models/lib/tools.sol, models/print-in-place-globe/finalize.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/design.sol` | high | `fmax` is defined in 17 files: models/bolted-glider-balanced/design.sol, models/bolted-glider-balanced/verify.sol, models/bolted-glider-light/slice-study-common.sol, models/bolted-glider-light/supported/check-bridges.sol, models/bolted-glider-light/tube/structural/compare.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/design.sol` | high | `fmin` is defined in 21 files: models/bolted-glider-balanced/design.sol, models/bolted-glider-balanced/verify.sol, models/bolted-glider-light/slice-study-common.sol, models/bolted-glider-light/tube/structural/compare.sol, models/bolted-glider-light/wing-sections.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/design.sol` | high | `section` is defined in 6 files: models/bolted-glider-balanced/design.sol, models/bolted-glider-light/wing-sections.sol, models/sg90-lift/build.sol, models/sg90-lift/twin/build.sol, models/twin-boat-trials/design.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/design.sol` | high | `stations` is defined in 6 files: models/bolted-glider-balanced/design.sol, models/bolted-glider-light/tube/structural/compare.sol, models/bolted-glider-light/wing-sections.sol, models/long-tweezers/analysis.sol, models/long-tweezers/v2/analysis.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/provenance.sol` | high | `publish` is defined in 6 files: models/bolted-glider-balanced/provenance.sol, models/print-in-place-globe/finalize.sol, models/twin-boat-trials/design.sol, scripts/build-manual.sol, scripts/lib/package.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/structural/wing-gauges.sol` | high | `field` is defined in 14 files: models/bolted-glider-balanced/structural/wing-gauges.sol, models/bolted-glider-light/supported/check-bridges.sol, models/lib/bed.sol, models/lib/tools.sol, models/pla-bow-launcher/search.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/structural/wing-gauges.sol` | high | `number` is defined in 10 files: models/bolted-glider-balanced/structural/wing-gauges.sol, models/bolted-glider-light/supported/check-bridges.sol, models/bolted-glider-light/wing-sections.sol, models/bolted-glider-retrim/flight-screen.sol, models/print-in-place-globe/toolpaths.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/structural/wing-gauges.sol` | high | `realOf` is defined in 13 files: models/bolted-glider-balanced/structural/wing-gauges.sol, models/bolted-glider-light/slice-study-common.sol, models/bolted-glider-light/tube/structural/compare.sol, models/bolted-glider-retrim/flight-screen.sol, models/lib/bambu.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-light/slice-study-common.sol` | high | `fields` is defined in 7 files: models/bolted-glider-light/slice-study-common.sol, models/bolted-glider-light/tube/structural/compare.sol, models/lib/glider-flight.sol, models/print-in-place-globe/pyjson.sol, scripts/lib/package.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-light/tube/structural/compare.sol` | high | `bounds` is defined in 6 files: models/bolted-glider-light/tube/structural/compare.sol, models/lib/glider-flight.sol, models/print.sol, scripts/assembly-region-preview.sol, scripts/lib/stl.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-light/tube/structural/compare.sol` | high | `env` is defined in 6 files: models/bolted-glider-light/tube/structural/compare.sol, models/lib/tools.sol, models/print-in-place-globe/workflow.sol, scripts/pipeline-lock.sol, scripts/shelf-bracket-workflow.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-light/wing-sections.sol` | high | `report` is defined in 8 files: models/bolted-glider-light/wing-sections.sol, models/lib/glider-flight.sol, models/long-tweezers/analysis.sol, models/long-tweezers/v2/analysis.sol, models/pla-bow-launcher/sim.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/captive-spring-demo/build.sol` | high | `alpha` is defined in 7 files: models/captive-spring-demo/build.sol, models/captive-spring-demo/larger/build.sol, models/captive-spring-demo/three-bed/build.sol, models/sg90-rack/build.sol, models/sg90-rack/press-fit/build.sol … | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/belt-prop-drive/build.sol` | med | `drive` is defined in 4 files: models/belt-prop-drive/build.sol, models/captive-spring-demo/build.sol, models/captive-spring-demo/larger/build.sol, models/captive-spring-demo/three-bed/build.sol | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/belt-prop-drive/build.sol` | med | `gap` is defined in 3 files: models/belt-prop-drive/build.sol, models/pla-bow-launcher/build.sol, models/twin-boat-trials/agvn/sail/x2d-light/letters.sol | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/belt-prop-drive/build.sol` | med | `slot` is defined in 5 files: models/belt-prop-drive/build.sol, models/captive-spring-demo/build.sol, models/captive-spring-demo/larger/build.sol, models/long-tweezers/design.sol, models/long-tweezers/v2/design.sol | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/belt-prop-drive/build.sol` | med | `twoPi` is defined in 3 files: models/belt-prop-drive/build.sol, models/print-in-place-globe/toolpaths.sol, scripts/lib/mass.sol | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/belt-prop-drive/build.sol` | med | `windows` is defined in 4 files: models/belt-prop-drive/build.sol, models/long-tweezers/design.sol, models/long-tweezers/v2/design.sol, models/spiral-launcher/build.sol | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/belt-prop-drive/build.sol` | med | `wrap` is defined in 3 files: models/belt-prop-drive/build.sol, models/lib/glider-flight.sol, models/print-in-place-globe/pyjson.sol | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/assembly.sol` | med | `identity` is defined in 3 files: models/bolted-glider-balanced/assembly.sol, models/lib/bambu.sol, models/print-in-place-globe/prepare.sol | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/assembly.sol` | med | `load` is defined in 5 files: models/bolted-glider-balanced/assembly.sol, models/lib/filament.sol, models/lib/mesh-check.sol, models/print-in-place-globe/finalize.sol, scripts/lib/stl.sol | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/assembly.sol` | med | `neg` is defined in 5 files: models/bolted-glider-balanced/assembly.sol, models/pla-bow-launcher/build.sol, models/pla-bow-launcher/glider.sol, models/spiral-launcher/build.sol, scripts/lib/project3mf.sol | Keep one definition in a shared module (or use the std/prelude one) and import it | M |
| `models/bolted-glider-balanced/assembly.sol` | med | `radians` is defined in 3 files: models/bolted-glider-balanced/assembly.sol, models/lib/num.sol, scripts/prepare-projects.sol | Keep one definition in a shared module (or use the std/prelude one) and import it | M |

### `long-function` (5: 5 med)

A function whose definition spans 60 lines or more.

Default suggested fix: Split into named steps / a `|>` pipeline of smaller functions

| file:line | severity | what's wrong | suggested fix | effort |
|---|---|---|---|---|
| `models/bolted-glider-balanced/verify.sol:223` | med | `verify` spans 93 lines | Split into named steps / a `\|>` pipeline of smaller functions | M |
| `models/bolted-glider-light/slice-study-common.sol:231` | med | `slicePart` spans 61 lines | Split into named steps / a `\|>` pipeline of smaller functions | M |
| `models/print-in-place-globe/generate.sol:18` | med | `triangles` spans 103 lines | Split into named steps / a `\|>` pipeline of smaller functions | M |
| `models/print.sol:428` | med | `sliceJob` spans 61 lines | Split into named steps / a `\|>` pipeline of smaller functions | M |
| `scripts/lib/fea.sol:407` | med | `solveFaces` spans 82 lines | Split into named steps / a `\|>` pipeline of smaller functions | M |

## Cross-repo items that affect this repo

- No other scanned repo shares these model-local helpers (`fmin`, `fmax`, `realOf`). The duplication is inside this tree.
- The style basis and the deprecation rules are fprisc's; this repo has no deprecated std imports in the scan.
- This repo's `scripts/check-docs.sol` requires every dated `docs/20*.md` page to be linked from `docs/README.md` (this page is listed there).

## Suggested pre-v1 fix order

This is a suggested order only. Nothing in this pull request implements it.

1. **Replace the one blanket header (M).** `models/print-in-place-globe/toolpaths.sol:33`.
2. **Consolidate numeric helpers (M).** Lift `fmin` / `fmax` / `realOf` (and the rest of the 124-name upper bound) into `models/lib` and import them.
3. **Measures on remaining `: unsafe` functions (M).** 36 files carry explicit unsafe signatures; the tree has only 3 measures today.
4. **Split long functions and counting loops (S–M).** 5 functions of 60+ lines; 5 hand-rolled loops such as `pinHole`.

## What was not checked

This catalogue is a mechanical scan plus a sampled fpr 0.18.0 (`84102710`) `--editor-json` pass, and a read of the sites that scan highlighted. It is not a proof, and it is not a runtime test.

**Out of scope for every repo in the survey**

- Mac-only code paths and macOS launchers.
- Native, QEMU and hardware runtime behaviour.
- The Playground archive (652 files, counted only, not catalogued).
- Haskell sources (the fprisc compiler, neomusic, NeoProlog, simple-risc) and other non-fpr/Sol languages.
- Docs snapshots and generated store blobs under `.fpr/`.

**Limits of the scan itself**

- `duplicate-helper` counts any name defined in three or more non-test files, so sibling modules that share an API name (`open`, `stop`, `build`) inflate the total. Treat it as an upper bound.
- List-walk and counting-loop checks match code patterns (a self-recursive definition with `Nil`/`::`, or `+ 1` against a bound). They do not understand when a function is the scheme layer itself (prelude primitives are marked as such where they appeared).
- Dead-code sampling looked only at qos `programs/mods` + `std/` and terra-ii `src/`. A name used from another repo would show up as unreferenced here.
- Compiler type errors from the audit harness were discarded as unreliable (`fpr --stdcheck` still passes those std modules). Only SafetyError results from a root check of fprisc `std/` are reported, and only 53 of 86 std modules returned results in that pass.

- Native geometry kernel behaviour and OpenSCAD oracle tests were not re-run. This pass is a source catalogue only.

---

Effort key used in the tables: **S** = minutes to an hour, **M** = a focused session, **L** = a multi-PR change. Severity is scaled by file role (library and app code higher; tests, benches and examples lower).
