# The print tool is a separate program (2026-12-14)

`coscad` compiles models and analyses them. What happens to an STL afterwards (slicing, sending
it to a printer, keeping track of spools and outcomes) is a different job with different
dependencies: a slicer, printers on a network, access codes, a dashboard. Until today that job
lived here as `models/print.sol`. It is now its own tool, `cofab`, in its own repository, and it
treats `coscad` as any other program that writes an STL:

```
coscad stl bracket.coscad
cofab slice bracket.stl --printer x1c --material petg

coscad next frame.assemble
cofab slice frame_manifest.json --bed 2 --printer x2d --material petg
```

`cofab` is the owner's private tool; it is not published.

## What `cofab` uses of `coscad`

Only the command line, and all of it optional when the input is already an STL:

| | |
|---|---|
| `coscad stl` | for a job that names CoScad source instead of an STL |
| `coscad next`, `NAME_manifest.json` (`coscad.next/1`) | packed beds: `beds[].index`, `placements` (`instance`, `variant`, `x`, `y`, `w`, `d`, `rot_z`, `brim_mm`), `variants` (`id`, `mesh`, `source`, `footprint`), `bed.layout`, `assembly_only` |
| `coscad analyze printcheck` | a report on each sliced mesh; skipped when `coscad` is not installed |
| saved `coscad stress` reports | checked when a job lists them |

## Removed from this repository

- `models/print.sol`
- `models/lib/bambu.sol`, `bed.sol`, `filament.sol`, `sanity.sol`, their three self-checks, and the
  two printer certificate files
- `models/presets/` (Bambu Studio presets for the four printers)
- twelve older scripts that could not run without those libraries: the `dispatch.sol` of
  `ams-tricolor-test/a1`, `belt-prop-drive/a1-parts` and `p1s-base`, `sg90-rack/press-fit/x1c-r2`
  to `r4`, `tt-propeller-gearbox/m5/hand-crank/a1-stand` and `p1s`, `turbine-core/p1s`, and
  `twin-boat-trials/agvn/sail/x2d-light` (with its `build.sol`). Each sent one job that has been
  printed; git history keeps them.
- the two print self-checks from CI

`models/lib/num.sol`, `tools.sol`, `root.sol` and the model checks stay: model scripts use them.
`models/turbofan-pip/generate.sol` borrowed three helpers from `bambu.sol` and now has its own.

## What stays

- Every `print.json`. It is a job description, and `cofab` reads it as it is. New jobs are
  `cofab.json` (see `models/two-cylinder-engine`).
- The job folders and their records on disk, ignored by git as before.
- `scripts/slice-prepared.sol`, `slice-mass.sol` and the pinned slicing pipeline under
  `scripts/lib/`. They slice for mass evidence, not for printing.

## Reading older pages

Pages dated before today describe the driver where it was. For a command, read `cofab` for
`sol models/print.sol`. For a file, `models/lib/X.sol` is `lib/X.sol` there and `models/presets/`
is `presets/`. The filament ledger and the dashboard files moved out of `models/` into the
owner's own state folder.

- [PRINT-DRIVER](2026-11-30-PRINT-DRIVER.md), [ASSEMBLY-PRINT-JOBS](2026-12-06-ASSEMBLY-PRINT-JOBS.md),
  [PRINT-DETECT](2026-12-09-PRINT-DETECT.md), [PRINT-SANITY-MODEL](2026-12-09-PRINT-SANITY-MODEL.md),
  [PRINT-CHECKS](2026-12-10-PRINT-CHECKS.md), [COLOUR-TAGS](2026-11-28-COLOUR-TAGS.md)
