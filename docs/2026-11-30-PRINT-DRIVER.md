# One print driver and shared presets

2026-11-30. Follows [2026-11-28-COLOUR-TAGS](2026-11-28-COLOUR-TAGS.md), which moved slicing and dispatch into
[models/lib/bambu.sol](../models/lib/bambu.sol) but left each model with its own `build.sol`, `dispatch.sol`
and a copy of the slicer presets.

## What was wrong

- A model that slices through `bambu.sol` carried about 80 lines of script that differed from the next
  model's in a folder name and a list of process settings.
- `models/` holds 107 `presets/` folders, each a copy of the machine, process and filament presets.
  The copies drift: 9 distinct machine files for 4 printers.
- The long tweezers' script accepted `--printer p1s` but had no P1S presets.
- The bed centre (128, 128) and the path of the `coscad` binary were written into each script.
- `dispatch.sol` took the spool colour again on its command line, and nothing tied the package to the
  model source it was sliced from.

## Now

Both long tweezers (v1 and v2) use it; their `build.sol`, `dispatch.sol`, `parts.json` and preset copies are removed.

**One driver**, [models/print.sol](../models/print.sol), for any model folder that has a `print.json`:

```
sol models/print.sol slice long-tweezers --printer x1c
sol models/print.sol slice long-tweezers --printer x2d --colour "#000000" --cooldown
sol models/print.sol send  long-tweezers --printer x2d --dry-run
sol models/print.sol send  long-tweezers --printer x2d --confirm-bed-clear --note "owner confirmed ..."
```

**`print.json`** is the old `parts.json` plus what the script used to hold
([models/long-tweezers/print.json](../models/long-tweezers/print.json)):

```json
{"name": "long-tweezers", "model": "print.coscad",
 "filaments": [{"key": "pla", "material": "PLA", "colour": "", "idx": "", "preset": "pla"}],
 "parts": [{"name": "main", "filament": "pla"}],
 "supports": "pla",
 "process": {"wall_loops": "8", "sparse_infill_density": "100%", "brim_type": "no_brim"},
 "printers": {"x2d": {"bed": "textured_plate"}}}
```

The head of `print.sol` lists every field and option. Optional ones: `position` (plate position of the
model origin; the default centres the footprint), `bed`, `options` (extra start-command fields), a
per-printer `process`, and a part's `main` expression.

**Shared presets** live in [models/presets/](../models/presets/README.md), one folder per printer. Process
settings are layered: shared preset, then `print.json` `process`, then the printer's own `process`, then
`--set KEY=VALUE` from the command line.

**From the presets and the model, not the script:**
- The bed size comes from the machine preset's `printable_area`. A footprint larger than the bed is refused.
- `coscad` is `$COSCAD`, else the newest binary built in the checkout, else the one on `PATH`. The slice
  prints which one and its version.
- With two or more parts, each part is the model with `main` replaced, and all parts share one plate
  position. With two or more filaments, `supports` sets the support filament.

**`job.json`.** `slice` writes `<job>/job.json`: printer, filaments with the chosen colour, bed type, the
settings laid over the preset, the `coscad` version, and the SHA-256 of `print.json` and the model. `send`
takes everything from it, so the colour is given once, and refuses when either source file has changed
since the slice. `slice` refuses a job folder that holds `print-run.json`: that folder is the record of a
print, and a new slice goes to `--job NAME`.

Printer identity, spool matching, upload, start and the once-only `print-run.json` are unchanged in
`bambu.sol`.

## Checked

| check | result |
|---|---|
| long tweezers, x1c and a1: old `build.sol` against `print.sol slice` | G-code files identical |
| long tweezers, x2d, black, cool-down: against the package printed on 2026-11-28 | G-code files identical |
| long tweezers, p1s (no presets before) | slices: 1.76 h |
| long tweezers v2, x2d, black: against the package printed on 2026-11-29 | G-code files identical |
| AGVN sailboat, two parts, two filaments, `--filament-map "1 2"`, in a scratch copy | slices: both parts at one position, filament map `1,2`, support filament 1 |
| `send --dry-run` on the x1c | spools and package match; nothing sent |
| `send` after `print.json` changed; `send` with no slice; `slice` into a printed job folder | each refused with the reason |

No print was started.

## Not done

- **Earlier jobs** keep their folders, scripts and presets as the record of what was printed. Only the
  AGVN sailboat among them slices through `bambu.sol`; its `build.sol` still works.
- **Sol version.** `print.sol` and `bambu.sol` run on Sol 0.15 (`~/.fpr/0.15.0/bin/sol`). Sol 0.17 does
  not resolve `use "sol/lib/json"`.
- Bounds are still read from the text `coscad stl` prints. Printer addresses, serials and the Bambu
  Studio path are still in `bambu.sol`.
- `coscad check` is not run before a slice.

## The stress analysis is tied to the slice (2026-11-30)

Before this, the link between `coscad stress` and the print was a comment: the tweezers' process was
written to be solid because the solver models a solid part, and nothing checked either side.

`print.json` can now list the reports the design rests on:

```json
"analysis": {"reports": [{"source": "fea.coscad", "report": "fea/cases.json"}]}
```

`slice` then refuses unless, for every report:

| check | how |
|---|---|
| the report exists | else it names the `coscad stress` command to run |
| it was made from the source as it is now | the report's `artifacts.source.sha256` against the file |
| it meets its requested safety factor, in every load case | `safety.pass`; the refusal gives the lowest factor and the failing cases |
| it analysed the material being printed | `material.name` against the job's filaments, or the entry's `"filament"` |
| the print is solid | the layered process has `sparse_infill_density` `100%`, including after `--set` |

The last check is there because the solver models a homogeneous solid. `"solid": false` in `analysis`
drops it, for a model whose conclusions do not rest on a solid interior. `--skip-analysis` slices
without any of the checks.

`job.json` gains `analysis`: each report's source hash, material, requested and lowest safety factor, or
why nothing was checked. The analysed sources join `sources`, so `send` refuses when one of them changes
after the slice.

Both long tweezers declare their reports. v2's `close`, `tip` and `side` reports were not on disk and
were regenerated (97 to 123 s each with `--full`).

### Checked

| case, on a scratch 60 x 10 x 4 beam unless named | result |
|---|---|
| no report; source edited after the report; load raised until it fails; report in PETG | each refused with the reason |
| `--set sparse_infill_density=15%` | refused; with `--skip-analysis` it slices and `job.json` records the skip |
| passing report, 100% infill | slices; `job.json` holds the report record |
| analysed source edited after the slice, then `send --dry-run` | refused |
| long tweezers v1 (x1c) and v2 (x2d, against the printed package) | pass the check; v2 G-code identical |

### What it does not show

- **Loads are the model's own.** Both tweezers analyse unit loads and combine them into operating points
  in `analysis.sol`. The check sees that the unit-load reports pass, not the operating points.
- **The analysed shape is not compared with the printed one.** For the tweezers both come from
  `design.sol`; nothing checks that `design.sol` was rerun for both.
- Only the infill density is checked. Wall count, line direction and layer bonding are not.
- Reports are large and not committed (v2's `spring.json` is, from before), so a fresh clone must run
  the analysis before it can slice.

## The bed limit is the profile (2026-12-06)

`slice` already refused a footprint wider or deeper than `printable_area`. It now also refuses a part
taller than `printable_height`, and a two-filament job on a printer with per-nozzle areas (the X2D)
that leaves the overlap of those areas. One filament still uses the whole bed. The numbers, and how
they differ from the published volumes, are in [models/presets/README.md](../models/presets/README.md).
`models/lib/bed-check.sol` checks the four shared presets. No slice was re-run for this.

The X1C and P1S profiles also list `bed_exclude_area` as the rectangle (0, 0)–(18, 28) mm, the
front-left filament-cutter corner from Bambu's print-volume note. `slice` refuses a part or prime
tower that enters it. The A1 and X2D profiles leave the field empty, and no corner is invented for
them. A job that sets `"machine": {"bed_exclude_area": []}` keeps the whole bed.
