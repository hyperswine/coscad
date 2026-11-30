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
- `slice` does not look at the stress report, and `coscad check` is not run first.
