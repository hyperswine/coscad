# Shared slicer presets

One set of Bambu Studio presets per printer, read by [../print.sol](../print.sol):

```
<printer>/machine.json          the printer
<printer>/process.json          0.20 mm Standard; a model lays its own settings over this
<printer>/filament/<name>.json  print.json names it: "preset": "pla"
```

A model does not copy these. Its `print.json` lists only the process settings it changes, so a new
nozzle, firmware or slicer version is one edit here. To add a filament, export its preset from
Bambu Studio into `<printer>/filament/`.

## Bed size

Checked against Bambu's published volumes on 2026-12-06. `models/print.sol` enforces the **profile**
column, because that is what Bambu Studio slices against. `coscad next`'s default plate height stays
250 mm, so an assembly that does not name a printer still fits a stock X1C or P1S. Set the fourth
`plate` argument for an A1 (`plate 256 256 6 256`) or an X2D main nozzle (`plate 256 256 6 260`).

| printer | published build volume | this profile |
|---|---|---|
| x1c | 256 × 256 × 256 mm | area 256 × 256, height **250**. Studio keeps 6 mm for Z hop. The filament cutter is a separate front-left exclusion, 18 × 28 mm, in `bed_exclude_area`. |
| p1s | 256 × 256 × 256 mm | same 256 × 256 × 250, and the same 18 × 28 mm corner |
| a1 | 256 × 256 × 256 mm | area 256 × 256, height **256** |
| x2d | main nozzle 256 × 256 × 260 mm; auxiliary nozzle, and both together, 235.5 × 256 × 256 mm | area 256 × 256, height **261**; per-nozzle areas are the full bed and x from **20.5** (256 − 20.5 = 235.5), heights 261 and 256 |

Sources: the X1 Carbon tech specs, the P1S quick-start guide, [the A1 tech specs](https://bambulab.com/en/a1/tech-specs),
[the X2D tech specs](https://bambulab.com/en/x2d/specs) and the X2D FAQ, and Bambu's note on
[why Studio's X1/P1 volume is under 256 mm](https://wiki.bambulab.com/en/knowledge-sharing/print-volume-limitations).
There is no A1 mini preset; that machine is 180 mm and is not one of the four.

The X2D profile is 1 mm taller than the published 260 mm main-nozzle volume, and its last
`printable_area` corner is the string `0x256 ` with a trailing space. The driver trims that space.
It does not rewrite the export: a plate line for the X2D should still say 260, not 261. A
two-filament X2D job is held to the overlap (x ≥ 20.5, height 256). A one-filament job keeps the
whole 256 × 256 bed, because the driver does not yet know which nozzle the spool will load on.
`print.sol` reads `bed_exclude_area` from the machine preset after the job's own machine
settings are laid over it. On the X1C and P1S that field is one rectangle, (0, 0) to (18, 28) mm:
18 mm in X and 28 mm in Y, the front-left corner. Bambu's wiki calls this the 18 × 28 mm lost
volume where the filament-cutter stopper sits, and Bambu Studio refuses a part whose outline
meets it. A part that only shares the rectangle's edge is allowed; one that enters it is refused,
as is a prime tower whose square does. The A1 and X2D profiles leave the field empty. Bambu's note
limits the stopper to the X1 and P1 series (the A1's cutter sits outside the bed), and the X2D
profile has no excluded area, so none is added for them. Clearing `bed_exclude_area` in a job's
`machine` settings is the opt-out, the same one Studio documents for using the full volume.

Where they came from (2026-11-30):

| printer | machine, process | `filament/pla.json` |
|---|---|---|
| x1c, a1, x2d | the long tweezers' presets (2026-11-28) | Bambu PLA Basic (x1c, a1), SUNLU PLA+ 2.0 Black (x2d) |
| p1s | machine: the copy 35 earlier jobs share; process: the x1c one, which Bambu Studio also uses for the P1S | Bambu PLA Basic @BBL P1S |

These are exports, not stock profiles. The x1c and p1s process has `brim_type` `no_brim`, and the x2d
process has `enable_support` on: a model that cares about either should say so in its `print.json`.

Older model folders keep their own `presets/` copies as the record of what was printed.

2026-12-01: `x1c/filament/petg.json` is Bambu PETG HF @BBL X1C, copied from the beach outrigger's
`x1c-petg` job (a system preset, 245 C). It is HF, not Basic: export the Basic preset over it if that
is the spool in use.

`p1s/filament/petg.json` (2026-12-01) is Bambu PETG Basic (GFG00, 255 C, 15 mm3/s): the Bambu Studio
system profile `Bambu PETG Basic @BBL X1C`, which lists the P1S, with its inherited values resolved
and laid over the flattened P1S PETG HF preset from the beach outrigger so every key is present.
It is not an export from Bambu Studio.

`x2d/filament/tpu-ams.json` (2026-12-07) is Bambu TPU for AMS (GFU02, 230 C, 18 mm3/s): the Bambu Studio
system profile `Bambu TPU for AMS @BBL X2D 0.4 nozzle` with its inherited values resolved, laid over
`x2d/filament/petg.json` so every key is present. It is not an export from Bambu Studio.

2026-12-09: `x1c/filament/petg.json` is now **Bambu PETG Basic** (GFG00, 255 C, first layer 245 C,
15 mm3/s): the Bambu Studio system profile `Bambu PETG Basic @BBL X1C` with its inherited values
resolved, laid over the old file so every key is present. Not an export from Bambu Studio. The old
HF preset is kept as `x1c/filament/petg-hf.json` (preset name `petg-hf`). Two jobs were printed in
Basic filament with the HF preset before this: the AGVN sail boat and the lift's `tall-rest-petg`.
`p1s/filament/petg.json` was checked the same day against the resolved system profile: no values differ.

`a1/filament/sunlu-pla-plus.json` (2026-12-12) is SUNLU PLA+ 2.0 (GFSNL04, 220 C, flow 1.0, 22 mm3/s): the Bambu
Studio profile `SUNLU PLA+ 2.0 @BBL A1` laid over `pla.json`. Its filament id matches that spool, so `send`
needs no `--accept-other-preset`. First used for `models/gt2-screw-lift/tall-bracket-open`.

`p1s/filament/tpu.json` (2026-12-12) is Generic TPU (GFU99, 240 C, bed 35 C, 3.2 mm3/s): the Bambu
Studio system profile `Generic TPU`, which lists the P1S, with its inherited values resolved, laid
over `p1s/filament/petg.json` so every key is present. It is not an export from Bambu Studio. First
used for `models/tpu-tyre`. The spool was SUNLU TPU 95A black;
Bambu Studio has no SUNLU TPU profile (its SUNLU folder holds PLA and PETG kinds only), so the
printer's spool is set to Generic TPU (GFU99) for it.
