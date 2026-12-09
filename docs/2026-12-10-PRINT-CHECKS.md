# Print checks, first step (2026-12-10)

The first step of the [sanity model proposal](2026-12-09-PRINT-SANITY-MODEL.md): the two checks that
need only the G-code, and a place to write down how a print turned out. The geometry checks
(holding on to the bed, starting on almost nothing, overhangs) followed the same day: [PRINT-GEOMETRY-CHECK](2026-12-10-PRINT-GEOMETRY-CHECK.md).

## What was added

**The preset must be the spool's (check 1). `send` refuses.** The package's G-code names the filament
each preset is for (`filament_ids`, such as GFG02 for PETG HF). The printer reports the id of each
loaded spool. `print.sol send`, and its `--dry-run`, now stop when they differ:

    wrong preset for the spool: petg was sliced with the preset for GFG02, and the spool on
    external spool (255) is GFG00. Slice again with the spool's preset, or pass
    --accept-other-preset when the owner chooses to print with this one

`--accept-other-preset` sends anyway and writes the mismatch into `print-run.json`. A spool that
reports no id is not compared. Code: `presetMismatches` and `dispatchWith` in `models/lib/bambu.sol`.

**Layers too short to cool (check 4). `slice` reports.** The slicer slows a short layer until it takes
the filament's `slow_down_layer_time` (4 to 12 s in our presets), but never below
`slow_down_min_speed`. A layer that is still shorter had too little in it. `print.sol slice` now
counts them, prints one line and keeps the figures in `job.json` under `checks.layer_time`:

    layer time: 48 of 640 layers are too short to cool (z 118.4 to 128 mm; shortest 1.01 s at
    z 127.8 mm against the filament's 8 s)

Layer time is path length over feed rate, move by move (arcs along the arc, dwells added), with no
acceleration. That is the slicer's own measure when it slows a layer: on the turbofan, 164 layers
sit between 8 and 9 s and 54 between 7 and 8 s against a limit of 8 s. A layer counts as short below
0.8 of the limit, to stay clear of that spread. Real time is longer (the turbofan: the slicer says
3.33 h, the moves add up to 2.24 h). Code: `models/lib/sanity.sol`.

**Outcomes.** How a sent job turned out, in its `print-run.json` as `print_outcome`:

    sol models/print.sol outcome models/turbofan-pip/pla-pure/x2d --result failed --cause "fan blade on the bed came loose"
    sol models/print.sol outcomes          # sent jobs that have an outcome, with their layer-time check
    sol models/print.sol outcomes --all    # every sent job

`--result` is `ok`, `failed` or `poor`; `failed` and `poor` need `--cause`; `--layer N` and
`--note TEXT` are optional. Six outcomes the owner reported on 2026-12-09 are recorded.

## What the past jobs say

Run over every sent job on record (133 run records; 114 still have their G-code on this machine).

**Preset against spool.** 36 records hold the spool's id. 28 match. The two PETG HF on PETG Basic
jobs (the boat and the lift rest plate) are caught. Six more are PLA Basic presets on SUNLU PLA+
spools (five) and the reverse (one); those would now be refused unless the owner accepts them, and
as far as is known they printed without trouble. The right fix for those is a SUNLU preset per
printer (only the X2D has one).

**Layer time.** 43 of the 114 jobs have at least one short layer; 12 have a fifth or more of their
layers short. (First counted as 39 and 10: the count stopped at the first filament change of a job
with several filaments. The last layer now ends at its last filament-end line.) One of the 12 is the
TPU jaw-clamp liner, 234 of 372 layers short, which printed well. Most of those 43 have no outcome on record, and several are known to have been used
(the SG90 racks, the thumbwheel). So short layers alone do not mark a failed print, and this check
must stay a report.

| job | outcome (owner) | short layers | shortest / limit |
|---|---|---|---|
| lift cranks, X2D | failed: tall pinion toppled | 3 of 792 | 0.51 |
| turbofan, X2D | failed: fan blade came off the bed | 48 of 640, all at the nose tip | 0.13 |
| AGVN boat, X1C, PETG HF preset | poor: deck surface pitted | 335 of 475 | 0.27 |
| the same boat resliced with PETG Basic (not printed) | | 126 of 475 | 0.44 |
| coupon holder bases, P1S (three jobs) | poor: surface looks melted | G-code not on this machine | |

Neither failure was a cooling failure, and the check does not point at them: the turbofan's short
layers are 118 mm above the blade that came loose. The boat is the one case where the number is
large and the surface was poor; that is one print, and it also had the wrong preset.

## Checked

- `sol models/lib/sanity-check.sol` (in CI): a made-up G-code file with known layer times (a line,
  a dwell, an arc, a retract; start and end G-code left out), the limit taken as the largest of the
  filaments', the count and the line; and the preset check on a made-up package for matching ids,
  a PETG HF preset on a PETG Basic spool, and a spool with no id.
- A real slice (turbofan, X2D, into a scratch job folder, deleted afterwards) printed the line and
  wrote `checks.layer_time`.
- `send --dry-run` against the X1C as loaded on 2026-12-10: the boat's PETG HF slice is refused with
  the message above; the lift rest plate's PETG Basic slice passes. Nothing was sent.

## Not known / not done

- Whether short layers explain any poor surface. One print (the boat) is not evidence.
- The holder bases' layer times: their G-code is in another checkout that no longer has it.
- The reverse cooling problem (too much fan on long PETG layers) is not checked.
- A slowed layer and a naturally long one are not told apart; "at minimum speed" is not reported.
- Multi-filament jobs use the largest limit of all filaments for every layer.
- `outcomes --all` works the check out again for jobs sliced before today: about two minutes.
- Check 6 of the proposal (thin tall features). Checks 2, 3 and part of 5 are in
  [PRINT-GEOMETRY-CHECK](2026-12-10-PRINT-GEOMETRY-CHECK.md).
