# X2D support test

A small test of the X2D's two-filament support preset: a green PLA part on
black PETG tree supports that stand on the bed only.

The part is a round table on one leg: a 48 mm top, 3 mm thick, whose flat
underside is 22 mm above the bed, on a 14 mm leg. The whole underside is an
overhang, so trees rise all the way round the leg. The underside is the
surface to judge: PLA laid straight on PETG contact layers with no gap.

## Print

`sol models/print.sol slice x2d-support-test --printer x2d --job x2d-petg-trees --cooldown`

0.2 mm layers, three walls, 15% infill, no brim, tree supports from the bed
only with three PETG contact layers and zero top gap, prime tower on, then
10 minutes of fans: 1.58 h, 12.2 g PLA and 16.3 g PETG, 110 tool changes.

PLA comes from the external spool on the Bowden nozzle (3 mm retraction,
220 C); PETG from the AMS on the direct-drive nozzle (0.4 mm, 250 C).

## The prime tower position

The first slice failed with "Found G-code in unprintable area of
multi-extruder printers". The X2D's second nozzle cannot reach x < 20.5 mm,
and with a small part the slicer's default tower position fell there.
The printed job placed the tower itself, at x 180, y 170.

Since then the shared X2D preset (`models/presets/x2d/process.json`) places
the tower at x 200, y 200, the back right of the bed and inside both
nozzles' reach, and `models/print.sol` refuses to slice when the parts come
within 8 mm of it. This model's `print.json` no longer sets a position; a
re-slice with the default gave the same time and material. A job can still
set `wipe_tower_x` and `wipe_tower_y` in its own process settings.

## What happened (2026-12-01)

Sent to the X2D at 07:18 after the owner confirmed a clear bed, and printed
to the end. The owner's report:

- It worked out very well, better than expected.
- The bottom surface of the PLA, laid on the PETG contact layers, was very
  smooth.
- The supports needed a bit of flexing to come unstuck, then popped right
  off cleanly. The owner thinks the flexing is probably down to this part's
  shape (trees ringing a leg under a round top) and not the settings.

So the X2D settings in this `print.json` are a proven starting point for PLA
on PETG supports: zero top gap, three PETG contact layers at zero spacing,
0.35 mm XY distance, prime tower on.
