# Small TPU tyre

2026-12-12. A plain stretch-on tyre in black TPU 95A: [tyre.coscad](tyre.coscad).

![preview](preview.png)

| | |
|---|---|
| outside diameter | 44 mm |
| width | 14 mm |
| bore | 36 mm (4 mm wall) |
| meant for | a 37 mm rim: 0.5 mm of stretch on the radius, 2.8% |
| tread | 16 straight grooves, 2.4 mm wide, 1 mm deep |
| shoulders | 1 mm chamfer, both sides |
| volume | 6405 mm3 (hand estimate 6400) |

Change `outer_r`, `bore_r` and `w` at the top of the file for another wheel.

## Print

`print.json`, P1S, external spool. Sliced with the new shared preset
`models/presets/p1s/filament/tpu.json` (Generic TPU, GFU99: 240 C, bed 35 C, 3.2 mm3/s). The
spool is SUNLU TPU 95A, black (owner, 2026-12-12, said after the job was sent). Bambu Studio
02.08 ships SUNLU profiles for PLA and PETG only, none for TPU, so Generic TPU is the nearest
system profile; its `print.json` note still says only "TPU 95A".
0.2 mm layers, 3 walls, arachne, 100% zig-zag, no supports, no brim, axle upright.
Slice: 0.91 h, 8.1 g, 70 layers.

| job | sent | outcome |
|---|---|---|
| `p1s/` | 2026-12-12 | printed relatively well (owner, 2026-12-12); see below |

## Outcome (owner, 2026-12-12)

It printed relatively well and is what the owner expected: fairly rubbery but also rigid, and it
deforms like a small toy tyre. There was quite a lot of stringing inside the central cavity.
Recorded with `print.sol outcome` as ok.

The strings were not investigated. The nozzle crosses the open bore on its travels, the preset
retracts only 0.4 mm at 240 C, and the spool was not dried. Things to try on the next TPU job,
one at a time: a lower nozzle temperature (225 to 230 C), drying the spool, and
`reduce_crossing_wall` so travels follow the ring instead of crossing the bore.

## Re-slice with avoid crossing walls (2026-12-12, printed: worse)

`p1s-avoid-crossing/`: the same job with `--set reduce_crossing_wall=1` (arachne was already on).
0.92 h and 8.1 g, against 0.91 h. Counting travel moves over 2 mm that pass within 16 mm of the
tyre's axis (the bore's radius is 18): 226 in the printed job, 11 in this one. Total travel grows
from 9.39 m to 9.77 m.

Outcome (owner, 2026-12-12): even more stringing than the first tyre. Recorded as poor. So the
strings are not mainly from travels crossing the bore: with 11 crossings instead of 226 there was
more of it. That points at ooze from the material itself. The spool was not dried after opening,
and wet TPU oozes and strings whatever the travel path; the owner suspects moisture. Not yet
tried: drying the spool, a lower nozzle temperature.

Follow-up the same day, [../tpu-tyre-pair](../tpu-tyre-pair/README.md): a slit single-path tyre from
the same undried spool came out almost free of strings, and a loops-only tyre beside it strung a lot.

## Not checked

- The fit on a rim: no rim exists for it yet, and the 2.8% stretch is a guess.

## Camera, 2026-12-12 15:18

Six frames at layer 46 to 48 of 70 are in [photos-20261212/](photos-20261212/). The tyre stands
on the textured plate about two thirds built, with clean grooves and no strings or lifted edge
visible. The camera is low-resolution and the nozzle hides the top surface.
