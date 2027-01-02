# Clamp bolt and nut

A 100 mm size-16 bolt with its nut, to serve as a clamp screw that takes about 2 kg (20 N)
of sideways load. Model: [bolt.coscad](bolt.coscad). Designed 2026-12-27; unprinted when written.

| | |
|---|---|
| thread | pitch 4, root r6.75, crest r8, 100 mm long (the size-16 form of [petg-bolt-test](../petg-bolt-test/)) |
| head, nut | 24 mm hexagon; head 11 thick, nut 16 tall |
| nut clearance | 0.4 radial, 0.2 on each flank |
| bolt length | 113 mm over all |

## Why the bolt lies down

The bolt prints on a flat cut 4.7 mm below its axis. The layers then run along the bolt, so
bending pulls along the filament, and the bed contact is a strip the length of the bolt. The
flat meets the round thread at 45 degrees, so no supports are needed. The head has a corner
down, cut off by the same flat; a spanner takes the two upright flats. The nut prints flat.

## Checks

- `coscad stress` on the lying bolt, held at the head's end face, 20 N at the tip, 1 mm cells,
  solid PLA: peak 19 to 21 MPa at the neck, tip moves 1.2 to 1.7 mm, safety factor 2.4 in plane
  and 3.2 across layers (down, up and sideways loads). One cell size only.
- Nut on the bolt: no overlap in the drawn pose; shifted 0.5 mm sideways it overlaps (3 mm3).

The fit of a lying bolt in its nut is not proven: the earlier size-16 bolts stood upright.

## Print

[p1s-pla](p1s-pla/print.json): P1S, 0.6 mm nozzle, PLA, 0.2 mm layers, 6 walls, 40 % gyroid.
Sliced at 1.03 h and 25.4 g. The top four layers (the head's upper corner) are too short to cool.

## Printed together, the nut comes off (2027-01-03)

The plate with the bolt and the nut side by side (`a1-pla/`, `p1s-pla/`) failed three times, on
the P1S (twice) and on the A1: the nut came off the bed and its filament wrapped the bolt as
spaghetti. The P1S timelapse of the third run shows the bolt itself finishing all 92 layers.
The two parts are now their own jobs: `p1s-bolt/` (`plate_bolt`) and `p1s-nut/` (`plate_nut`,
the nut with six mouse ears, 12 mm discs one layer thick). Neither has been printed yet.
