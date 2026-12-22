# Fin stability darts

Eight hand-thrown bodies, 24 mm across and about 160 mm long, that differ in one thing at a time.
Printed in PLA, standing on their tails, solid infill, no supports.

All eight combinations of three features: a tapered nose, a tapered (boat) tail, and fins.

| part | nose | tail | fins | mass (solid PLA 1.24) | centre of mass from the nose | stability margin (estimate) |
| --- | --- | --- | --- | --- | --- | --- |
| `cylinder.coscad` | flat | flat | no | 34.5 g | 68.4 mm | unstable |
| `nose-only.coscad` | tapered | flat | no | 39.9 g | 67.6 mm | unstable |
| `tail-only.coscad` | flat | tapered | no | 33.6 g | 66.1 mm | unstable |
| `plain.coscad` | tapered | tapered | no | 39.0 g | 65.6 mm | unstable |
| `blunt.coscad` | flat | flat | yes | 49.5 g | 89.9 mm | 42 mm, 1.7 diameters |
| `nose-fins.coscad` | tapered | flat | yes | 54.6 g | 86.5 mm | 26 mm, 1.1 diameters |
| `tail-fins.coscad` | flat | tapered | yes | 49.2 g | 89.8 mm | 40 mm, 1.7 diameters |
| `finned.coscad` | tapered | tapered | yes | 54.5 g | 86.3 mm | 24 mm, 1.0 diameters |

Any two parts that differ in one column isolate that feature. The four finned ones should all fly
straight and differ in how far they carry; the four finless ones should all fly crooked. The
finless masses differ by up to 6 g and the tapered-nose bodies are 3 mm shorter and solid in the
nose, so a range comparison is not perfectly like for like.

## Stability estimate

Barrowman's method (small angles, subsonic) puts the finned dart's centre of pressure about 110 mm
from the nose, 24 mm behind its centre of mass: a margin of 1.0 body diameters, the usual lower
bound for a stable rocket. Without fins the same method puts the centre of pressure ahead of the
nose, so the plain body cannot hold its heading. Its mass sits forward of the middle (solid nose),
so expect it to swing wide and fly crooked or wobble more than tumble end over end. These are
estimates; nothing has been thrown yet.

## Loads (`fea/`, `coscad stress`, 0.8 mm cells, unit loads scaled by hand)

Flight: at 10 m/s the air pushes on a fin with about 0.1 N at a 20 degree angle, and a throw
pushes the body with about 6 N. Both are far below anything below.

Landing: a static solver cannot run an impact, so each case gives a stiffness k, and the peak force
is taken as v x sqrt(k x m) for the mass m behind the contact. Treat the results as rough.

| case | stiffness | result |
| --- | --- | --- |
| fin tip hit sideways | 26 N/mm | cracks across the layers at the root near 70 N; a sideways hit mostly spins the dart (about 6 g behind the fin), so that is about 5 m/s sideways |
| fin tip hit from below (tail first on one fin) | 300 N/mm | 3.7 MPa peak per 10 N; a 3 m/s tail-first landing on one fin corner (about 380 N) is past the limit, a flat landing on the base and four fins is not |
| nose first | about 2300 N/mm for the whole body | tube wall 26 MPa in compression at 10 m/s on tile (holds); the tip itself is past its strength from about 150 N, so it flattens by a few mm on a hard direct hit |

The first drawing had 1.6 mm flat fins: they cracked at 18 N sideways. The fins are now 4 mm at the
body thinning to 1.6 mm at the tip (four times the force, three times the energy), and the nose tip
is rounded. Tile is the worst floor. A wooden floor is softer than PLA across the grain, so there
the dart survives and the floor takes the dent: throw onto grass or carpet.

## Print job

`print/all`: all three on one P1S bed, SUNLU PLA+, 0.2 mm, solid. Sliced 2026-12-22: 4.49 h,
138.2 g, no supports. Sent 2026-12-22 (`fin-darts-pla-p1s-cool10-20261222-133016`), result not reported yet. The plain dart has a 0.2 mm pad under its 16 mm foot.

`print/more`: the other five on one P1S bed, same settings. Sliced 2026-12-22: 6.69 h, 204.6 g,
no supports. Not sent. The finless ones have a 0.2 mm pad under the foot.

## PLA Aero on the A1: strings heavily (owner, 2026-12-22, while printing)

The three darts in PLA Aero (`print/aero-a1`, Bambu's "PLA Aero @BBL A1" values: 220 C, flow 0.6)
strung heavily between the three bodies, with cobwebs across the bed, and had some zits on the
walls; no blobs. The shapes themselves were coming out whole. Cause not settled: the spool was not
dried, and a foaming filament keeps oozing during travel, which three separate bodies on one bed
make worst. Next time: dry the spool, and print the bodies one at a time (by object).
