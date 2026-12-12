# TPU tyre pair: loops only against a single-path tyre (2026-12-12)

Two tyres on one P1S plate, printed one after the other (`print_sequence` "by object"), to see
which way of printing leaves fewer strings in the bore. Both earlier prints of
[../tpu-tyre](../tpu-tyre/README.md) strung there, and the second, with far fewer travels across
the bore, strung more. The spool (black SUNLU TPU 95A) had not been dried.

| Object | Part | How it prints |
|---|---|---|
| `vase` (printed first) | [tyre-vase.coscad](tyre-vase.coscad): hollow, two 0.6 mm skins, slit at one place and joined there by two radial walls | one closed bead a layer |
| `walls` | [tyre-walls.coscad](tyre-walls.coscad): the solid tyre with 0.5 mm grooves | 0.5 mm loops only, no infill |

Both are 44 mm across, 14 mm wide, with a 36 mm bore. Settings: Generic TPU preset (240 C, bed
35 C, textured PEI), 0.2 mm layers, arachne, 6 wall loops, 0.5 mm wall lines, no supports or brim.
1.06 h, 10.8 g.

## Not spiral vase mode

Bambu Studio's spiral vase mode is one setting for the whole plate, so it cannot be on for one
object and off for the other. The single-path tyre is instead modelled as the ribbon a vase print
would lay down, and arachne prints each layer of it as one closed bead. The difference from a true
spiral: the nozzle steps up once a layer at a seam instead of climbing continuously, with one
retraction there. A true spiral print of this tyre needs a job of its own.

The slit is a real cut: the two radial walls are 0.2 mm apart and nothing joins them, so the hoop
is open and this tyre will not grip a rim by stretch the way the solid one does.

## What the G-code holds

| | extruded | retractions | travels over 2 mm | travel |
|---|---|---|---|---|
| `vase` | 17.9 m, outer wall only | 70 (one a layer) | 2 | 0.36 m |
| `walls` | 70.6 m, walls and 0.7 m of top surface | 238 | 377 | 6.7 m |
| first tyre as printed (`../tpu-tyre/p1s`) | 79.5 m | 659 | 759 | 11.2 m |

Loops only on the original 1 mm grooves was much worse than the first tyre: 3338 retractions and
27 m of travel, because the wall is 3 mm at a groove and 4 mm at a lug and the loops break at every
change. Hence the shallower grooves and the 0.5 mm lines.

## Outcome (owner, 2026-12-12)

The loops-only tyre had a lot of strings. The single-path tyre was almost completely free of them.
Same spool, still undried, same plate and temperature, so the tool path made the difference. The
job is recorded as poor because of the loops-only tyre.

Of the loops-only tyre's 377 travels over 2 mm, 282 pass through the open bore (within 16 mm of the
axis); the single-path tyre has 1. In the earlier avoid-crossing print only 14 did, and it strung
more than the first tyre, so keeping travels out of the bore was not enough there. What worked is
having almost no travels at all.

This does not settle whether moisture is the cause: no dried spool has been printed. It shows that
this TPU, as it is, strings on parts with travels, and that a part drawn as one path avoids it.

## Bed

The tyres stand 70 mm apart (x 70..114 and 184..228, y 70..114). Bambu Studio refused 40 and 60 mm
as too close for by-object printing. [pair.assemble](pair.assemble) declares a plate wider than
the bed to get that gap; both placements are on the real bed.

## Not checked

- The loops-only tyre from a dried spool, or at a lower nozzle temperature.
- How the single-path tyre feels and whether its 0.6 mm skins last: not reported yet.
