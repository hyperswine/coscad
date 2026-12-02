# Bin grabber (2026-12-01)

A one-piece pull handle for wheelie bins (the red-lid and yellow-lid council bins). The claw at
the far end hooks over the bin's handle bar and the hand holds a T-handle at the near end, so the
bin's own handle is not touched.

![design](preview.png)

- **Length.** It lies flat along the diagonal of a 250 mm square, which is what one 256 mm bed
  takes with a 3 mm margin ([plate.png](plate.png)). The claw is a square corner that fills one bed
  corner; the T-handle's round ends touch the two bed edges at the opposite corner. The part is
  295 mm long and the bar sits 243 mm in front of the hand.
- **T-handle.** A 104 x 24 x 20 mm crossbar square to the shaft, in the print plane, so in use it
  stands upright: the fist closes round it thumb up with the shaft between the middle fingers.
  The pull goes straight into the fist instead of relying on friction along a grip. The first
  version had an in-line grip with a pommel: 354 mm long, but only 195 mm from hand to bar.
- **Claw.** A 36 mm slot with a round bottom, for the 30 mm bar the AS 4123 council
  specification asks for (25 mm bars on EN 840 bins also fit; the limit is about 34 mm). The slot
  runs at 45 degrees to the arm and opens down and back towards the hand: drop it over the bar and
  pull, and the bar seats in the slot bottom. To let go, push forward and lift.
- **Prong** 16 mm thick, so it passes between the bar and the bin body. The wall over the slot is
  24 mm, because that curved neck carries the pull.
- **Shaft** 30 x 20 mm, tapering to 22 mm at the handle to leave finger room either side.
- `bar`, `slot`, `wall`, `roof` and `bed` at the top of [grabber.coscad](grabber.coscad) set the fit.

It is a pulling tool. Pushing a bin with it works only while the handle is also pressed down a
little, because a straight push slides the bar back out along the slot; that is the cost of
turning the claw 45 degrees to fit the corner. Lifting the bin by the claw is not what it is for.

## Print

PETG, solid, 8 walls, no supports, no brim: `print.json`. From the repository root:

```
sol models/print.sol slice bin-grabber --printer x2d --cooldown
sol models/print.sol send  bin-grabber --printer x2d --dry-run
```

| printer | job | time | PETG | note |
|---|---|---|---|---|
| P1S | `p1s/` | 4.83 h | 251 g | Bambu PETG Basic, green, external spool; **sent 2026-12-01** (`p1s/print-run.json`) |
| X2D | `x2d/` | 4.8 h | 251 g | Bambu PETG Basic preset; black PETG is in AMS slot 3; not sent |
| X1C | `x1c/` | 4.18 h | 258 g | Bambu PETG HF preset (the only X1C PETG preset on hand); the X1C held white PLA only on 2026-12-01; not sent |

The spool colour is given at the slice: `--colour "#00AE42"` for the P1S job, `"#000000"` for the others.

The footprint also fits the A1 bed (no PETG preset for it yet) and clears the X1C/P1S excluded
front-left corner. There is no room on the plate for a brim or mouse ears at this size.

## Stress (`coscad stress grabber.coscad -o fea/cases.json`)

The model in the file is the shaft cut at x = 150 and held on that face,
solid PETG (45 MPa yield in plane, 32 MPa across layers), 2 mm cells. Each load acts on a flat
pad standing in for the bar's contact patch.

| case | load | peak von Mises | where | safety |
|---|---|---|---|---|
| pull | 400 N along the arm, bar seated | 17.9 MPa | inside of the neck over the slot | 2.5 |
| press | 150 N up on the slot roof | 12.2 MPa | at the held face | 3.7 |
| tip | 200 N prising the prong open | 14.0 MPa | inside of the neck | 3.2 |
| side | 60 N across the thickness | 6.4 MPa | at the held face | 7.0 |

The first claw had a 16 mm wall all round and reached 27 MPa at the neck under the pull (safety
1.7); the 24 mm roof brought it to about 17.5 MPa. 400 N is a hard two-handed haul of a full 240 L bin
over a kerb; steady rolling is a fraction of that.

**The pull figure has not settled with the mesh.** At 1.5 mm cells the same point reads 22.1 MPa
(safety 2.0, still a pass), against 17.4 MPa at 2 mm (run on the in-line grip version; the claw is unchanged); press reads 14.2, tip 13.8 and side 8.4 MPa.
The peak is on the stair-stepped surface of the round slot, so part of the rise is the mesh, but
take the pull safety factor as about 2, not 2.5.

The handle end is outside the analysed piece. By hand, at the 400 N pull: each half of the
crossbar carries 200 N about 25 mm from the shaft, 2.6 MPa in bending, and the 22 x 20 mm neck
carries 0.9 MPa in tension.

Not shown: fatigue, creep, impact, and the
real contact with the bar. Linear, small strain. `slice` refuses unless this report passes, matches
the source and the print is solid.

## Not checked

- The handle diameter is from a council specification, not measured on a bin here:
  measure one bar before printing and change `slot` if it is over 34 mm.
- The 45 degree claw has not been tried on a bin: how easily it hooks on and whether the lid or
  the hinge lugs get in the way is unknown until then.
- Whether the upright T-handle is comfortable with the shaft between the fingers.
- Bed adhesion of a corner-to-corner PETG part with no brim.

## In the language (2026-12-02)

[in-language/grabber.coscad](in-language/grabber.coscad) is the same shape with `sqrt 2` and `cos 45` in place of the typed `1.41421356`. Its volume equals the original's (127,784.575 mm^3). With the exact value the back circle touches both bed edges exactly, which the kernel refused until the fix of 2026-12-02 (`docs/2026-12-02-FUNCTIONS-AND-REPEAT.md`); the mesh still carries a zero-thickness sheet of about 147 mm^2 where two cuts meet on one plane. The printed part and the stress report belong to `grabber.coscad`.
