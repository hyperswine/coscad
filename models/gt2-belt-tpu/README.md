# Printed GT2 belt in TPU (2026-12-07)

A trial: can a printed loop stand in for the bought 540-2M-06 belt (540 mm, 270 teeth, 6 mm wide)
of [the belt crank](../gt2-belt-crank/README.md) and [the screw lift](../gt2-screw-lift/README.md)?

[`belt.coscad`](belt.coscad) is the belt as a 173 mm circle standing on its edge, teeth pointing
inwards. Printed that way the tooth outline is drawn in the layer plane, and every layer runs
unbroken round the loop. It has no cords, so it will stretch far more than the bought belt.

| | this model | GT2 standard |
|---|---|---|
| pitch line | 540.0 mm, radius 85.944 | belt length |
| surface between the teeth | radius 85.690 | 0.254 mm inside the pitch line |
| tooth | 0.76 high, tip radius 0.555, 1.3 wide at its base | 0.76 high, tip radius 0.555 |
| back | 0.85 mm (two 0.42 mm lines) | 0.62 mm |

## Compared with a downloaded model

Measured against a third-party model of the same belt (`GT2-540-06 Timing Belt.STL`, not in this
repository), both cut at mid-width:

| | downloaded | this model |
|---|---|---|
| teeth | 270 | 270 |
| tooth height | 0.752 | 0.760 |
| tooth width 0.20 / 0.38 / 0.60 mm below its base | 1.19 / 1.06 / 0.76 | 1.21 / 1.05 / 0.78 |
| tooth width 0.05 mm below its base | 1.46 (it has a root fillet) | 1.30 |
| back | 0.63 | 0.85 |
| radius of the surface between the teeth | 86.74 | 85.69 |
| pitch line length (0.254 behind that surface) | 546.6 mm | 540.0 mm |

The teeth agree within 0.03 mm except at the root, where the downloaded model has a fillet. The
downloaded loop is 1.2% larger: it measures 540 mm round its tooth tips, where the standard puts
540 mm on the pitch line in the back. As drawn it is a belt about three teeth too long for 270
teeth, so this model keeps the standard's size.

## Print

Bambu TPU for AMS, black, on the X2D's textured plate at 35 C, nozzle 230 C. 0.2 mm layers, Arachne
walls (the classic wall generator left the tooth cores empty), no supports or brim:

```
cofab slice gt2-belt-tpu --printer x2d
```

0.62 h, 4 g, 30 layers. Sent 2026-12-07 at 17:56 (`x2d/print-run.json`); it started its first layer
with no new errors. **It printed well** (owner, 2026-12-07). It had no fan cool-down in its G-code; the fans
were run for 10 minutes afterwards with `cofab cool`. The filament preset `presets/x2d/filament/tpu-ams.json` is Bambu Studio's system
profile `Bambu TPU for AMS @BBL X2D 0.4 nozzle` with its inherited values resolved, laid over the
X2D PETG preset so every key is present; it is not an export from Bambu Studio.

## Stiffness, from FEA (2026-12-07)

Two `coscad stress` cases on short straight pieces of the belt, in [`fea/`](fea/). The solver is
linear and the material table's `tpu` is a soft 30 MPa, so the results are scaled to this spool:
Bambu's data sheet for TPU for AMS gives a Young's modulus of 1190 MPa along the printed lines
(600 MPa across layers), 22.4 MPa tensile strength and over 650% elongation. The belt's length runs
along the printed lines. This is a hard TPU (Shore 68D), about a third as stiff as PLA.

| case | result at 30 MPa | scaled to 1190 MPa |
|---|---|---|
| `fea/tension.coscad`: six pitches pulled lengthwise (doubled back to back so it stays straight) | strain 1.63% per newton on 2.125 mm of width; the teeth add 13% to the back's stiffness | the belt stretches as a plain strip 6 x 0.96 mm: **6.9 kN per unit strain**, 0.079 mm of loop length per newton |
| `fea/tooth.coscad`: 1 N along the belt on one tooth's flank, back clamped | the tooth moves 0.023 to 0.030 mm (2.125 mm of width) | about 0.0002 mm per newton on a whole tooth: negligible |

**On the belt crank** (two 90-tooth pulleys 180 mm apart, tensioner travel 5 mm either way):

- **Tension.** Moving the idler 1 mm lengthens the path 2 mm, which is 0.37% strain: about
  **25 N of belt tension per millimetre of tensioner travel**. A working tension of 5 to 10 N is
  0.2 to 0.4 mm of travel, so the tensioner has far more travel than the belt needs, and a loop
  printed 0.5% long or short (2.7 mm) is still within its range.
- **Stress.** At 25 N the back carries about 4.3 MPa, a fifth of the data sheet's strength.
- **Bending round the pulleys.** The belt is printed as an 86 mm circle and bent to 28.6 mm on the
  crank's pulleys: about 1.0% strain at the back's surface (0.5% where it runs straight). On the
  screw lift's 30-tooth pulleys (9.5 mm) it is about 4%, beyond the linear range; the material
  stretches far further than that before breaking, but it may take a set there.
- **Teeth.** With 45 teeth in mesh on each pulley and each tooth this stiff, tooth bending is not
  what limits the drive.

Not modelled: contact with the grooves, the curved shape, creep (TPU relaxes under steady tension,
so the belt will need re-tensioning) and the loss of stiffness at large strain. The modulus is the
data sheet's for annealed test bars, not a measurement of this print; the model's across-layer
safety factor does not apply, since its layers are assumed along z and the belt's lie across its
width.

## Not yet known

Whether the teeth seat in the printed pulleys, and how far it stretches
under the tensioner.

## In use: the tension relaxes (owner, reported 2026-12-22)

Tensioned on its pulleys, the TPU belt slowly went loose over time. No number was taken for how
much or how fast. That is stress relaxation: the loop has no cords, so the plastic alone holds the
tension and gives way under a constant stretch. A PETG copy was sent to the X1C the same day
(`petg-x1c/`, `fea/tension-petg.coscad`) to compare.

**PETG belt, printed 2026-12-22 on the X1C (green PETG, 0.89 h, 4.3 g): works.** It printed fairly
well, with the fine detail of the teeth poor in some areas. Fitted to the
[gt2-linear-slide](../gt2-linear-slide/), it tensioned and drove the carriage from the hand wheel.
Owner's photos: most of the loop has clean teeth. One stretch a few centimetres long is poor on
the toothed side: thin lines with gaps and holes between them, as if under-extruded, with a few
strings. That is a stretch, not a point, so the aligned seam alone does not explain it; which side
of the bed it faced was not noted. A reprint with a scarf seam and a 40 mm/s outer wall
(`petg-x1c/x1c-scarf`) was sent the same day.
Not yet known: whether it holds its tension over days, and how it lasts in bending.

Scarf-seam reprint, seen while printing (owner, 2026-12-22): the poor stretch shows again, in the
back-left quadrant of the X1C bed, and a string runs from the middle of the bed to the ring there.
So it is tied to a place on the bed, and to where the nozzle arrives after a travel.
