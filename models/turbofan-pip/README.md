# Print-in-place turbofan (PLA demonstrator)

One print, two bodies: a rotor that spins inside a stator. Printed fan-down, axis vertical. Not a working
engine; it is a spin-by-hand (or blow-through) model of a small jet engine.

![outside](turbofan_asm.png) ![cutaway](cutaway_asm.png)

- **Rotor** (`rotor.coscad`): 71 mm fan on the bed (9 blades), drum, one compressor row (9), 9 mm shaft
  through the bearing, two turbine rows (11 each), 26 mm tail cone that pokes out of the nozzle.
- **Stator** (`stator.coscad`): 78 mm fan nacelle on the bed, 45 degree converging cone, 42 mm core tube with
  six diamond windows over the turbine, converging nozzle, six struts and the bearing ring.
- `turbofan.coscad` is the print (both bodies in place). `cutaway.coscad` is a view only. Total height 128 mm.

## Fits (untested in print)

| Fit | Value |
|---|---|
| Bearing, shaft in bore | r4.5 in r4.85: 0.35 radial, 14 mm long |
| Lower thrust cones (45 degrees) | 0.7 vertical = 0.5 normal |
| Upper stop (cone over the ring edge) | about 0.85 vertical |
| Fan tip to nacelle | about 0.9 radial |
| Blade tips to casing / struts | 1.5 or more |

Axial play is about 0.6 up and 0.85 down; the rotor cannot leave either way (fan below the ring, turbine
drum above it).

## Why it needs no support above the bed

Every stator underside follows one 45 degree line, z = 57 - r, from the nacelle wall through the struts to
the bore; the ring's lower edge between struts is arched (tent cut-outs). Mid-air blades have a swept
lower edge that stays near 45 degrees after their 30 degree twist. The slicer (supports on, build plate
only, 30 degree threshold) placed support only in z 0.2-0.8 under the fan blades.

## Checks run (repo-built coscad)

- `coscad check turbofan.assemble`: 0 overlaps, minimum gap 0.349 mm; each body is one connected piece.
- Rotor turned 0-55 degrees in 5 degree steps: no intersection with the stator.
- Rotor shifted: up 0.6 clear, up 0.9 hits; sideways 0.3 clear, 0.45 hits; down 0.8 clear.
- Slice `slice/turbofan.gcode.3mf` (P1S, PLA, 0.20 mm, 4 walls, 15% gyroid, no brim): 3 h 13 m, 91 g,
  640 layers, no slicer warnings. **Not printed.**

**Printing (2026-12-08):** sent to the X1C at 17:24 from `print.json` with `print.sol` (`x1c/`, 3.56 h with a
20-minute fan cool-down, 91.7 g, supports on the bed only). The X1C's spool is **black SUNLU PLA+ 2.0**
(owner, 2026-12-08), although the printer reports it as white generic PLA (`FFFFFFFF`, GFA00); the job was
sliced with the Bambu PLA Basic preset at 220 C and `job.json` records white. Outcome not yet reported.

**The X1C print failed too (owner, 2026-12-10).** Where and how was not said. It is the same mesh as the
X2D failure, without the blade feet (shallow start 0.51 in `coscad analyze printcheck`). Recorded with
`print.sol outcome`.

**Printing (2026-12-09):** sent to the X2D at 18:24 from `pla-pure/print.json` (`pla-pure/x2d/`), Bambu PLA
Pure (GFA19, AMS slot 4), same process settings, 10-minute cool-down, 640 layers, printer estimate 3 h 27 m.
Owner confirmed the bed clear. Outcome not yet reported.

**Failed (X2D, 2026-12-09).** Owner: it failed quite early, on the first fan (the fan on the bed). The printer
reports `FAILED` with reason code 50348044 (hex 0300-400C; meaning not looked up) and layer 0, which it
resets on failure, so the layer it reached is not recorded. The bed was cleared before a camera frame was
taken; there is no photo.

Settings read back from the G-code in the package, all as intended: Bambu PLA Pure @BBL X2D 0.4 nozzle
(GFA19), 220 C, textured PEI 55 C, 0.2 mm layers, 4 walls, 15 % infill, no brim, normal supports from the
bed only (30 degree threshold), first layer 50 mm/s. Nothing in them is wrong for PLA Pure.

What the model and slice show about the fan's first millimetre (measured, not the proven cause):

- The rotor touches the bed over 372 mm2, of which the hub is 314 mm2. The nine blades share the other
  58 mm2, about 6 mm2 each: a sliver at each blade's lowest corner.
- Each blade's lower face is a strip 3 mm wide and 26 mm long lying 22 degrees from horizontal. It is
  held by supports only in layers 1 to 4 (0.8 mm) and the slicer prints its edge as overhang wall at
  10 mm/s in layers 2 to 6.
- From layer 2 the other walls run at up to 147 to 159 mm/s (gap infill 250) with the part fan at 100 %,
  beside those barely held blade starts.

Not known: what actually happened (blade lifted, support came loose, nozzle strike), and how the X1C
print of 2026-12-08 came out; its outcome was never reported.

**Flat feet under the fan blades (2026-12-09, after the X2D failure).** The wedge between each fan blade's
lower end face and the bed is now filled (`sFoot` in `generate.sol`), so a blade stands on a strip 2.8 mm wide at
the hub narrowing to 1.2 mm at the tip instead of on one corner. Measured on the new rotor: bed contact
795 mm2 (was 372), about 53 mm2 a blade (was 6); the section is the same as before from 1.4 mm up.
`coscad check turbofan.assemble`: 0 overlaps, minimum gap still 0.349 mm. Resliced for the X2D in PLA Pure
(`pla-pure/x2d-foot/`): 3.42 h, no slicer warning, and the slicer now places **no supports at all**.
Sent to the X2D at 20:30 on 2026-12-09, bed confirmed clear by the owner. Outcome not yet reported.

**The footed print failed too (owner, 2026-12-10;** [photo](pla-pure/x2d-foot/failure-20261210/first-layers.jpg)**).** It
stopped in the first few millimetres: the ring, the hub and the nine feet are down, and three or four blades
on one side carry loose strands. So widening the footprint did not cure it. Not known: whether those blades
left the bed or the strands began on blades that stayed stuck, and so whether the cause is bed hold at all
(the other candidates are the overhanging blade edge printed at speed with the fan on, and a nozzle strike on
a curled edge). `coscad analyze printcheck` did not flag this job.

A brim must stay off: it would join the fan to the nacelle. After printing, free the rotor by pushing the
tail cone down and twisting; clear the small supports under the fan from the front.

`sol models/turbofan-pip/generate.sol` writes the three `.coscad` files (numbers at the top of it). It replaced `gen.py` on 2026-12-10 (the repository allows Sol scripts only) and writes the same bytes.
