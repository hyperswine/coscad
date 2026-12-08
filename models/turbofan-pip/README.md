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

A brim must stay off: it would join the fan to the nacelle. After printing, free the rotor by pushing the
tail cone down and twisting; clear the small supports under the fan from the front.

`gen.py` wrote the three `.coscad` files (numbers at the top of it).
