# GT2 belt crank (2026-12-02)

A hand-cranked loop of GT2 timing belt on a printed frame, with a screw tensioner. Every part is
PLA: no bearings, metal shafts, bolts or springs.

**Printed 2026-12-04 on the X1C (rev 1).** It works: the belt runs, and the threads, nut and other
fits were good. One fault: the base was too thin. Tightening the belt bowed it upwards, because the
belt pulls the two axles together 26 mm above a 4 mm floor.

**Rev 2 (2026-12-05, not printed): a stiffer base.** Two ribs, 6 mm wide and 15 mm tall, run along
the edges of the floor from end to end and join the end wall. They sit outside the carriage foot and
2 mm under the pulley flanges, so every other part of rev 1 fits unchanged; the kernel finds no
overlap with the carriage (both ends of its travel), pulleys, belt, crank or screw. By the section
alone the base is about 47 times stiffer in bending (second moment 256 -> about 12,000 mm^4). Only
the base needs printing again: `base-v2/print.json`, 2.26 h and 87 g on the X1C.

```
cofab slice gt2-belt-crank/base-v2 --printer x1c --colour "#FFFFFF"
```

![assembled](preview.png)

## The belt

From the listing (Bambu Lab RD015, size 540-2M-06): a **closed loop**, 540 mm long, 2 mm pitch
(270 teeth), 6 mm wide, polyurethane, teeth on one side. `belt_len`, `pitch` and `belt_w` are the
first lines of [belt-crank.coscad](belt-crank.coscad). The belt itself has not been measured.

## Parts (9 pieces, 7 different)

| part | what it is |
|---|---|
| base | 233 x 90 mm. A 10 mm axle post on a pedestal at the drive end; two dovetail rails and an end wall at the other; a foot across each end |
| drive pulley | 90 GT2 teeth (57.3 mm pitch circle), two flanges, a 24 mm hex boss on top |
| idler | smooth, same pitch circle; the belt's tooth tips run on it |
| carriage | slides in the rails; carries the idler's axle post and a pocket for the nut |
| screw + square nut | the tensioner: a hex-knob screw through the end wall into the nut in the carriage |
| crank | 65 mm arm with a hex socket and an upright handle |
| 2 caps | hex caps screwed onto the top of each post so the pulleys cannot lift off |

**Why 90 teeth.** With two pulleys of the same pitch circle the axles sit
(540 - 90 x 2) / 2 = 180 mm apart, which makes the base 233 mm: one 256 mm bed. Fewer teeth move
the axles further apart (80 teeth: 190 mm) and the base no longer fits with its tensioner. One turn of
the crank moves 180 mm of belt.

**Teeth and the 0.4 mm nozzle.** The pulleys print with the axle upright, so the tooth outline is
drawn in the layer plane, the direction a 0.4 mm nozzle resolves best; layer height does not
matter to it. Each groove is a 1.2 mm round bottom, 0.8 mm deep, opening to 1.4 mm at the surface.
That leaves a 0.58 mm land between grooves, a little more than one extrusion line. It is a
simplified outline, not the official GT2 curve.

**The idler is smooth** so it has no teeth to get wrong. Its radius (27.63) puts the belt's pitch
line on the same 28.65 mm circle as the drive pulley, taking the tooth as 0.76 mm tall.

## Tensioner

The idler stands on a carriage with a 45 degree dovetail foot, held down and guided by two rails on
the base. A square nut drops into a pocket in the carriage from above (the idler sits over it, so
it cannot come out). The screw passes through an open notch in the end wall and into the nut; its
knob bears on the outside of the wall. Turning the knob clockwise draws the carriage towards the
wall and tightens the belt; the belt's own pull keeps the knob seated. The adjustment is 5 mm
either side of the nominal 180 mm (`travel`), and the screw is fully inside the nut over all of it.

Tighten until a light press in the middle of a span moves it about 5 mm. PLA creeps under steady
load: slacken the screw when it is put away.

## Assembly

1. Slide the carriage into the rails from the open (drive) end, nut pocket towards the end wall.
2. Drop the nut into its pocket. Lay the screw in the wall notch and turn it a few turns into the nut,
   leaving the carriage near the drive end of its travel.
3. Put the belt round both pulleys, teeth inwards, and lower the two pulleys onto their posts together
   (drive pulley boss up, at the fixed post).
4. Screw a cap onto each post until it stops. It stops against the post, about 0.7 mm above the
   pulley, so it does not clamp the pulley.
5. Drop the crank over the hex boss; it passes over the cap. Tighten the belt with the knob.

The crank is held on by its weight and the fit of the hex. Hold the base with the other hand, or
clamp a foot to the table.

## Fits

Printed on the X1C in PLA (0.4 mm nozzle, 0.2 mm layers, 4 walls) on 2026-12-04. The owner's
report: the belt drive works and most of the tolerances worked well, the threads and nut among them.
No fit was named as wrong, and none was measured, so "printed" below means it was in the working
build, not that each was judged one by one.

| fit | value | status |
|---|---|---|
| post thread and caps, screw and nut | pitch 3, root r3.05, crest r4.0, depth 0.95; female cutter +0.35 radial, +0.18 per flank | printed, worked (also proven on the P1S in turbine-core v3) |
| longest thread | 29 mm tension screw in an 8 mm nut | printed, worked |
| pulley bore on post | 10 mm post (r5.0), bore r5.15: 0.15 radial; 0.5 mm lead-in chamfer at the bottom of the bore | printed |
| pulley under its cap | 0.3 mm axial play; cap stops on the stub 0.4 mm clear of the journal shoulder | printed |
| carriage in rails | 45 degree dovetail, 0.3 mm horizontal, 0.25 mm over the floor, 0.5 mm relief at the foot's bottom edge | printed |
| crank socket on hex | 24 mm across flats, 0.2 mm per flat (socket circumradius +0.23) | printed |
| square nut in pocket | 14 x 14 x 8 nut, 0.3 mm per side, 0.5 mm extra along the thread axis | printed |
| screw through carriage and wall | 8 mm crest in a 9.2 mm tunnel and notch: 0.6 radial | printed |
| GT2 groove (drive pulley) | 90 teeth, outer r28.394 (pitch r28.648 - 0.254); round bottom r0.6, 0.8 deep, 1.4 wide at the surface, 0.58 mm land | printed, the belt runs |
| smooth idler | r27.634 (outer r - 0.76 tooth height) | printed, the belt runs |
| belt track | 7 mm between flanges for a 6 mm belt; top flange a 45 degree cone 1.6 high | printed |
| rev 2 ribs | 1 mm from the carriage foot, 2 mm under the pulley flanges | not printed |

Checked in the model with the kernel: no part overlaps another at the nominal position or at either
end of the travel; the carriage does collide when shifted 0.35 mm sideways or upwards (so the 0.3 mm
gap is really there); the crank cannot turn on the hex; both thread pairs have a turn angle with no
overlap; the screw tip stays 1 mm short of the end of its tunnel at full tension.

## Print

PLA, 0.2 mm layers, 4 walls, 25 % gyroid, no supports: `print.json`. Everything is on one plate in
its print orientation ([plate.png](plate.png)), 245 x 217 mm: pulleys flat with the 45 degree flange up,
posts upright, caps mouth up, screw knob down, nut flat. The four corners of the base's feet have
modelled mouse ears (0.2 mm discs), so the slicer's own brim is off.

```
cofab slice gt2-belt-crank --printer x1c --colour "#FFFFFF"
cofab send  gt2-belt-crank --printer x1c --dry-run
```

| printer | job | time | PLA | note |
|---|---|---|---|---|
| X1C | `x1c/` | 3.95 h | 131 g | sliced with white as a placeholder colour, no slicer warning; not sent |

## Not checked

- **Nothing is printed.** Whether the simplified grooves seat the belt, and whether a 0.58 mm land
  prints cleanly, is unknown until a pulley exists. If the belt rides high, deepen or widen the groove
  in `g1`; if it climbs teeth, adjust `r_od`.
- The belt's length and tooth height are the listing's and the GT2 standard's, not measured. The
  10 mm of adjustment is the allowance for that.
- The three new fits in the table. A first-layer flare on the carriage foot would tighten the slide;
  the foot has a 0.5 mm relief at the bottom edge for it.
- The thread numbers were proven on the P1S; this job is sliced for the X1C. The tension screw is
  29 mm long, longer than any thread printed with these numbers so far.
- Strength and wear: upright printed posts loaded sideways across their layers, PLA running on PLA,
  creep under steady belt tension. No stress analysis was run; the loads are a hand on a 65 mm crank.
- The mouse ears were not looked at in the sliced first layer.
- Only the X1C slice was made. `send --dry-run` was not run, because it talks to the printer.
- The belt in the picture is a plain band standing in for the real one.

## Spring tensioner (2026-12-22, drawn, not printed)

A printed belt with no cords goes slack under a fixed tensioner (the TPU belt did; see
[gt2-belt-tpu](../gt2-belt-tpu/README.md)). [`spring-tensioner/spring.coscad`](spring-tensioner/spring.coscad)
adds a spring so the force stays roughly constant while the belt lengthens. Two new parts, and
nothing else of the crank changes:

- **Spring:** stands on the table outside the end wall, between the wall and the knob. Two zigzags
  of four leaves (1.2 mm thick, 26 mm tall, bending over 24 mm), one each side of the screw, between
  a wall plate and a knob plate with an open slot for the screw. 24.8 mm long when free.
- **Longer screw:** the same screw with a 47 mm shank instead of 29.

Fit it by lifting the old screw out, laying the spring against the wall, and threading the long
screw through both slots into the nut. Tighten until the spring is about 3 mm shorter than free
(about 21.8 mm over the plates).

From `coscad stress` on a 2.4 mm slice (`spring-tensioner/spring-fea.coscad`), scaled to 26 mm:

| | PLA (3500 MPa) | PETG (2100 MPa) |
|---|---|---|
| rate | 4.7 N/mm | 2.8 N/mm |
| squeezed 3 mm | 14 N on the screw, 7 N in each belt span | 8.5 N, 4.2 N a span |
| stress at that | 23 MPa peak at a leaf's inner corner, 10 MPa at cell centres | 14 and 6 MPa |

With the PLA spring, 1 mm of belt lengthening moves the idler 0.5 mm and costs 2.4 N of the 14 N.
With the fixed screw the same 1 mm takes all the tension off the TPU belt.

Not yet known: how much the spring itself relaxes. It is plastic under a steady load, the same
weakness as the belt, at a lower stress. The leaf corners are sharp in the drawing.

**Spring + screw on one P1S plate failed (2026-12-22, black SUNLU PLA+).** It printed cleanly up
to the height where the screw's thread begins (the top of the 8 mm knob), then turned to spaghetti
everywhere, so the spring is unfinished too. Cause unknown. The screw now has its own job
(`spring-tensioner/print-screw`, 5 mm brim) and the spring is to be printed by itself.
