# Pinecil V2 folding holder (2026-12-21)

A desk holder for the Pine64 Pinecil V2. It cradles the plastic body at two places and leaves the tip
in free air, with the iron at 20 degrees: handle low and toward you, tip high and away. Three PETG
parts, no hardware. Folded it is 154 x 50 x 8 mm, the length of the iron. Printed once (X2D, PETG, 2026-12-21): the parts fit but the hinge pins fell out of their clips, so
the clips were tightened (see Fits). The tighter base is not printed yet.

![Open, with a stand-in iron](holder-open_asm.png)
![Folded](holder-folded_asm.png)

## How it works

- `base.coscad`: a frame of two 6 x 6 rails and three 2.6 mm cross bars, with two C-clip rings.
- `rear.coscad`, `front.coscad`: flat 5 mm uprights, each with a hinge pin along its foot. The pin
  presses down into a ring. An upright swings up from flat through 110 degrees and stops against two
  wedges on the base, leaning 20 degrees back toward you, square to the iron.
- The iron's weight, its slide down the slope and a cable pulling toward you all push the uprights
  into their stops. Nothing latches them: a push away from you folds them.
- The body lies in a stepped channel: 13.4 wide and 5 deep for a 12.8 mm body, then 17 wide and 4
  deep, which takes a 16.2 mm body if the iron turns out to be the other way up (see below). The top
  of the body, with the screen and both buttons, is open.
- The rear upright has a 2 mm sill on the user's side, 2.5 mm high across the bottom of the body's
  end face. It stops the iron sliding back. The plug passes above it.
- Why 20 degrees: it lifts the tip 73 mm off the desk and leaves room for fingers under the body
  (12 mm at the rear end, 45 mm at the front upright) while the taller upright still folds inside a
  base no longer than the iron. Steeper needs a longer base; flatter loses the finger room. The
  iron needs the sill at this angle (plastic on plastic slides at about 17 degrees).

## Dimensions used

From Pine64 (the Pinecil wiki's specifications and the Pine Store page, read 2026-12-21):

| | |
|---|---|
| length with the ST-B2 tip / body alone | 155 mm / 103 mm (so 52 mm of tip shows) |
| body cross-section | 12.8 x 16.2 mm |
| weight with tip / without | 28 g / 18 g |
| ST-B2 tip | 86 mm long, 8.2 g |

Estimates, to measure on the iron before printing:

1. **Which of 12.8 and 16.2 is the width with the screen up.** Drawn as 12.8 wide, 16.2 tall. The
   stepped channel takes either, but the sill only stops the 12.8-wide case properly.
2. **The balance point with the tip in.** Estimated 68 mm from the rear end (body 19.8 g centred at
   50, tip 8.2 g centred at 112). The front upright carries the body from 80 to 85 mm, so the balance
   point must be behind 80 or the iron tips forward out of the rear cradle.
3. **Where the ports sit on the rear end face**, and the height of your USB-C plug's housing. The
   sill covers the bottom 2.5 mm of the end face. A plug that hangs lower than that rests on the
   sill instead of the body; the iron then sits a little forward but is still held.
4. **Corner radius of the body and anything proud of its underside or sides** between 0 to 3 mm and
   80 to 85 mm from the rear end (the two places it is carried). Drawn as a plain box.
5. **Tip sleeve diameter**, drawn as 5.5 mm. Only the clearance figures depend on it.
6. How warm the front 20 mm of the body gets after a long session. The front upright touches the
   body 18 to 23 mm behind its front edge, where fingers hold it in use.

## Clearances (from the model, open pose)

- All of the exposed tip is ahead of the last plastic. The nearest holder plastic to the sleeve is
  the top of the front upright, 15 mm from the sleeve's surface, behind and below where it leaves
  the body.
- Under the tip: 52 mm from the sleeve to the desk where it leaves the body, 73 mm at the tip end
  (axis height). The base rails pass under the tip 46 mm or more below it; the base ends 3 mm past
  the tip end.
- Body underside: 12 mm above the desk at the rear end.

## Balance

`mass-open.json` holds the parts at the sliced weight (18.9 g, spread by solid volume) and the
iron at 28 g, balance point as estimated. `coscad analyze mass mass-open.json`: 46.9 g, centre at
x 58, z 29 (the base runs from x -12 to 142, y -25 to 25).

| | |
|---|---|
| centre to the rear edge / front edge | 70 mm / 84 mm (65 to 76 / 78 to 89 if the iron's balance point is 10 mm either way) |
| sideways tilt before it falls over | about 41 degrees |
| sideways pull at the plug to tip it | 0.59 N |
| pull straight back at the plug to tip it | 1.65 N |
| pull that slides it on the desk (friction 0.2 to 0.3) | 0.09 to 0.14 N |

A cable hanging off the desk pulls down at the rear end, which is inside the footprint, so it
cannot tip the holder. A sideways or backward tug slides the holder long before it tips it, because
the whole thing weighs 47 g. It will not fall over, but it will not anchor a stiff cable either:
stick-on rubber feet under the rails would help, and are not drawn.

## Fits

- Hinges: the joint sampler's C-clip snap hinge, tightened. The first print used the sampler's
  numbers (r2.7 bore, 4.4 mouth on an r2.5 pin; proven on the X1C 2026-12-17) and on the X2D they
  were loose: the uprights kept falling off. Now: r2.5 pin, r2.65 bore (0.15 radial, the proven
  rotating-bore clearance), r4.2 ring, 4.0 mouth (each lip springs 0.5, was 0.3), 0.6 end play each
  side. Only `base.coscad` changed; the printed uprights are reused. Unproven until printed. As there, the pin prints lying on the bed and the ring prints mouth up.
  The mouth faces up in use, so loads press the pin into the closed side.
- Folded, the uprights have 0.15 mm in the bores and 0.2 mm elsewhere to the base (`check`), 0.7 to the rails.
- Channel: 0.3 a side on a 12.8 body, 0.4 a side on a 16.2 one. Not a proven fit; it only has to
  be loose.

## Checked (coscad 2.0.1.0 from this checkout)

| command | result |
|---|---|
| `coscad validate` on the four parts and both assemblies | exit 0 each |
| `coscad stl` base / rear / front | exit 0; 16151.8 / 2546.9 / 5923.6 mm3. Hand sums: about 16100 / 2546.7 / 5923.5. Bounds as drawn (base -12..142 x ±25 x 0..8) |
| `coscad check holder-open.assemble` | exit 0, 0 overlaps. Contacts: each upright on its stop, the iron on both channel floors and the sill |
| `coscad check holder-folded.assemble` | exit 0, 0 overlaps, 0 warnings at `clearance 0.1` (bore gap 0.15) |
| `coscad next --strict` on each assembly | exit 0, one bed, 3 parts, no warnings |
| `coscad analyze mass mass-open.json` | exit 0 |

Motion probes (scratch assemblies, `check`): no overlap at 30, 60, 90, 105 and 109 degrees; overlap
at 112 (the stop holds); overlap with an upright lifted 0.5 mm, open or folded (the snap holds);
overlap with it pushed 0.7 mm sideways (end play is 0.6); overlap with the iron pushed 0.3 mm back
(the sill holds).

## Print job (sliced 2026-12-21, not sent)

`x1c-petg/cofab.json` slices `holder-open.assemble` for the X1C in PETG: 0.2 mm layers, 3 walls,
20 % infill, ear brims, no supports (the joint sampler's settings). `cofab slice`: exit 0,
**0.9 h, 18.9 g**, layer times ok, no supports. The only overhangs are the undersides of the two
pins and the rings' bores (29 to 38 mm2 a part), as on the sampler. `cofab send --dry-run`: exit 0,
spool and package match; nothing was sent.

`p1s-petg/cofab.json` is the same job for the P1S: `cofab slice` exit 0, **0.88 h, 18.7 g**.
`cofab send --dry-run` exit 1: the P1S had black PLA on its external spool, not PETG. Not sent.
The job's colour is the X1C's green; slice again with the real PETG spool's colour once one is loaded.

`x2d-petg/cofab.json` is the same job for the X2D, green PETG in AMS slot 3 (92 g left in the ledger):
`cofab slice` exit 0, **0.75 h, 18.6 g**; `cofab send --dry-run` exit 0. Sent to the X2D 2026-12-21 on the owner's word that the bed was clear
(run record in `x2d-petg/x2d/print-run.json`, kept local). Outcome (owner,
2026-12-21, recorded with `cofab outcome`): printed fine and the parts fit, but the hinges were a
bit loose and the uprights kept falling off.

`x2d-petg-base-r2/cofab.json` slices `base-only.assemble`, the tightened base alone, for the X2D in
the same green PETG: `cofab slice` exit 0, **0.56 h, 14.2 g**; `cofab send --dry-run` exit 0. Sent to the X2D 2026-12-21 on the owner's word that the bed was clear
(`cofab send` exit 0; run record kept local). Outcome and hinge fit: not recorded yet.

## Unproven

- The tightened clips (4.0 mouth, r2.65 bore) are not printed. A 0.5 mm spring per lip is more than
  the sampler's proven 0.3: the snap-in will be stiffer and a lip could whiten or crack.
- The first print showed the parts fit; the owner has not yet reported on the stops' angle, the
  channel and sill with the real iron, or the balance.
- The uprights swing freely (0.15 radial). Nothing holds them folded for carrying; a rubber band or
  the iron's case has to.
- The stops only bear on 3.9 x 6 mm a side. Fine for a 28 g iron; a hard knock toward you could pop
  a pin out of its ring (it snaps back in).
- Heat: no thermal model. The claim is only geometric: no plastic within 15 mm of the sleeve, and
  none above it. PETG softens near 80 C; do not rest the tip on the base.
- A drop of solder landing on a rail will mark it.
- Every figure that depends on the estimates above (balance, sill, which way up).
