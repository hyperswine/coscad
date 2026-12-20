# Clutch gearbox (draft 0, 2026-12-20)

A three-gear spur train with a dog clutch on its input, all printed: seven parts, no screws, pins,
springs or bearings. Turn the knob; with the clutch in, the output gear turns at half speed. Lift
the fork's tab and the knob spins freely while the gears stand still.

![engaged, from the front](gearbox-engaged_asm.png)

| Part | File | What it is |
|---|---|---|
| Base | `base.coscad` | 146 x 78 plate, three slotted snap posts (r 5) for the gears, an 8 mm square guide post for the fork |
| Gear A | `gear-a.coscad` | Input, 20 teeth, six clutch dogs on its top face |
| Gear B | `gear-b.coscad` | Idler, 25 teeth |
| Gear C | `gear-c.coscad` | Output, 40 teeth, a peg to show it turning |
| Collar | `collar.coscad` | Slides on the knob's hex boss; six dogs underneath, a groove for the fork |
| Knob | `knob.coscad` | Knurled r 20 disc on a hex boss; snaps onto post A |
| Fork | `fork.coscad` | Half ring in the collar's groove, slides on the guide post, clicks into two notches |

Module 1.5, 20 degree teeth, 8 mm face. Ratio A to C is 2:1 (B only reverses and carries).

## How it works

- The knob turns the collar through the hex (0.2 per flat). Fork down: the collar's dogs sit between
  gear A's (12 degrees of play, 0.2 axial clearance) and drive it. Fork up 3 mm: the dogs clear by 0.7.
- Gear A is held down by the knob's boss, 0.3 above its hub. The collar is held between gear A's dogs and
  the knob's disc, and carries the fork.
- The fork's hub has a 1.6 mm finger with a 0.6 bump; the guide post has two V notches 3 mm apart.
- Shift with the knob still, or turned slowly: square dogs only drop in when they line up.

## Assembly

1. Gears B and C onto their posts, pressed down until the lips click into their counterbores.
2. Gear A onto post A, dogs up.
3. Put the fork's half ring into the collar's groove (collar dogs down), and lower both together: the
   fork onto the guide post, the collar over post A.
4. The knob over post A, its boss through the collar's hex, pressed down until post A's lip clicks.

## Fits used

| Fit | Value | From |
|---|---|---|
| Gear bores on r 5 posts | r 5.15 | proven, GT2 belt crank |
| Hex boss in collar | 0.2 per flat | proven, GT2 belt crank |
| Gear centre distance | pitch + 0.4 (0.31 mm backlash at the pitch line) | new |
| Fork in groove | 0.23 min, the collar spins against it | new |
| Snap lips | 0.6 over the bore, 1.6 slit, r 3 hollow post | new (the launcher's lip, smaller) |
| Detent | 0.6 bump on a 1.6 x 10 finger, 0.9 deep notches | new |

## Checked

- `coscad check gearbox-engaged.assemble` and `gearbox-free.assemble`: 0 overlaps; warnings only for the
  knob bore (0.15, the proven fit) and the gear backlash (0.143 and 0.147).
- `coscad analyze gears mesh/mesh-ab.json` and `mesh/mesh-bc.json`: verdict ok, no overlap over a tooth,
  always at least one tooth pair in contact, Lewis safety about 10 at 300 N mm on the knob.
- Every part is one body. `print/`: all seven on one P1S bed, `next --strict` exit 0, 2.81 h, 73 g
  PLA, no supports.

## Not known

The bed was sent to the P1S on 2026-12-20 (black PLA+); no result is recorded yet. The new fits above are guesses: the snap lips (the short B and C posts flex about
1.6% in PLA), the detent's force, and whether the fork drags on the spinning collar.

## In use (snapshots)

`use/*.assemble` pose the same parts at six moments, and `clutch-gearbox.use.json` gives each a
title and text. `coscad site` renders them under the build's steps (REFERENCE, "Use snapshots on a
build page"); the pictures here are those renders.

| | | |
|---|---|---|
| ![1](use/1-clutch-in.png) 1. Clutch in | ![2](use/2-driving.png) 2. Turn the knob: a quarter turn in, an eighth out | ![3](use/3-fork-up.png) 3. Lift the fork |
| ![4](use/4-knob-free.png) 4. The knob turns alone | ![5](use/5-clutch-in-again.png) 5. Line the teeth up, fork down | ![6](use/6-driving-again.png) 6. Drive on |

`coscad check` on each: 0 overlaps, the gears in mesh at every angle. A seventh pose, knob at 180
degrees with the fork down, does overlap (207 mm3, collar on gear A): the teeth sit on the teeth,
which is why snapshot 5 turns the knob on 30 degrees first.

## Build plan

`clutch-gearbox.assemble` is the plan for the manual's builds page: five steps. Two stand-ins, because
the planner cannot flex a part: `plan-base.coscad` (no snap lips) and `plan-fork.coscad` (no detent
bump). The collar and fork are one unit, `shifter.assemble`, since the fork has to be in the collar's
groove before either goes on.
