# Cowl cover (draft 0, 2026-12-18)

A fold-up leaf guard for the tray between the windscreen and the bonnet of a 2026 Yaris Cross, where
leaves and gumnuts collect round the vents and wiper roots. **For a parked car only: it covers the cabin
air intake and the wipers, so it comes off before driving.**

**Nothing here is measured.** Every car dimension is a guess from one photograph. Print two panels,
try them on the car, then change the numbers below.

![three panels, outer face down, flaps unfolded, one foot in](cover3_asm.png)

| Part | File | What it is |
|---|---|---|
| Panel | `panel.coscad` | 2 mm plate, 240 deep, 170 wide at the glass and 187 at the bonnet. Pins on the left edge, clips on the right, pins on the glass edge. Two channels underneath for feet |
| Flap | `flap.coscad` | 160 x 57 strip that clips to a panel's glass edge, hangs down and rests on the windscreen. Folds flat under the panel |
| Foot | `foot.coscad` | Slides into a channel, anywhere along it, and stands on the tray. 40 tall |

- The hinge is the C-clip snap hinge of [the joint sampler](../joint-sampler/README.md), same pin, ring
  and mouth. The knuckles are shorter so the next panel's plate can fold over them.
- A row of eight is about 1.4 m wide. `cover3.assemble` is three of them; `coscad check` finds 0.2 mm
  clear in every hinge and no overlaps.
- Two panels fold underside to underside to about 12 degrees short of flat (the channels and ribs meet).
  The clips also pull straight off, so the row can come apart into a stack.
- Each panel sits 1.3 mm lower than the one on its left on the car (the ring is centred 1.3 above the pin).
- Mass in PETG: panel about 125 g, flap 25 g, foot 24 g. Eight panels with flaps: about 1.2 kg.
- The bonnet edge rests on paint: put stick-on felt under it.
- Heat: a dark cover on glass in summer sun gets close to where PETG softens. Untested here.

## The guesses, and where to change them

| Guess | Where | Now |
|---|---|---|
| Glass to bonnet, plus overlap both ends | `panel.coscad` `depth` | 240 (the bed's limit; a deeper cover needs two rows) |
| Panel width | `wg` (half, at the glass) | 85 |
| How much the windscreen's base bows | `tn` (tan of half the angle between a panel's edges) and the two `rotz` angles | 4 degrees a panel: 96 mm of bow over 1.4 m |
| Gap from the panel's glass edge down to the glass | `flap.coscad` `len` | 60 |
| Panel underside to the tray | `foot.coscad` `h` | 40 |

## Trial set, 2026-12-20

Two panels (X2D, green PETG) with flaps and feet (X1C) printed and assembled well (owner, 2026-12-20).
This is a bench result: the fit on the car is not reported yet.

Not drawn yet: end panels for the tapering corners, anything round the wiper arms or washer jets, and a
hook under the bonnet's edge against wind.

Found while trying to write a build plan (2026-12-24): a foot can only enter a channel from the
glass end. The cross rib `rib_b` crosses both channels' lines 28 mm past their bonnet ends and the
foot is 30 mm long, so the bonnet end is blocked. "Anywhere along it" above holds once it is in.
There is no build plan in the manual: the planner treats the hinged row as rigid, so its steps
carry false "would tip over" warnings and it cannot add the feet.
