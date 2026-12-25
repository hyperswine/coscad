# Enamel wire winder

A spindle that turns in a headstock, driven by a TT gear motor or a hand crank, with a post 75 mm
away for the supply spool. Drawn 2026-12-24. The first set was printed on the X2D (owner, 2026-12-25: it winds, the fits are loose, and a coil wound on the bare arbor does not come off). The TT
motor sizes are the usual catalogue ones, not measured: check yours before printing `motor_block`.

![motor build](winder-motor.png)
![crank build](winder-crank.png)

Everything is in `winder.coscad`; `main` shows the motor build (`with_crank` is the other).
To export one part, set `main` to its name and run `coscad stl`. `plate_rest` is every part but the
spindle laid out for one bed (job `rest/`); `plate_spindle` is the spindle alone (job `spindle/`),
because a standing threaded part gets its own job.

| part | what it does | print |
|---|---|---|
| `base` | plate, headstock with the 12.4 mm bore, 10 mm spool post on a 28 mm seat, four screw holes | as it stands |
| `spindle_print` | 14 mm hex, 12 mm journal with a pin groove, key hex, 8 mm arbor threaded for 44 mm | upright, hex down; one-layer disc to trim off |
| `flange` | keyed disc with the start slot and hook hole | flat |
| `nut` | disc and hex nut in one, clamps the former | disc down |
| `crank` | 30 mm throw, 14 mm hex socket | socket down |
| `coupler` | 14 mm hex socket to the TT shaft | hex socket down |
| `motor_block` | channel for the TT motor, tongue into the base | as it stands |
| `former_print` x 2 | half of the split former, with tie grooves | split face down |
| `cone` x 2 | centres the spool on the post | wide end down |
| `pin_print` x 2 | 3.8 mm with a flat; an M4 bolt or a nail also fits | lying on the flat |

## Taking a coil off (added 2026-12-25, not printed yet)

![split former and spool cones](winder-former.png)

Wire wound straight onto the threaded arbor cannot be taken off. `former_half` (two) is a split
sleeve that goes between the flange and the nut: wind on it, unscrew the nut, slide former and
coil off together, push the halves towards each other and lift them out. Tie the coil through the
two grooves in each half first. `former_r` (8) and `former_l` (30) set the coil's inner radius and
length. Seen from the nut end, turn the spindle anticlockwise: the wire's drag then tightens the nut.

`cone` (two) centres the supply spool on the 10 mm post: one on the seat point up, one on top point
down, for spool holes from 13 to 29 mm. `plate_extras` is both halves and both cones on one bed.

## Rev 2 fits (2026-12-25, not printed yet)

Owner after the first print: the crank, the motor coupler's hex and the nut were loose; the pin
was right first time and stays. `plate_refit` is the three reprinted for the spindle as it is:
hex sockets 0.1 a flat (was 0.2) with a 0.8 mm lead-in, nut thread 0.22 radial and 0.10 a flank
(was 0.35 and 0.18). In the model the sockets clear the hex and the nut still has a free position
on the thread. Neither number is proven on a printer.

## Putting it together

1. Push the spindle through the headstock from the left, thread end first. Drop a pin into the
   hole on top of the headstock: it sits in the journal's groove and stops the spindle sliding
   (about 0.25 mm each way). A drop of oil goes in the small hole beside it.
2. Slide the flange onto the key hex, then the former (a bobbin, tube or bolt-on jig with an
   8.4 mm or larger hole, 12 to 56 mm long), then screw the nut up against it. The former and nut
   are what hold the flange on.
3. **Crank:** push the crank onto the hex. **Motor:** put the coupler on the motor shaft, stand
   the motor in the block's channel with a zip tie through the slot underneath, slide the block's
   tongue into the base until the coupler is on the hex, and push the second pin through the
   side of the headstock.
4. Put the spool on the post, lead the wire across, tuck its end through the flange's slot and
   hook it through the hole. Hold the base down with screws through the corner holes, or a clamp.

The drive is a plain 14 mm hex, so anything with a 14 mm socket turns it.

## Checked in the model

- No two parts overlap in place, in either build (every pair intersected).
- The pin clears the groove at rest and stops the spindle at 0.5 mm either way.
- The nut meets the thread with no interference when in phase.

## Not known yet

- Every fit is borrowed from other prints (see the header of `winder.coscad`); none is proven here.
- The spindle is 102 mm tall on a 16 mm foot: print it slowly. A tall narrow print came off the
  P1S bed at 50 mm on 2026-12-24.
- A TT motor at 6 V turns about 200 rpm with no load. There is no turn counter and no wire guide:
  the wire is laid by hand.
- The post has no brake, so the spool can overrun when the spindle stops.

## Print status

- 2026-12-24: `rest/` sent to the X2D in PLA Pure (7.2 h, 119 g).
- **Next (owner, 2026-12-24): print `spindle/` on the X2D after the main bed finishes.** It is
  sliced (1.1 h, 9 g) and not sent; it needs the bed cleared first. Known risks: standing threaded
  parts have failed twice on the X2D in PLA Pure, and the thread's layers (58 mm up) are as short
  as 3.9 s against the filament's 8 s.
