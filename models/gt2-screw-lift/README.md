# GT2 screw lift (2026-12-05)

A 145 mm platform raised by three printed lead screws. One GT2 belt keeps the screws in step and an
SG90 servo drives it. The belt is the 540 mm loop of [the belt crank](../gt2-belt-crank/README.md),
and the threads, posts, tensioner and tooth outline are that build's, as printed.

**Printed, not yet assembled.** Both plates printed on the X1C in white PLA: the base on 2026-12-05 (sent 19:59) and the parts on 2026-12-06 (sent 14:49, finished with no errors by 21:08). Those two plates hold every printed piece.

![assembled](preview.png)

![platform removed](preview-open.png)

## How it works

Seen from above the belt runs round a square, 119 mm between axles:

- a **screw** stands at three corners. Each is one piece: a 30-tooth pulley, a plain collar and a
  four-start thread. It turns on a 10 mm post of the base;
- the **servo** sits under the fourth corner with a 90-tooth pulley pressed on its spline;
- a smooth **idler** on the belt crank's screw tensioner pushes the left side outwards.

The platform has a threaded boss at each screw corner. Turning the servo half a turn moves 45 teeth
of belt, which turns every screw 1.5 turns, and the thread lifts 12 mm a turn: **18 mm of lift for
180 degrees of servo**. Lowered, the platform's top is 68.6 mm above the table; raised, 86.6 mm. The
screw tips stand up to 22 mm above the platform at its corners when it is lowered.

Two **guide rods** stand on the base and the platform slides on them, so the screws only set its
height (see Guide rods below).

Because all three screws take their turn from the same belt, the platform stays as level as it was
set. It is set one belt tooth at a time: one tooth on a screw is 0.4 mm of height at that corner.

## Guide rods

Two 12 mm rods are printed upright as part of the base, at the middle of the front and right sides,
6 mm inside the belt. Each is a cantilever from a foot on the frame up to 88 mm, 1.4 mm above
the platform's top at full lift. The platform carries a 25 mm long bushing for each, hanging under
the plate, so nothing new stands above the platform except the rod tips (19 mm when lowered).

- **Front bushing: the printed stand-in for a linear ball bearing.** A printed recirculating-ball
  bearing is not practical at this size: the balls and their tracks would be a few layers each.
  What works in print is a fluted plain bearing. The bore touches the rod on six lands about
  2 mm wide, 0.15 mm clear of the rod, with flutes 1.6 mm deep between them. The narrow lands keep
  the rubbing area small, and the flutes hold grease and swallow whatever the printer leaves in the
  bore. This bushing fixes the platform's position.
- **Right bushing: a slot.** Its bore is 0.15 mm clear across and 1.6 mm longer along the line
  between the two rods. It stops the platform turning about the front rod and cannot bind if the
  rod spacing prints a little off.

The platform threads are 0.35 mm clear radially, more than the bushings, so the rods guide and the
screws lift. A little dry PTFE or silicone grease on the rods helps; PLA on PLA is otherwise about
0.3 friction.

## Assumptions

- **The servo is a standard SG90 with about 180 degrees of travel**, the kind used in the SG90 rack
  and the first lift. That is why the thread is steep and the pulleys step up 3:1. A continuous
  rotation servo of the same size fits the same socket and would use the whole 22 mm of thread, but
  it would be fast and weak with this thread; a single-start screw (`starts = 1`, 3 mm a turn) suits it
  better. `starts` in [lift.coscad](lift.coscad) only sets `lead`; the thread and nut cutter lines repeat
  four times and need the same change.
- **One belt.** This uses the belt that is now on the belt crank.
- **Servo height.** The socket and the stand-in servo are the SG90 rack's (rev 4). Where the pulley
  ends up above the table depends on the servo's real height, which that build left uncertain by a
  few millimetres. So the drive pulley's belt track is 13 mm for a 6 mm belt, and the three screw
  pulleys (7 mm tracks, printed in one piece with the base posts' height) guide the belt. The belt
  stays in the drive track if the servo's boss is anywhere from 2.3 mm higher to 4.7 mm lower than
  the stand-in.

## Parts (10 printed pieces, 8 different)

| part | what it is |
|---|---|
| base | open frame 204 x 145 mm, 16 mm deep, with three 37.5 mm columns carrying the posts, two 12 mm guide rods 88 mm tall, the servo socket, and the tensioner's rails and end wall |
| 3 screws | 30-tooth pulley + 9 mm collar + 32 mm of four-start thread, 52 mm tall |
| drive pulley | 90 teeth, 4.95 mm spline socket underneath, counterbore for the servo's horn screw |
| idler | plain 22 mm roller, 12 mm tall, no flanges |
| carriage, tension screw, square nut | the belt crank's tensioner, taller, with 7 mm of travel either way |
| platform | 145 x 145 mm, a 3 mm plate on 7 mm ribs, three threaded bosses, two 25 mm guide bushings |

Bought: one SG90 with its horn screw, and the belt, which is the belt crank's, so it moves over from that build. Also needed: whatever drives the servo (5 V and a PWM signal: a servo tester or a microcontroller), and optionally a little dry PTFE or silicone grease for the rods.

## The belt path

Computed from the pitch circles (screws r9.549, drive r28.648, idler carrying the pitch line at r12):

| | |
|---|---|
| path with the idler at its nominal place | 540.0 mm |
| tensioner fully slack / fully tight | 5.5 mm short / 6.9 mm long |
| path with the idler left out | 527.8 mm, so the belt goes on with 12 mm to spare |
| teeth in mesh | 7.5 on two screws, 5.2 on the screw next to the idler, 16 on the drive pulley |

Five teeth is under the usual six-tooth rule. The load on that pulley is a third of what a 0.18 N m
servo can put into the belt, a newton or two, so it is accepted here and listed below as unproven.

## Fits

All taken from builds that printed and worked; none is new except where marked.

| fit | value | from |
|---|---|---|
| lead screw and platform thread | root r3.05, crest r4.0, ridges 3 mm apart, depth 0.95; cutter +0.35 radial, +0.18 per flank | belt crank section, **new as four starts (12 mm a turn)** |
| tension screw and nut | the same thread, single start; 36 mm screw | belt crank (29 mm there) |
| screw and idler bores on posts | 10 mm post, bore r5.15, 0.5 mm lead-in | belt crank |
| carriage in rails | 45 degree dovetail, 0.3 mm horizontal, 0.25 over the floor | belt crank |
| square nut in pocket | 14 x 14 x 8, 0.3 per side | belt crank |
| GT2 grooves | outer r = pitch r - 0.254; round bottom r0.6, 0.8 deep, 1.4 wide | belt crank (90 teeth there; **30 teeth is new**) |
| smooth idler | r10.986 = pitch r12 - 0.254 - 0.76 | belt crank (r27.6 there) |
| servo spline socket | 4.95 mm, 0.42 chamfer, 4.4 deep | SG90 rack rev 2 (through bore there) |
| guide bushings on rods | 12 mm rod, lands at r6.15 (0.15 radial), 0.85 mm lead-in both ends | the post clearance, **new as a slide and at 12 mm** |
| servo pocket | 12.8 x 23.4 with six r0.65 crush ribs, cable slot at the shaft end | SG90 rack rev 4, in a thicker shell |

In the model the platform thread turns freely on the screw over 32 degrees of screw angle, which is
1.07 mm of axial play: the same play the single-start thread has, since the section is the same.
The platform's weight keeps it on one flank.

## Assembly

1. Press the servo into its socket, shaft over the corner, lead out through the slot at the back.
   Centre it electrically, then take the power off.
2. Slide the carriage into the rails from the inside of the frame, nut pocket towards the end wall.
   Drop the nut in, lay the tension screw in the wall notch and turn it a few turns into the nut.
   Leave the carriage at the inner end.
3. Press the drive pulley onto the servo's spline and fit the horn screw down its counterbore.
4. Lower the three screws onto their posts with the belt round them and the drive pulley, teeth
   inwards. There is 12 mm of slack at this point.
5. Pull the left side of the belt outwards past the idler post and drop the idler on.
6. Lower the platform over the two rods until its bosses stand on the three screw tips, and turn the drive pulley by hand so all
   three threads pick up together. Wind it down until it rests on the collars.
7. Level: if one corner is high or low, lift the belt off that screw's teeth (it is slack enough
   until tensioned), turn that screw a tooth or two, and put the belt back.
8. Tighten the belt with the knob until a light press on a long side moves it about 5 mm. Keep it
   light: every newton of belt tension is friction the servo has to overcome three times over.
9. With the platform resting on the collars, that is the servo's low end. Command small moves first.
   The collars are a hard stop going down; nothing but 4 mm of spare thread stops it going up.

The screws are held on their posts by weight alone. Driving the platform down onto the collars
lifts the screws off their posts instead of stalling the servo.

## Print

PLA, 0.2 mm layers, 4 walls, 25 % gyroid, no supports. Two plates, both from `lift.coscad`:

```
sol models/print.sol slice gt2-screw-lift/base  --printer x1c --colour "#FFFFFF"
sol models/print.sol slice gt2-screw-lift/parts --printer x1c --colour "#FFFFFF"
```

| plate | footprint | time | PLA | note |
|---|---|---|---|---|
| `base/` ([picture](plate-base.png)) | 204 x 145 mm, 88 tall | 3.16 h | 108 g | printed on the X1C 2026-12-05 (107.8 g used) |
| `parts/` ([picture](plate-parts.png)) | 219 x 192 mm | 4.77 h | 162 g | printed on the X1C 2026-12-06 (162.2 g used) |

The platform prints top face down, so its top gets the bed's finish. Screws print pulley down,
the tension screw knob down, the nut flat. Corners have modelled 0.2 mm mouse ears; the slicer's
brim is off.

## Checked in the model

With the kernel, as intersections of the placed parts:

- The base against the carriage at both ends of its travel and in the middle: no overlap. Shifted
  0.35 mm sideways the carriage does collide, so the 0.3 mm gap is there.
- The base against the screws, the drive pulley against the base, the servo, the carriage and the
  idler (carriage at its inner end): no overlap.
- The platform, lowered and at full lift, against everything else (base with its rods, servo,
  drive pulley, carriage, idler, belt): no overlap. It clears the drive pulley's top by 4.8 mm.
- The stand-in belt against the base, carriage and servo: no overlap.
- The tension screw at both ends of the travel: it touches only where the knob bears on the wall.
- The guidance is real: the platform collides with a rod when shifted 0.2 mm in x or in y, or
  turned 0.3 degrees about the front rod.
- Platform thread against screw thread: a 32 degree window with no overlap, as above.

## Not checked

- **Nothing is assembled or tried yet** (both plates are printed). In particular the four-start thread
  (the section is proven; the 28.6 degree helix is not), the 30-tooth pulleys, and five teeth in mesh at one screw.
- **The guide rods.** 88 mm rods printed upright are new here. Their layer lines run across the
  slide, the rods may lean a little, and a 12 mm rod snaps across its layers if knocked sideways.
  Whether 0.15 mm on six lands slides freely or sticks is not known until printed; if it sticks,
  raise `rod_gap`. Rubbing on the rods also adds to what the servo must overcome.
- **Whether an SG90 can lift anything.** By hand calculation, with 0.3 friction and a servo good for
  0.12 N m, the belt, post and thread friction use up most of the torque and the useful load comes
  out at a few hundred grams. That is an estimate with guessed friction, not a measurement, and no
  stress analysis was run. If it stalls: slacken the belt first, then try `starts = 3`.
- **It is not self-locking.** At 12 mm a turn a load can turn the screws back. A powered servo
  holds its position; with the power off a heavy load may sink.
- The servo's height (see Assumptions) and whether the horn screw is long enough to reach through
  the 2 mm web under the counterbore.
- The side load of the belt on the servo's shaft. It is small if the belt is kept light, but the
  drive pulley has no bearing of its own.
- The belt's length is the listing's, not measured; the tensioner's 12 mm of range is the allowance.
- Wobble: each screw can tilt about half a degree either way in its 17 mm bore. The rods are
  there to take that out of the platform, which was the first lift's fault, but it has not been tried.
- The mouse ears were not looked at in the sliced first layer.
