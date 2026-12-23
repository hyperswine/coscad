# GT2 screw lift (2026-12-05)

A 145 mm platform raised by three printed lead screws. One GT2 belt keeps the screws in step and an
SG90 servo drives it. The belt is the 540 mm loop of [the belt crank](../gt2-belt-crank/README.md),
and the threads, posts, tensioner and tooth outline are that build's, as printed.

**Printed, not yet assembled.** Both plates printed on the X1C in white PLA: the base on 2026-12-05 (sent 19:59) and the parts on 2026-12-06 (sent 14:49, finished with no errors by 21:08). **Revision 2** (2026-12-06, see Drive pulley support) changes two of those parts, the platform and the drive pulley. Both printed on 2026-12-07 as two jobs, the platform on the X2D and the drive pulley on the A1 (see Print); they are not fitted yet. The pictures show revision 2.

![assembled](preview.png)

![platform removed](preview-open.png)

## How it works

Seen from above the belt runs round a square, 119 mm between axles:

- a **screw** stands at three corners. Each is one piece: a 30-tooth pulley, a plain collar and a
  four-start thread. It turns on a 10 mm post of the base;
- the **servo** sits under the fourth corner with a 90-tooth pulley pressed on its spline. A tube
  on top of the pulley runs in a bushing in the platform, which keeps the pulley upright;
- a smooth **idler** on the belt crank's screw tensioner pushes the left side outwards.

The platform has a threaded boss at each screw corner. Turning the servo half a turn moves 45 teeth
of belt, which turns every screw 1.5 turns, and the thread lifts 12 mm a turn: **18 mm of lift for
180 degrees of servo**. Lowered, the platform's top is 68.6 mm above the table; raised, 86.6 mm.
When it is lowered, the screw tips stand up to 22 mm above the platform at its corners, and the
drive pulley's tube 18.4 mm at the fourth corner.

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

## Drive pulley support (revision 2, 2026-12-06)

In the first version the drive pulley stood on the servo's spline alone, 17 mm tall, with the
belt pulling it inwards and only the servo's shaft to keep it upright. Revision 2 holds its top
from the platform:

- **A tube on the pulley.** A 12 mm tube rises from the pulley's top face to 87 mm above the
  table, 1 mm below the guide rods' tops. Its 7 mm bore runs down to the counterbore for the
  servo's horn screw, so the screw goes in down the tube.
- **A bushing in the platform.** The platform's fourth corner, over the servo, has no screw. It now
  has a 12 mm long bushing on the diagonal rib, 0.4 mm clear of the tube all round, with a 1 mm
  lead-in at the bottom. The guide rods hold the platform in place, so the bushing holds the top
  of the tube. As the platform rises the bushing slides up the tube. At full lift the tube's top is
  0.4 mm above the platform.

**What it does.** The pulley can lean only until the tube meets the bushing: about 0.6° with the
platform lowered and 0.4° at full lift. That is the 0.4 mm clearance over the 36 to 54 mm from the
servo's top to the bushing's top.

**What it does not do.** It does not take the belt's pull off the servo's shaft. The belt runs only
11 mm above the servo's top, against 36 to 54 mm up to the bushing. So once the tube touches, the
bushing takes about a fifth to a third of the belt's sideways pull, and the shaft takes the rest as
a straight sideways push. What the shaft no longer has to do is stop the pulley tipping over.

Over the servo-height range of the Assumptions (2.3 mm higher to 4.7 mm lower than the stand-in),
the tube stays in the bushing at full lift, and the pulley's top face clears the bushing's
underside with the platform lowered. If the tube rubs or binds in the bushing, raise `stub_gap` in
[lift.coscad](lift.coscad).

The new pulley does not fit under the first platform, because its tube needs the bushing, so the
two are printed together on `v2/`. The first pulley does fit under the new platform. Every other
part of the first parts plate is unchanged.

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
  the stand-in. Over the same range the drive pulley's tube stays in the platform's bushing.

## Parts (10 printed pieces, 8 different)

| part | what it is |
|---|---|
| base | open frame 204 x 145 mm, 16 mm deep, with three 37.5 mm columns carrying the posts, two 12 mm guide rods 88 mm tall, the servo socket, and the tensioner's rails and end wall |
| 3 screws | 30-tooth pulley + 9 mm collar + 32 mm of four-start thread, 52 mm tall |
| drive pulley | 90 teeth, 4.95 mm spline socket underneath, and a 12 mm tube on top, 33 mm tall, that runs in the platform's bushing; the horn screw goes down the tube's 7 mm bore to its counterbore |
| idler | plain 22 mm roller, 12 mm tall, no flanges |
| carriage, tension screw, square nut | the belt crank's tensioner, taller, with 7 mm of travel either way |
| platform | 145 x 145 mm, a 3 mm plate on 7 mm ribs, three threaded bosses, two 25 mm guide bushings, and a 12 mm bushing for the drive pulley's tube |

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
| drive pulley's tube in the platform's bushing | 12 mm tube, bore r6.4 (0.4 radial), 1 mm lead-in at the bottom, 0.6 mm chamfer at the top | **new** (revision 2) |

In the model the platform thread turns freely on the screw over 32 degrees of screw angle, which is
1.07 mm of axial play: the same play the single-start thread has, since the section is the same.
The platform's weight keeps it on one flank.

## Assembly

1. Press the servo into its socket, shaft over the corner, lead out through the slot at the back.
   Centre it electrically, then take the power off.
2. Slide the carriage into the rails from the inside of the frame, nut pocket towards the end wall.
   Drop the nut in, lay the tension screw in the wall notch and turn it a few turns into the nut.
   Leave the carriage at the inner end.
3. Press the drive pulley onto the servo's spline. Drop the horn screw down the tube and drive it
   into the counterbore 44 mm down. That needs a screwdriver whose shaft is under 7 mm across and at
   least 45 mm long; a magnetic tip helps.
4. Lower the three screws onto their posts with the belt round them and the drive pulley, teeth
   inwards. There is 12 mm of slack at this point.
5. Pull the left side of the belt outwards past the idler post and drop the idler on.
6. Lower the platform over the two rods until its bosses stand on the three screw tips. Turn the
   drive pulley by hand so all three threads pick up together, and wind the platform down until it
   rests on the collars. The tube enters its bushing in the first 2 mm of that; the rods are
   already 12 mm into theirs, so they line it up.
7. Level: if one corner is high or low, lift the belt off that screw's teeth (it is slack enough
   until tensioned), turn that screw a tooth or two, and put the belt back.
8. Tighten the belt with the knob until a light press on a long side moves it about 5 mm. Keep it
   light: every newton of belt tension is friction the servo has to overcome three times over.
9. With the platform resting on the collars, that is the servo's low end. Command small moves first.
   The collars are a hard stop going down; nothing but 4 mm of spare thread stops it going up.

The screws are held on their posts by weight alone. Driving the platform down onto the collars
lifts the screws off their posts instead of stalling the servo.

## Print

PLA, 0.2 mm layers, 4 walls, 25 % gyroid, no supports. Three plates, all from `lift.coscad`.
`v2/` holds the two revision 2 parts that replace the platform and drive pulley of `parts/`:

```
cofab slice gt2-screw-lift/base  --printer x1c --colour "#FFFFFF"
cofab slice gt2-screw-lift/parts --printer x1c --colour "#FFFFFF"
cofab slice gt2-screw-lift/v2    --printer p1s --colour "#FFFFFF"
```

| plate | footprint | time | PLA | note |
|---|---|---|---|---|
| `base/` ([picture](plate-base.png)) | 204 x 145 mm, 88 tall | 3.16 h | 108 g | printed on the X1C 2026-12-05 (107.8 g used) |
| `parts/` ([picture](plate-parts.png)) | 219 x 192 mm | 4.77 h | 162 g | printed on the X1C 2026-12-06 (162.2 g used); its platform and drive pulley are revision 1 |
| `v2/` ([picture](plate-v2.png)) | 225 x 157 mm, 50 tall | 3.36 h | 121 g | revision 2 platform and drive pulley; sliced for the P1S 2026-12-06, not printed (the two jobs below were printed instead) |
| `v2-platform/` | the revision 2 platform alone | | 90 g | printed on the X2D 2026-12-07 in green PLA, with a 30-minute fan cool-down; all 125 layers, no errors |
| `v2-pulley/` | the revision 2 drive pulley alone | | 27 g | printed on the A1 2026-12-07 in white PLA. The first send (00:53) shows as failed at layer 0: the owner cancelled it at the printer, then restarted it there, and it printed well |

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
  drive pulley, carriage, idler, belt): no overlap. It cleared the first drive pulley's top by
  4.8 mm; revision 2's bushing hangs 2 mm lower (see below).
- The stand-in belt against the base, carriage and servo: no overlap.
- The tension screw at both ends of the travel: it touches only where the knob bears on the wall.
- The guidance is real: the platform collides with a rod when shifted 0.2 mm in x or in y, or
  turned 0.3 degrees about the front rod.
- Platform thread against screw thread: a 32 degree window with no overlap, as above.

Revision 2, the same way:

- The new platform against the new drive pulley, lowered and at full lift: no overlap. Shifted
  0.45 mm in x the platform touches the tube at both heights; shifted 0.35 mm in y it does not. So
  the 0.4 mm clearance is there.
- Lowered a further 2.6 mm the platform still clears the pulley; 3.0 mm and they overlap. So the
  bushing's underside is 2.6 to 3.0 mm above the pulley's top face.
- The new drive pulley against the base, servo, carriage and idler: no overlap. The new platform
  lowered against the base, servo, belt, carriage and idler, and at full lift against the base: no
  overlap.
- With the servo 2.3 mm higher than the stand-in and the platform lowered: still clear. With it
  4.7 mm lower and the platform at full lift: clear, and the tube is still in the bushing (shifted
  0.45 mm, the platform touches it).
- The pulley against the stand-in belt overlaps by 85.8 mm³, the same as revision 1's: that is the
  stand-in's teeth, not a fault.

## Not checked

- **Nothing is assembled or tried yet** (the first two plates are printed). In particular the four-start thread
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
- **Revision 2 is printed but not fitted.** The tube runs freely only if the servo socket, the rods and the
  bushing all print where the model puts them, within the tube's 0.4 mm clearance. If it rubs or
  binds, raise `stub_gap`.
- The side load of the belt on the servo's shaft. Revision 2 stops the pulley leaning, but the
  shaft still carries most of the belt's sideways pull (see Drive pulley support). It is small if
  the belt is kept light, and the pulley has no bearing of its own.
- The belt's length is the listing's, not measured; the tensioner's 12 mm of range is the allowance.
- Wobble: each screw can tilt about half a degree either way in its 17 mm bore. The rods are
  there to take that out of the platform, which was the first lift's fault, but it has not been tried.
- The mouse ears were not looked at in the sliced first layer.

## Tall version (2026-12-08)

The owner reports that the revision 2 lift seems to be working (2026-12-08) and asked for a version
about 20 cm high. It is `lift-tall.coscad`, a copy of `lift.coscad` with these changes:

| | Lift | Tall |
|---|---|---|
| Overall height | 90 mm | 198.6 mm |
| Thread on the screws | 32 mm | 140 mm |
| Screw, as printed | 52 mm | 160 mm |
| Platform travel | 18 mm | 126 mm |
| Guide rods | 88 mm, part of the base | 196 mm, separate, 18 mm foot in a socket in the base |
| Drive pulley's tube | to 87 mm | to 195 mm |

The thread, the pulleys, the post bores and the rods' 12 mm diameter are unchanged, so the tall
screws go on the present base and through the present platform.

**The drive.** The travel is 10.5 screw turns, 3.5 turns of the drive pulley. An SG90 sweeps half
a turn, which is still 18 mm. The whole travel needs a continuous-rotation servo in the same socket
(the FS90R has the SG90's case) or turning by hand.

**Printed so far:** only the three screws and the two rods (`tall/`, plate `plate_tall`), standing,
each with four mouse ears, on the X1C in white PLA: 3.21 h, 68.2 g, 10-minute cool-down. Sent 2026-12-08
at 04:55 (`tall/x1c/print-run.json`); all 980 layers ran with no errors. How the parts came out has not
been reported.

Temperatures the X1C reported (door state not known):

| | End of printing, 08:10 | After the 10-minute cool-down, 08:21 |
|---|---|---|
| Bed | 55 C, heater just off | 39 C |
| Nozzle | 205 C, heater just off | 35 C |
| Chamber | not captured | 34 C |

The X2D's bed, from 34 C, was at room temperature after the same ten minutes
(`../tpu-rail-clip/README.md`); the X1C's bed, from 55 C, was still 15 C or so above it.
 The tall
drive pulley was printed on the X2D in Bambu PLA Pure on 2026-12-08 (`tall-pulley/`, all 792
layers; how it came out has not been reported). The tall base, with the two rod sockets, was
sent to the X2D in the same PLA Pure on 2026-12-08 (`tall-base/`: 204 x 145 mm, 55 mm tall,
3.14 h, 95.5 g, 10-minute cool-down). A platform for the tall version has not been printed.

The PLA Pure spool (X2D AMS slot 4) held 1000 g before the pulley (owner, 2026-12-08); the
ledger was set to 964 g after the pulley's 36 g, before the base.

**Checked in the model:** a seated rod does not overlap the base. Nothing else was re-checked.

**Not yet known:** whether screws 160 mm tall on a 22 mm foot and rods 196 mm tall on an 18 mm foot
print straight; whether the 8 mm screws, with layers across them, stand the load at this length;
whether the rod feet are a good fit in sockets with 0.15 mm radial clearance (no socket exists yet).

## Modular drive for the tall version (2026-12-09)

The owner asked for a drive pulley that can take a hand crank in place of the servo. The tall
pulley printed on 2026-12-08 cannot: its only drive feature is the spline socket. So the pulley is
redrawn in `lift-tall.coscad` and the drive is now five small parts. The base, screws, rods and
platform are unchanged. Printed and assembled since; **the crank slips the belt** (see First
assembly below).

![crank build](tall-crank.png)

| Part | What it is |
|---|---|
| Drive pulley | The same teeth, track and 12 mm tube. Underneath, a hexagonal socket 14 mm across flats, 11 mm deep, roofed by a 45 degree cone. In the top of the tube, a hexagonal socket 7.5 mm across flats, 13 mm deep |
| Servo adapter | A hexagonal plug with the 4.95 mm spline socket and the horn screw's counterbore. It is pressed on the servo and screwed down in the open, then the pulley drops over it |
| Crank pivot | A block the size of the servo's body that presses into the servo's socket in the base, a column, and a round 13.7 mm post. The pulley turns on the post; the socket's six flats are the bearing lands |
| Crank | A 40 mm arm with a hexagonal stem that drops into the top of the tube. It lifts out |
| Handle | A 12 mm peg, 30 mm tall, that screws into the arm (the tension screw's thread) |

Both plugs end in the same cone, and the pulley hangs on it in the socket's roof, so its underside
and the belt track are where they were (sections: [servo](tall-drive-servo-section.png),
[crank](tall-drive-crank-section.png)). The pulley is held down by its weight and the belt, as the
screws are.

**To change drives:** take off the platform and lift the pulley out of the belt. Pull out the
servo with its adapter, or the pivot, press the other into the socket, and put the pulley back.
The crank stays off while the platform goes on.

**Using the crank.** One turn is 36 mm of lift; the full 126 mm is 3.5 turns. With the platform at
the top the arm passes 1.4 mm above it, and nothing else is inside its 48 mm swing.

**A gain for the servo build.** In the one-piece tall pulley the horn screw sat 152 mm down the
tube. Now it goes into the adapter before the pulley is on.

### Build plan (2026-12-11)

`lift-tall-crank.assemble` is the crank build for `coscad plan`, and the manual shows it as
`lift-tall-crank` (12 steps: rods, pivot, pulley, idler, three screws, belt, platform, crank, handle).
`scripts/build-manual.sol` writes its part files from `lift-tall.coscad`. Two stand-ins, because
the planner moves each part in one straight line: the base comes with the tensioner in, and the
platform has plain bores and is shown wound down. The belt is `flexible=yes` (since 2026-12-14): it
has a step of its own, its way in is not checked, and every later part is kept clear of it. The page's introduction
says what to do by hand for each. No servo-build plan is drawn; it differs only in the servo and
adapter going where the pivot is.

### Fits

| Fit | Value | From |
|---|---|---|
| Plug in the pulley's socket | 0.15 mm a flat, 0.4 mm relief in the first 0.6 mm of the socket | The post clearance, **new as a hexagon** |
| Pulley on the cone | 45 degrees, plug cone from r6.85 to r4.5 | **New** |
| Spline socket in the adapter | 4.95 mm, as before, in a wall 4.4 mm thick | SG90 rack |
| Pivot block in the servo socket | 12.4 x 23.0 mm against ribs 12.0 x 22.8 apart: 0.2 and 0.1 mm of crush a side | **New**: the ribs were sized for a servo |
| Crank stem in the tube | 7.2 mm in 7.5 mm across flats | **New** |
| Handle thread | The tension screw's, cutter +0.35 radial | Belt crank |

### Checked in the model

- Pulley on the adapter and on the pivot: seated, they touch and do not overlap. Raised 0.05 mm,
  clear; lowered 0.1 mm, they overlap. So the pulley rests on the cone.
- Play in the hexagon: the pulley turns 2 degrees on the adapter without touching and collides at
  4. On the round pivot it turns freely (tried at 17 degrees).
- Adapter and pulley against the servo: no overlap. Pivot against the belt, the carriage and the
  idler: no overlap. Pivot against the base: 6.7 mm3, all of it the six crush ribs.
- Crank on the pulley: no overlap; shifted 0.2 mm it collides. Crank against the platform at full
  lift, and against everything else lowered and at full lift: no overlap.
- Handle thread in the arm: free over 120 degrees of turn, the play the other threads have.
- New pulley against the base and the platform (lowered, full lift): no overlap; the platform
  shifted 0.45 mm touches the tube, as before.
- The plate holds five separate pieces that do not touch.

### Print

`tall-drive/` (plate `plate_modular`, [picture](plate-tall-drive.png)): all five parts, the crank
stem up and the handle thread up. Sliced for the X2D in PLA Pure on 2026-12-09: 3.14 h, 53.9 g, no
supports. Not sent.

```
cofab slice gt2-screw-lift/tall-drive --printer x2d
```

### Not known

- **It will not hold a load by itself.** The thread is not self-locking, and a crank has no
  servo holding it. The bare platform may stay up on friction; a load may wind it down when the
  handle is let go. A brake or a single-start thread would be the fix; neither is drawn.
- Whether the pivot block is a good press in the socket. If it is too tight, sand the block; if
  it rocks, the belt will lean the pulley.
- The tube when cranking. The hand pushes sideways up to 126 mm above the platform's bushing. By
  hand calculation 5 N there is about 4 MPa across the layers of the 12 mm tube, which is small,
  but a knock is not 5 N. No stress analysis was run.
- The play: 2 to 4 degrees at the pulley in servo mode is 6 to 12 degrees at the screws, 0.2 to 0.4 mm
  of lift when the load reverses. The platform's weight keeps it to one side.
- Whether the 4.4 mm wall of the adapter stands the spline press (the one-piece pulley had far
  more round it).

### First assembly, 2026-12-11: the crank slips the belt

The owner printed and assembled the crank build (white pivot, pulley, crank and handle on the tall
base, with the tall screws, rods and a platform) and reported on 2026-12-11, with two photos
(not kept in the repository):

- **Turning the crank slips the belt instead of moving it.**
- Adjusting the tensioner did not cure it. Below a certain tension the belt "doesn't engage";
  above it, it "clicks". There was no setting in between that drove the screws.

So the parts fit well enough to go together, and the lift does not work by hand as built.

**One tight screw.** The owner added that one of the three lead screws "fit more tightly into the
slot than the others"; the others all moved relatively well, and that one "might have been a
problem". Which screw it is, and whether the tight fit is on its post in the base or in the
platform's thread, was not said. A screw that drags is one way the belt gets more load than its
teeth hold, so it is the first thing to look at: if it is the screw beside the idler, it is also
the one with the fewest teeth in mesh.

What the photos show: the lift assembled with the platform near the top of the screws, the belt on
all four pulleys and round the idler, the crank's stem seated in the tube. Nothing in them shows
which pulley the belt slips on.

Arithmetic that bears on it (not a diagnosis):

- The belt path was sized for the SG90: 0.18 N m at the 28.6 mm pitch radius is 6 N of belt pull,
  about 2 N a screw. A hand on the 40 mm arm passes that with 5 N on the handle, and nothing limits it.
- The drive pulley has 16 of its 90 teeth in mesh, and the screw beside the idler 5.2 of 30, under
  the usual six. A clicking belt is teeth riding over; these are the two places with the least hold.
- The belt can only jump if the screws resist more than the teeth hold. What the three screws,
  the platform's threads and the two rods take to turn has never been measured.

Not known:

- Which pulley slips: the drive pulley, the short-wrap screw, or all three screws.
- Which screw is the tight one, where it is tight, and whether the lift runs with that fit eased.
  Whether the platform binds on the rods or the threads (three four-start threads have to agree
  to a tooth, 0.4 mm).
- Whether the printed tooth outline holds this belt at all under load. The servo build of the
  short lift was reported only as "seems to be working".
- Whether the pulley leans on the pivot under the crank's side load and lifts the belt off part
  of its teeth.

No change has been drawn.

### The tight screw is the screw, not its place (owner's test, 2026-12-11)

The tight screw was the one **next to the idler**. The owner then swapped parts:

- the other two screws, tried on that post in the base, were smooth;
- the tight screw, tried on all three posts, was noticeably more resistant on each.

So the fault travels with that one printed screw, in its bore, and the base's posts are cleared.
The owner looked at the screw's mating surface and saw nothing noticeable.

Nothing in the drawing separates it: all three screws are one part placed three times (bore
10.3 mm on a 10 mm post, 0.15 mm radial; thread cut 0.35 mm radial and 0.18 mm per flank under the
platform's). The three were printed standing on one plate, so one of three came out tighter under
the same settings. Its place made it worse: that corner has the fewest teeth in mesh (5.2).

Not known: by how much the bore is tight and why this one differs. No dimension was measured. The
test was on the posts; the screw's thread in the platform was not part of it.

**For next time** (the owner's point: tolerance and checking the parts):

- 0.15 mm radial on a turning fit leaves no room for the spread between three prints of the same
  part. A looser bore, or a short land in place of a full-length one, is the change to consider.
- Check each turning part by hand before assembly, and swap parts between places when one drags.
  This test took minutes and settled what the photos and the belt analysis could not.
- The belt analysis below puts a number on it: about 130 N mm of drag on this screw leaves no
  belt tension that works.

**Two more screws.** `tall-screws-pla/` (plate `plate_screws2`: two screws standing, four mouse
ears each, the same geometry) was sent to the A1 in the white SUNLU PLA+ on 2026-12-11 at 20:04,
bed confirmed clear by the owner (`gt2-screw-lift-tall-screws-pla-a1-20261211-200420`): 2.07 h,
20.6 g, 801 layers, no supports. How they come out, and whether they turn freely on the posts, is
not known yet.

### Belt analysis of the crank build (2026-12-11)

`belt-crank.json` is the crank build's belt for `coscad analyze belt`
([method and limits](../../docs/2026-12-11-BELT-DRIVE.md)): the five axles from `lift-tall.coscad`,
the idler as the tensioner with its 7 mm of travel either way, each screw with its thread (lead 12,
mean radius 3.525, flank 46.5 degrees) and its bore on the post.

```
coscad analyze belt models/gt2-screw-lift/belt-crank.json
```

**Inputs that are guesses:** friction 0.3 everywhere (PLA on PLA, dry); 0.38 N on each screw, a
third of a solid PLA platform (115 g by `coscad analyze mass`; the printed one is lighter); a hand pushing
20 N on the 40 mm crank; 10 N of static belt tension. The tension on the built lift was not measured.

What it says with every fit as drawn, taking the listed order as the direction that raises the
platform (each screw's `raises`, default `forward`; the other direction lowers it). These were re-run
on 2026-12-12, when `coscad analyze belt` stopped charging the raising torque in both directions; `raises:
"both"` gives the earlier figures:

| | |
|---|---|
| Path over the tensioner's travel | 534.45 to 546.88 mm, belt fits at the nominal place |
| Teeth in mesh | 5.2 on the screw next to the idler (**warning**: under 6), 7.5, 7.5, 16.1 on the drive |
| Torque to raise the platform, per screw | 1.7 N mm |
| Least tension at which the teeth hold | 0.5 N |
| Crank torque needed at 10 N of tension | 250 N mm, almost all of it bearing friction under the belt's side load |
| Added crank torque per newton of tension | 23 N mm |
| Tension at which a 20 N hand stalls | 34 N (16.5 N for a 10 N hand) |

So as drawn the lift should turn easily at a light tension: the load is small and every pulley
holds several times its pull. The built one does not, which points at drag the drawing does not
have, not at the layout.

The drag on one screw that makes the belt jump, by tension:

| Static tension | screw next to idler | far screw | screw before the drive |
|---|---|---|---|
| 2 N | 14 N mm | 23 | 15 |
| 5 N | 40 | 66 | 40 |
| 10 N | 84 | 134 | 80 |
| 20 N | 172 | 269 | 161 |

With a drag on the screw next to the idler and a 20 N hand, the tension that works narrows from
both sides, because the teeth need more tension to hold and the bearings take more torque as it rises:

| Drag on that screw | Teeth hold from | Hand stalls above |
|---|---|---|
| none | 0.5 N | 34 N |
| 50 N mm | 6.1 N | 27.0 N |
| 100 N mm | 11.8 N | 19.7 N |
| 130 N mm | 15.2 N | 14.8 N: no tension works |

That is the shape of what the owner found (too slack and it does not engage, tighter and it does
not run), and 130 N mm is 13 N at the screw pulley's rim, a fit you would call stiff but not stuck.
It does not prove the tight screw is the cause: the tooth hold figures are an uncalibrated
estimate, and the model stalls where the owner heard clicks.

**What to look for**, from the command's notices:

1. With the belt off and the platform off, spin each screw on its post. Each should turn with a
   fingertip; the tight one is the first suspect.
2. With the platform on and the belt off, turn one screw and feel whether the platform's three
   threads and two rods let it move.
3. With the belt on, watch which pulley the belt climbs when it clicks. The screw next to the idler
   has the fewest teeth in mesh and is where the model lets go first.
4. Keep the tension light. Every newton costs 23 N mm at the crank.

The thread is not self-locking at friction 0.3 (the load gives back 0.1 N mm), as the Not known
list of the modular drive already says.

## Right-angle crank for the tall version (2026-12-09)

A second crank drive for `lift-tall.coscad`. The crank shaft is horizontal and comes out of the
back of the lift, so the handle turns in a vertical plane like a winch. A pair of bevel gears in
the servo's socket turns the motion through 90 degrees. It uses the modular pulley from the
section above unchanged.

![the lift with the right-angle crank](tall-bevel-crank.png)
![the gearbox from the back](tall-bevel-gearbox-back.png)

| part | name in the file | what it does |
|---|---|---|
| bracket | `bracket` | stands in the servo's socket, carries the hub's vertical bore and the crank shaft's horizontal bore |
| hub | `bhub` | hexagon plug for the pulley, cone seat and hexagon for the gear, spigot that turns in the bracket |
| gear | `bgear` | 30 teeth, module 1.5, on the hub |
| pinion shaft | `pinion` | 15 teeth, 15 mm journal, 13 mm hexagon for the arm, thread for the nut |
| key | `key` | a bar pushed through the bracket into the spigot's groove; stops the hub lifting out |
| crank arm | `arm` | 40 mm arm with the handle printed on |
| nut | `armnut` | holds the arm on the shaft |

Two turns of the crank make one turn of the pulley, so full travel (126 mm) is about seven turns,
at half the hand force of the direct crank. Like the direct crank it does not lock: the screws are
steep enough for a load to drive them back.

**The crank needs the table's edge.** The shaft is 21.3 mm above the table and the arm is 40 mm,
so the lift has to stand with its back edge at the edge of the table and the crank overhanging.
The arm length is one number (`bk_len`); an arm of about 14 mm would clear the table, at three
times the hand force.

**The bracket printed on 2026-12-10 cannot be assembled** (found 2026-12-12, drawing the build
plan). See the next section for the part that replaces it, and for the order of assembly.

### Open bracket and bearing cap (2026-12-12)

The pinion and its shaft are one piece. The teeth are 24 mm across and the bearing 15.3 mm, so it
cannot go in from outside; from inside, the bracket's wall is 0.6 mm behind the pinion and the shaft
needs about 30 mm. A search over every slide, lift and tilt in the bracket's middle plane finds no
way out: the shaft moves 0.4 mm and tilts 3 degrees. The same search with the bearing opened at the
top gets out. The earlier checks placed the parts where they belong and never tried the way in.

`bracket_open` is the same bracket with the bearing open at the top, so the shaft drops in. `cap`
slides in from the outer face on two V-shaped tongues and closes it. Its grooves stop 2 mm short of
the inner face, and the crank arm, 0.3 mm away, keeps it from coming out. All the other printed
parts are used as they are. Print: `plate_bracket_open`, job `tall-bracket-open/`, 1.0 h and 22.8 g.
Sent to the A1 on 2026-12-12 at 21:45 (white SUNLU PLA+ 2.0, bed confirmed clear by the owner), with
the SUNLU profile for that spool where the earlier A1 lift jobs used Bambu PLA Basic's. The cap
stands on a 20 mm mouse ear (tip index 223, without it 26): trim the ear off, because the crank arm
runs 0.3 mm from that face. How it came out is not recorded yet.

Order: bracket into the servo's socket, pinion shaft down into the bearing, cap in from the back,
gear (teeth down), hub down through the gear, key from the right, pulley, then arm and nut. The
first version of these notes put the hub in before the gear; the gear seats under the hub's cone,
so that cannot be done either.

Checked in the kernel: shaft raised 1 to 20 mm, cap drawn out 2 to 14 mm, gear raised 1 to 10 mm and
hub raised 1 to 25 mm all clear the parts already in place; at rest nothing overlaps; the cap stops
within 0.4 mm upwards and inwards.

Stress, same cases as below (20 N at the handle, PLA), lower of two mesh sizes (1.5 and 1.2 mm;
the first bracket used 1.5 and 1.0): `tall-bevel/fea/bracket-open*.coscad`.

| case | in plane | across layers |
|---|---|---|
| hand down | 3.1 | 2.8 |
| hand up | 3.1 | 2.6 |
| hand sideways | 3.0 | 4.1 |
| hand pushes in | 21 | 29 |

These runs fuse the shaft to the open bearing and leave the cap out, so they check the bracket, not
the cap. By hand: 20 N up at the handle puts about 75 N on the cap's outer end, some 1 MPa of
shear in the tongues.

### Build plan (2026-12-12)

`lift-tall-bevel.assemble` is this build for `coscad plan`, shown in the manual as `lift-tall-bevel`
(16 steps). It has the stand-ins of `lift-tall-crank`, and the arm's nut has a plain bore. `coscad
check` reports two overlaps, both expected: the socket's crush ribs against the bracket (6.7 mm3) and
the facets of the gear's seat on the hub's cone (0.4 mm3).

### Checked in the model

- `coscad validate` passes; the plate (`plate_bevel`) is 7 separate pieces with no overlaps.
- Bracket, hub, key, gear and pinion do not touch at their nominal positions, and each touches its
  stop when moved 0.1 to 0.3 mm (the key stops the hub rising, the back cone stops the pinion
  moving out). The only overlap with the base is the socket's crush ribs (6.7 mm3).
- The drive does not touch the belt, the pulley, the base, or the platform at its lowest position.
- `coscad analyze gears` on the pair: verdict ok, no interference over a tooth pitch, backlash 0.37 mm at
  the pitch circle.

### Stress analysis (PLA, solid, linear)

Sources and reports are in `tall-bevel/fea/`. Every case is 20 N at the handle, about ten times
what the crank needs. The requested safety factor is 2; the lower of the two mesh sizes is given.

| part | case | in plane | across layers |
|---|---|---|---|
| bracket | hand down | 3.1 | 3.6 |
| bracket | hand up | 3.1 | 2.5 |
| bracket | hand sideways | 4.0 | 4.9 |
| bracket | hand pushes in | 27 | 28 |
| shaft + arm + handle | lift jammed, hand turns | 2.9 | 2.1 |
| shaft + arm + handle | pull outwards | 2.7 | 3.0 |
| shaft + arm + handle | push in | 2.6 | 4.0 |
| hub | belt pull 10 N | 4.1 | 2.2 |
| hub | gear push 5 N | over 100 | over 100 |

The first design failed this: a 10 mm shaft with a screwed-in handle gave 1.0, and the bracket's
neck over the socket wall gave 0.9. The shaft is now 15 mm, the handle is part of the arm, the
neck has a wedge, cap and corner posts, and the key is a one-sided bar because the fork's tunnel
nearly cut the bracket in two.

The bracket is clamped at the foot of its socket block only, which overstates the bending (the
socket walls really hold its sides). Peak values move by up to 30% between the two mesh sizes, so
treat the factors as rough.

### Stress analysis in PETG (2026-12-09)

The same five runs with `material=petg` (E 2100 MPa against PLA's 3500), in `tall-bevel/fea-petg/`.
Lower of the two mesh sizes, PLA beside it:

| part | case | PETG in plane | PETG across layers | PLA (in plane / across) |
|---|---|---|---|---|
| bracket | hand down | 2.8 | 3.2 | 3.1 / 3.6 |
| bracket | hand up | 2.8 | 2.2 | 3.1 / 2.5 |
| bracket | hand sideways | 3.6 | 4.0 | 4.0 / 4.9 |
| bracket | hand pushes in | 24 | 24 | 27 / 28 |
| shaft + arm + handle | lift jammed, hand turns | 2.7 | **1.9** | 2.9 / 2.1 |
| shaft + arm + handle | pull outwards | 2.4 | 2.7 | 2.7 / 3.0 |
| shaft + arm + handle | push in | 2.3 | 3.3 | 2.6 / 4.0 |
| hub | belt pull 10 N | 3.8 | **1.9** | 4.1 / 2.2 |
| hub | gear push 5 N | over 100 | over 100 | over 100 |

Two cases miss the requested factor of 2 (1.87 and 1.95), both across layers; `coscad stress`
exits 2 for them. The loads are the same overstated ones (20 N at the handle, about ten times what
the crank needs), so nothing is predicted to break in use, but PETG has roughly a tenth less margin
than PLA everywhere and bends about 1.7 times as far (handle tip 1.2 mm against 0.7 mm at 20 N).
The same limits apply: solid, linear, peaks moving up to 30 % between mesh sizes.

**Pictures.** `tall-bevel/fea-petg/view/` holds one picture per load case for the coarse run of each
part, written by `coscad stress --view`. The same command writes a page to open in a browser
(stress colours, the deformed shape, supports and loads); the pages are not committed (git-ignored,
1 to 2 MB each). To make one: `coscad stress tall-bevel/fea-petg/bracket.coscad -o tall-bevel/fea-petg/view/bracket.json --view`
([STRESS-VIEW](../../docs/2026-12-09-STRESS-VIEW.md)). Colours are corner means and read lower than the
table's peaks.

![bracket, hand pushing down](tall-bevel/fea-petg/view/bracket-hand_down.png)

**Sent in PETG Basic (green) on 2026-12-09, owner's request, beds confirmed clear:**
`tall-threads-petg/` to the P1S at 16:53 (1.17 h, 14.1 g, bed-only tree supports) and
`tall-rest-petg/` to the X1C at 16:57 (4.67 h, 87.8 g). Both reached their first layers. The P1S
shows HMS 0300-3100-0001-0001 beside the job (not a print error; its meaning was not looked up).
How the parts came out is not recorded here yet.

### Print failure, 2026-12-09 (X2D, both crank drives on one plate)

`tall-cranks/` (plate `plate_cranks`, PLA Pure, sent 13:25 as
`gt2-screw-lift-tall-cranks-x2d-cool10-20261209-132508`) **failed at about 44 %** (owner's report and
photos, [bed](tall-cranks/failure-20261209/bed.jpg),
[close-up](tall-cranks/failure-20261209/toppled-pinion.jpg)). One of the two small standing parts at
the front right of the bed (the south-east corner), each on a 10 mm-radius, 0.2 mm ear, came off
its ear and the nozzle then laid loose strands beside it. From the plate layout these two are the
pinion shaft, which stands on its thread, and the gear hub, which stands on its spigot; the one that
failed looks like the pinion shaft (a threaded stub on its disc). The other parts looked sound at
the point the print stopped but are unfinished.

The owner thinks a threaded part has failed this way before. Why it happens is not known: a
narrow, threaded foot is a small and uneven first contact, and that corner may matter too, but
neither was tested.

**Owner's decision for next time:** print the threaded parts as their own job, and everything else
as another, so that a toppled thread cannot spoil the rest.

**Split plates, drawn 2026-12-09, not sent:**

| job | plate | parts | X2D, PLA Pure |
|---|---|---|---|
| `tall-threads/` | `plate_threads` ([picture](plate-tall-threads.png)) | pinion shaft (thread down), hub (spigot down), handle (thread up), arm nut; 40 mm apart, a 10 mm ear under each standing part | 0.86 h, 14.4 g |
| `tall-rest/` | `plate_rest` ([picture](plate-tall-rest.png)) | pulley, servo adapter, crank pivot, crank, bracket, 30-tooth gear, key, crank arm, where `plate_cranks` had them | 4.33 h, 87.5 g |

`coscad check` finds 4 and 8 separate pieces, none touching. The threads job turns on tree supports
from the bed only, which the failed plate did not have: the pinion shaft stands on its 8 mm thread
and its hexagon steps out above it over nothing. That step and the narrow foot are my guess at the
cause, not a finding, and whether the supports cure it is not known until it is printed.

### Second failure: the threads plate alone, 2026-12-10 (X2D)

`tall-threads/` was sent to the X2D in PLA Pure on 2026-12-10 at 19:08
(`gt2-screw-lift-tall-threads-x2d-cool10-20261210-190856`, 196 layers, bed-only tree supports,
bed confirmed clear). The owner reported on 2026-12-11 that it **failed about three quarters of
the way through**, "for some reason". The printer shows FAILED with fail_reason 50348044
(0x0300400C), which is the code a cancelled job leaves; it does not say why.

- Which of the four parts failed, and how, is not recorded. No photo.
- Three quarters of 196 layers is about layer 147, 29 mm up. The three standing parts are 37 to
  39 mm tall, so it was near their tops. That is arithmetic, not an observation.
- `coscad analyze printcheck` did not flag this plate: the weakest body has a tip index of 79.6 mm2
  against a watch level of 40. With the footed turbofan this is the second failure the check
  missed.
- So the split from the first failure, and the tree supports, did not cure it. Standing threaded
  parts have now failed twice on the X2D, on a plate with other parts and on their own.

The other bed, `tall-rest-pla/` (white SUNLU PLA+ on the A1, Bambu PLA Basic preset accepted by
the owner), was sent the same evening and ran all 792 layers. Its parts were good enough to
assemble (owner, 2026-12-11), weak-hold flag on the crank pivot (tip index 30.8) notwithstanding.

The threads plate was sent again on 2026-12-11 to the A1 in the same white spool
(`tall-threads-pla/`), at the owner's request, bed confirmed clear. **It succeeded** (owner's report,
2026-12-11): the same plate, supports and settings that failed on the X2D printed on the A1. What
differs is the printer, the filament (SUNLU PLA+ against PLA Pure) and its preset; which of those
mattered is not known.

### The pattern: X2D with PLA Pure (owner, 2026-12-11)

The owner's remark: quite a lot of prints have failed on the X2D in PLA Pure, quite a few of them
with threads, and it is not clear what is going on.

What the run records hold (`cofab outcomes --all`):

| X2D job in PLA Pure | Outcome |
|---|---|
| `turbofan-pip/pla-pure/x2d` | failed: a fan blade on the bed came loose |
| `turbofan-pip/pla-pure/x2d-foot` | failed in the first few millimetres, despite the blade feet |
| `gt2-screw-lift/tall-cranks/x2d` | failed: the tall standing threaded pinion toppled |
| `gt2-screw-lift/tall-threads/x2d` | failed about three quarters through, cause not known |
| `gt2-screw-lift/tall-pulley/x2d`, `tall-base/x2d` | ok: came out fine (owner, 2026-12-11) |

- Of six X2D jobs in PLA Pure with a recorded outcome, four failed and two are fine. The owner has
  had other failures that are not in the records.
- The two that are fine have big feet: the drive pulley (tip index 573) and the base (10680). The
  four that failed had small or narrow parts on the bed, which came loose or fell where a cause
  was seen at all (tip index 18 and 80 for the two lift plates).
- Two of the four failures have no threads (the turbofan). So threads are not what they share.
- The same threads plate, same supports and settings, printed on the A1 in SUNLU PLA+.

So the records point at parts with little hold on the X2D's bed in this filament, not at threads
and not at PLA Pure on the X2D in general. They cannot separate the printer from the filament: PLA Pure has only ever been
run on the X2D. One print would: the failed threads plate on the X2D in another PLA, or on the A1
in PLA Pure. Not done.

### Print

`tall-bevel/print.json`, plain PLA, no supports. Sliced for the X2D: 1.93 h, 46.8 g. Not printed.

### Not known

- Whether the printed bevel teeth run smoothly. The 0.37 mm backlash is a guess at what a 0.4 mm
  nozzle needs.
- Whether the fits (shaft in bore 0.15 mm, hexagons 0.15 mm) are right; they are copied from the
  direct crank, which has not been printed either.
- The real torque at the pulley. 0.15 N m is an estimate.
- Wear of PLA on PLA at the journal and the thrust cone. A drop of grease is assumed.

## In use: it lifts, driven at the big pulley (owner, 2026-12-22, photos)

The lift works: the platform rises level on its four lead screws, with a bought 2M rubber belt.

- **Lead screws:** it took several prints of the lead screws to get ones with the right fit; the
  others had too much friction on their poles. Which fit worked was not recorded.
- **Hand crank:** not usable as built. The crank tilts noticeably on its shaft, and when turned it
  slips against the belt instead of driving it. Turning the large white pulley directly by hand
  works.

Open: the crank drive (tilt, and too little belt grip or wrap at its pulley).
