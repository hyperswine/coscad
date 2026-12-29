# Cam demonstrations (2026-12-27)

Two small mechanisms to hold and turn, each showing one thing a cam does. Nothing is bought: every
part is printed, and the two share one nut design. **Nothing here is printed yet**, so the fits
below are taken from earlier prints, not from this one.

Source: [cams.coscad](cams.coscad). Print jobs: [timing/](timing/print.json), [lever/](lever/print.json). Build plans:
[cam-timing.assemble](cam-timing.assemble), [cam-leverage.assemble](cam-leverage.assemble), on the manual's builds page.

The timing and lever jobs select `plate_timing` and `plate_lever` from the same source.
For example, from the timing job directory run
`coscad stl ../cams.coscad --plate plate_timing`.
CoFab runs that command before slicing and records the canonical model, job specification
and named STL hashes in the new job record.

## 1. Timing

![the camshaft in its stand](timing.png)

A camshaft with three cams lifts three followers one after another. Turn the thumb wheel and the
heads above the bar rise and fall in order.

- Each cam has a base circle of r12 and one lobe 6 mm high, which takes 150 degrees of the turn
  (a raised cosine, so the follower starts and stops without a jolt). For the other 210 degrees the
  follower rests.
- The shaft is a hexagon and the cams have a hexagonal bore, so each cam goes on in one of six
  positions, 60 degrees apart. That choice is the timing: set them 120 degrees apart for one after
  another with a short overlap, 60 apart for a long overlap, all alike to lift together, or 180
  apart so one is up while the other is down.
- The slot in the wheel's rim is over a flat of the hexagon, and each lobe's peak is over a flat.

To build: push the shaft through the upright with the larger hole, and thread on, inside the stand,
a long spacer, cam, short spacer, cam, short spacer, cam, long spacer. Push the shaft home, screw
the nut on until it stops on the shaft's shoulder, and drop the followers in from the top.

## 2. Leverage

![the lever cam on its plate](leverage.png)

A lever with a cam pushes one follower along a scale. The cam's radius grows at two rates, so the
same lever has two very different leverages in one stroke.

| part of the turn | follower moves | rise per radian | force at the follower for 1 N at the grip |
|---|---|---|---|
| 0 to 110 degrees | 3 mm | 1.6 mm | about 45 N |
| 110 to 170 degrees | 10 mm | 9.5 mm | about 7 N |

The force figures are the geometry only (70 mm from pivot to grip, divided by the rise per radian);
friction takes some of it. The grooves on the cam are every 10 degrees, with longer ones at 0, 110
and 170, read at the follower's nose. The scale on the rail is every 2 mm, read at the groove across
the follower. The lever stops on the rails just past 170 degrees.

What to try, with the plate flat on a table:

- Press the follower's head toward the cam with a finger and move the lever. On the first part the
  lever wins easily and the follower hardly moves; on the second part it moves quickly and the
  finger can hold it back.
- Let go of the lever and push the follower. On the slow part the cam should lock (the slope is
  about 6 degrees, below the friction angle); on the fast part (about 23 degrees) it should give way
  and the lever swings back. Whether it does depends on the printed surfaces: not tested.

To build: slide the follower into the rails from the far end, nose first, put the cam on the post
with the grooves up, and screw the nut down onto the post's shoulder.

## Fits used (from earlier prints)

| fit | value | proven in |
|---|---|---|
| thread, pitch 3, root r3.05, crest r4; nut +0.35 radial, +0.18 a flank | | turbine core, belt crank, PETG bolt test |
| turning bore on a 10 mm post or journal | r5.15, 0.3 play under the nut | belt crank |
| turning bore on the 8 mm journal | r4.15 | turbine core |
| dovetail slide | 0.3 at the sides, 0.25 over the slope | belt crank |
| square follower in its guide | 0.3 a side | same clearance as the slide; not proven as a square |
| hexagonal bore on the hexagon | 0.2 a flat | belt crank's hex socket |

## Checks

- `coscad validate`: valid. Every part and both beds render; the beds' volumes equal the sum of
  their parts (no two parts overlap on a bed).
- In place, no part cuts into another: stand against shaft, cams, spacers, followers and nut; cams
  against followers with one follower at full lift and two at rest; plate against the cam at 0, 110
  and 170 degrees; the nut's thread on both shafts at its seated turn. At 174 degrees the lever is
  into the rails (2.7 mm3), so the stop is between 170 and 174.
- The follower's round nose rides up to 0.6 mm higher on the fast slope than the cam's radius alone
  gives (it touches off its centre line), so the scale reads a little more than the table above in
  the middle of the fast part. The ends of the stroke are as given.
- Sliced for the X2D in PETG as a check, not sent: timing bed 2.6 h, 59.5 g; lever bed 1.5 h, 42.8 g.
  The slicer check reports short layers where one thin part prints alone: the upper half of the
  shaft (z 42 to 93 mm, about 6 s a layer against PETG's 12 s) and the post's thread on the plate
  (z 16 to 25 mm). The shaft may come out soft or rough there; printing two shafts side by side
  would roughly double the layer time.
- No motion sweep: `coscad motion` has hinges and slides but no cam contact, so the poses above were
  placed by hand.

## Limits

- The followers in the timing stand come back down by their own weight (about 3 g each). If a
  guide is tight they may hang up; nothing pushes them down.
- The plate lies flat with 64 x 132 mm on the bed. On the A1's smooth plate that is a large
  unbroken contact and may be hard to release; the other printers' textured plates have not shown it.
