# One-cylinder engine model (2026-12-14)

An open-front engine: turn the shaft and watch the crank, rod and piston. 32 mm stroke, about 94 mm
wide and 170 mm tall on its base. All printed, no supports, no tools. The bolts printed well on the A1 on
2026-12-14 (white SUNLU PLA+); the main plate was sent the same day. Not assembled yet.

![front](preview.png) ![back](rear.png)

## Parts

Frame, base, crank (disc and shaft in one), rod, piston, clip, **four identical bolts**, a hand crank,
and two motor sleeves. Two jobs: `main/` (4.9 h, 144 g on the A1 in PLA) and `bolts/` (0.6 h, 12 g),
kept apart because tall threaded parts have come off the bed before.

```
sol models/print.sol slice models/one-cylinder-engine/main --printer a1
sol models/print.sol slice models/one-cylinder-engine/bolts --printer a1
```

## Assembly

1. Stand the frame on the base, with the base's longer bare side behind it. Two bolts down through
   the foot.
2. Hold the piston, ring lines up and bolt hole forward, just under the cylinder. Slide it up into
   the grooves.
3. Push the crank's shaft through the frame from the front. Snap the clip into the shaft's groove
   behind the frame.
4. Lay the rod over the piston and the crank, grooved side forward. One bolt through each end,
   finger tight.
5. Push the hand crank, or a motor sleeve, onto the hexagon at the back.

## Driving it

The shaft ends in a 13 mm hexagon, 15 mm long, with a 1/4 inch hex socket in its end.

| drive | how |
|---|---|
| by hand | `handle` |
| TT gear motor (5.4 mm shaft, 3.7 mm flats) | `coupling_tt` |
| motor with a 5 mm D shaft (NEMA 17 and similar) | `coupling_d5` |
| cordless screwdriver | a 1/4 inch hex bit shank or extension in the socket, slowest speed |
| anything else | copy a `coupling_` line in `engine.coscad` and change the hole |

The shaft's centre is 53.7 mm above the table. The sleeves are rigid, so hold the motor in line with
the shaft. Each sleeve has a 2.5 mm side hole for an optional M3 screw. M4 holes fix the base down.

## Checked in the model

- Every 20 degrees of a full turn: no overlap among frame, crank, rod, piston, bolts and handle.
- The piston's way in, the clip on its groove, the sleeves on the hexagon, the bolt in its thread:
  no overlap. The piston has 0.3 mm of play sideways and cannot come out of the front.
- `coscad check` on the assembled engine reports slivers at three bolts: it draws them at one
  angle, not turned to where the thread meshes.

Threads and the running fits on the pins and shaft use clearances that worked on the belt crank and turbine core.

## Not known

- New here: the piston's 45 degree grooves at 0.3 mm, the clip's snap (12.3 mm mouth on a 13 mm
  neck), and the hexagon sleeves at 0.12 mm a flat.
- Whether the crank bolt works loose when turned for long. Reverse the direction or nip it up.
- How fast it can go. It is a display model; keep it to about 200 rpm.
