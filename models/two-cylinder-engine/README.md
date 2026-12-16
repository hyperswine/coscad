# Two-cylinder engine model (2026-12-14)

A small 90 degree V-twin, open at the front: turn the shaft and watch the crank, two rods and two
pistons. 25 mm stroke, 141 mm wide and 115 mm tall on its base. All printed, no supports, no tools.
A smaller sibling of [the one-cylinder engine](../one-cylinder-engine), with the same threads, pins
and shaft. On 2026-12-14 the main plate was sent to the A1 (white SUNLU PLA+) and the bolts to
the X2D in black PETG (`bolts-petg/`), the first jobs sent with `cofab`.

**Printed and assembled 2026-12-15.** Both plates printed well, and the engine turns well on its
hand crank; the owner's verdict: better than expected, a showcase model.

![front](preview.png)

## Parts

Frame, base, crank (disc and shaft in one), two identical rods, two pistons (the left one has a
boss), clip, hand crank, **four short bolts and one long one**. Two jobs: `main/` (4.7 h, 134 g on
the A1 in PLA) and `bolts/` (0.8 h, 16 g), kept apart because tall threaded parts have come off the
bed before.

```
cofab slice two-cylinder-engine/main --printer a1
cofab slice two-cylinder-engine/bolts --printer a1
```

## Assembly

1. Stand the frame on the base, with the base's longer bare side behind it. Two short bolts down
   through the foot.
2. One piston at a time: hold it, ring lines outward and bolt hole forward, just under its
   cylinder, and slide it up into the grooves. The piston with the boss goes in the left cylinder.
3. Push the crank's shaft through the frame from the front. Snap the clip into the shaft's groove
   behind the frame.
4. Lay one rod, grooved side forward, over the right piston and the crank pin. Lay the other over
   the left piston's boss and the same pin, in front of the first.
5. A short bolt through each piston end, the long bolt through both rods into the crank. Finger tight.
6. Push the hand crank onto the hexagon at the back.

The shaft's hexagon (13 mm, with a 1/4 inch bit socket) is the one-cylinder engine's, so that
engine's motor sleeves fit. The shaft's centre is 44.7 mm above the table.

## Checked in the model

- Every 20 degrees of a full turn: no overlap among frame, base, crank, clip, hand crank, rods,
  pistons and bolts (108 intersections, all empty; a rod moved 1 mm into the other is found).
- Each piston's way in under its cylinder is clear, and a piston pulled 3 mm forward hits the
  frame, so it cannot leave through the open front.
- All nine printed bodies of the main plate stand on the bed; `printcheck` raises no flag.

## Not known

- Nothing here has been printed before in this size: the 24 mm pistons, the boss that carries the
  left rod, and two rods on one 14.6 mm shoulder.
- PETG bolts in PLA threads: the thread's clearances were proven in PLA only. The slice also found
  the top 7 mm of the bolts printing in 9 s a layer against PETG's 12 s.
- `main-petg/` (the main plate in PETG for the X1C) was sliced, started and cancelled before its
  first layer; it is untried.
- The fits themselves (thread, pins, shaft, grooves, clip) are the one-cylinder engine's, and that
  engine has not been assembled yet either.
