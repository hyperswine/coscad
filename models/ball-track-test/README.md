# Ball track test piece

One stage of the planned ball track, on a straight piece, to find the coil
and pulse length that move a 10 mm steel ball before a stage board is drawn.
The driver for now is the pulse magnet board (`pcb-planner`, `magnet`).

`stage.coscad`: a 131 x 16 x 19 mm beam with a 12 mm bore, 11 mm above the
desk. Prints flat as drawn, no supports.

- Run-in 45 mm and run-out 60 mm, open along the top by an 8.5 mm slot:
  the ball shows but cannot come out. It goes in at the open end and stops
  at the end wall, which has a 4 mm hole to push it back.
- Winding section 20 mm long between two 28 x 25 mm flanges, on a closed
  16 mm square former. The former is raised 3 mm, so up to 3 mm of winding
  fits under it with the piece flat on the desk. Each flange has a 1.4 mm
  notch for a lead.
- Three pairs of 3.2 mm holes across the bore at ball-centre height, for
  3 mm infrared LEDs and phototransistors: 6 and 16 mm before the coil,
  and 6 mm after it.

Checks (2026-12-21): `coscad stl` volume 23457 mm3 (hand sum 23425);
`coscad check stage.assemble`: no overlap, the ball touches the bore floor
only; `coscad next --strict`: no warnings. Not printed.

Unproven: the 24 mm of closed bore prints with an unsupported round roof
(1 mm of room over the ball if it sags); the hole size for the IR parts.
