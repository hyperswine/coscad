# Small T-slot extrusions: 10 x 10 and 5 x 5 mm

Drawn 2026-12-11 for PETG. Both were sent to print the same day; see Print.

![A 3 mm slice of each profile](profile.png)

Both are drawn the way an aluminium extrusion is: a core, four corner blocks with lips, and
four **solid diagonal webs** from the core to the corners. Each slot is one outline: the mouth,
the flat under the lips, a short straight land, then two 45 degree walls down to a flat bottom.
The walls of neighbouring slots are parallel, so each web has one thickness all the way:
`sqrt 2 * (s/2 - lip - land - pocket/2)`.

| | `tslot10.coscad` | `tslot5.coscad` |
|---|---|---|
| mouth | 3.2 (M3 clearance) | 1.7 |
| lip thickness | 1.0 | 0.6 |
| land under the lip | 0.4 | 0.2 |
| width under the lips | 5.6 | 2.5 |
| slot depth | 3.0 | 1.4 |
| diagonal web | 1.13 | 0.64 |
| corner block | 2.2 square | 1.25 square |
| lip overhang past the mouth | 1.2 | 0.4 |
| core | 4.0 across, 2.5 mm bore | 2.2 across, solid |
| section area | 47.7 mm2 | 14.4 mm2 |

Every number is a named value at the top of the file; `len` is 100.

## Print

Both stand on end with a brim, 0.12 mm layers, **Arachne walls**, 100 % infill, PETG (GFG00), beds
confirmed clear by the owner on 2026-12-11.

| job | printer | what | slicer | sent as |
|---|---|---|---|---|
| `t10/` | P1S, green PETG | one 10 mm rail, 8 mm brim | 3.0 h | `tslot-mini-10-p1s-cool10-20261211-152731` |
| `t5/` | X1C, green PETG | four 5 mm rails 30 mm apart (`plate`), 10 mm brim | 4.07 h | `tslot-mini-5-x1c-cool10-20261211-153149` |

- One 5 mm rail alone gave 3.4 s layers against the filament's 12 s, so the job prints four.
- Tip index without the brim is 2.39 mm2 (10 mm) and 0.36 mm2 (5 mm); with the brim 72.8 and
  59.1, above the watch level of 40. The brim is all that holds them.
- The P1S showed HMS 0300-3100-0001-0001 while it ran; its timestamp is from September and the
  job carried on.
- Outcomes not recorded.

## Checked

- Each renders as one piece (`coscad check pair.assemble`: two instances, no overlap).
- Volumes agree with the section areas above times 100 mm.

## Not known

- **Whether a 0.4 mm nozzle prints the 5 mm profile.** Its lips are 0.6 mm and its webs 0.64 mm,
  one or two extrusion lines. A 0.2 mm nozzle is the safer choice for it.
- **Fasteners.** The slots are too shallow for a standard nut to sit flat: the diagonals start
  0.4 mm (0.2 mm) under the lips. The 10 mm profile is meant for M3 screws with a thin
  trapezoid nut, or a screw into the centre bore at the ends. For the 5 mm profile the plan
  is an M2 screw cutting its own thread between the lips. Neither is tried.
- **Print direction.** Standing on end the profile is the same on every layer and needs no
  support, but a 5 x 5 x 100 column is very likely to topple; lying down, the lower slot's
  lips bridge 1.2 mm (0.4 mm).
- Strength and straightness in PETG.
