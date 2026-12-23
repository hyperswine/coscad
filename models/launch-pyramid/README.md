# Launch Pyramid scale model

A 1:100,000 model of the 10 km launch pyramid proposal (the owner's "Launch Pyramid" design note,
kept outside this repository): 200 mm base, 100 mm to the apex, cut flat at 96 mm, on a 210 mm plate.

| file | what it is |
| --- | --- |
| `pyramid.coscad` | the whole model, one piece, 84.1 cm3 |
| `half.coscad` | the same cut in half through the launch tube, 42.0 cm3 |
| `interior.coscad` | the half with a schematic interior, 129.7 cm3 |
| `rocket.coscad` | the launch vehicle at 1:20 beside a 1.75 m person, 48.2 cm3 |

What the model shows, and where it departs from scale:

- Faces: 2 mm shells with triangular windows, eight rows, a ring every 12.5 mm (1.25 km). The struts
  are 1.8 to 2.6 mm wide; to scale they would be 0.05 to 0.2 mm. The top row is closed, standing for
  the enclosed upper tube section.
- Launch tube: 5 mm across with a 2 mm bore (to scale: well under 1 mm), held by 45 degree spokes
  that stand in for the suspension cables.
- Summit platform: 8 mm square (to scale: 2 mm).
- A 8.3 mm spike on one corner of the plate is the Burj Khalifa at the same scale.

Printing: stands on its plate, no supports intended. Faces and spokes are at 45 degrees. The tops of
the downward-pointing windows are bridges of up to 22 mm. `coscad check` reports one piece for both.
Not sliced or printed yet.

## Interior (`interior.coscad`)

Schematic, not to scale: a 12.5 mm hall is 1.25 km. Seven terraced levels stand on the plate inside
the lattice, each a grid of halls with gabled windows and a floor above. The cut exposes one row:

| level | height | shown |
| --- | --- | --- |
| 1 | 0-1.25 km | storage drums (flywheel and capacitor banks) |
| 2, 4, 6 | 1.25, 3.75, 6.25 km | server racks (data centres at several altitudes) |
| 3 | 2.5 km | hydrogen tanks |
| 5 | 5 km | machine blocks (altitude manufacturing) |
| 7 | 7.5 km | closed housing round the tube |

Coil rings sit on the launch tube at every floor, two riser pipes run beside it (hydraulic and
power paths), and a raised rail runs up the middle of each face (the crane and elevator rail).
The spokes of `half.coscad` are left out: the floors hold the tube. Floors bridge 11.7 mm between
walls. The levels touch the lattice only through the base plate.

## Rocket (`rocket.coscad`)

The note gives the vehicle as 150-200 kg, single stage, pressure fed, with no dimensions. The model
assumes 0.4 m across and 3.0 m long, an estimate from that mass. At the pyramid's scale it would be
0.03 mm long, so it is drawn at 1:20 (150 mm) with a person (87.5 mm) instead.

**X2D green PLA print of the whole lattice (sent 2026-12-22): cancelled at about 60 %.** The
owner stopped it because the green PLA spool was down to its last layer of filament, and took
the spool off. No fault in the print was reported. The spool's mass had never been set in the
ledger, so the send had no way to warn that 102 g was more than was left.
