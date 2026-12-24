# TPU 95A seals and a bumper

Small parts to learn what printed TPU 95A is good for (2026-12-24). All sliced, none sent.

![parts](parts_asm.png)

## Seals ([seals.coscad](seals.coscad))

| part | size | meant for |
|---|---|---|
| gasket | 50 x 50 x 2 mm, 30 mm bore, four 4.4 mm holes on a 40 mm square | clamped between two flat faces with M4 screws |
| O-ring | 30 mm inside, 3 mm cord, flats top and bottom (2.5 mm tall) | a groove about 2 mm deep |
| sealing strip | 120 mm long, 12 mm base, hollow tent 4.2 mm high with 0.9 mm walls | under a lid edge: the tent crushes flat |

Job `seals`: X1C, TPU 95A, 0.2 mm layers, 3 walls, 100 % infill; 0.97 h, 8.9 g, all three on one bed.

Printed TPU is not watertight by default: water can creep between layers and along the seam. The
gasket and the strip seal by being squeezed, which closes those paths; the O-ring's layer lines run
round its cord, the worst direction for a seal, so expect it to weep under pressure. Test each under
water before trusting it.

## Bumper ([bumper.coscad](bumper.coscad))

A cap for the end of a 30 mm PLA cylinder: a 6 mm crush pad 33.2 mm across and an 8 mm sleeve that
stretches on (bore 29.6 mm) and snaps a bead into a groove on the cylinder. The pad prints with
2 walls and 15 % gyroid infill, which is the cushion; more infill makes it harder.

- Job `bumper`: X1C, TPU 95A; 0.64 h, 4.7 g.
- Job `cylinder`: A1, PLA, 3 walls, 15 % infill; 30 mm across, 40 mm long, a groove at each end so
  it takes two bumpers; 0.6 h, 10.8 g.

Fit as drawn: the model overlap of bumper and cylinder is 127 mm3 (0.2 mm of stretch on the radius
and the bead 0.2 mm into the groove). Neither the snap nor the stretch has been printed: if it is
loose, the next step is a smaller bore.

## Tap test rig ([rig.coscad](rig.coscad), 2026-12-24, sliced, not sent)

A PETG rig that puts tap water behind the gasket or the O-ring. It screws onto a garden tap with a
3/4 inch BSP thread (26.44 mm across, 1.814 mm pitch: the usual outdoor tap in Australia, the UK and
Europe; a US hose thread will not fit). Measure the tap first: about 26.4 mm across the thread.

![rig](rig_asm.png)

- **body:** the gasket's 50 x 50 flange under a threaded neck, printed flange down. A tap washer
  sits on a step inside and seals to the end of the tap.
- **cap:** a blank plate. Flat face to the gasket; turned over, a groove holds the O-ring.
- **washer:** TPU, 24.2 mm across, 15 mm hole, 2.5 mm thick. A bought 3/4 inch tap washer also fits.
- Hardware: four M4 x 20 screws with nuts and washers.

Jobs: `rig` (X2D, PETG, 5 walls, solid; 1.21 h, 40.7 g, body and cap on one bed) and `washer`
(X1C, TPU; 1.2 g).

Checked in the model: a nominal 3/4 inch BSP male thread goes into the printed thread with no
contact, and one 0.5 mm larger on the radius collides (85 mm3). The printed thread itself is
untested: the flanks print unsupported.

To test: washer in, screw the rig onto the tap hand tight, bolt the cap on over the gasket (or the
O-ring in the groove), open the tap. With the cap on, the rig is a dead end, so it sees full mains
pressure, about 350 N on the cap at 500 kPa. By hand calculation the 6 mm cap bends at about 7 MPa
there, well under PETG's strength, but this is a printed pressure part: stand to the side, and do
not leave it under pressure unattended. A leak shows as water at the flange edge or the screws. The
sealing strip has no place in this rig.
