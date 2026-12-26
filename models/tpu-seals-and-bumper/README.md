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

## Tap test rig ([rig.coscad](rig.coscad), rev 2 of 2026-12-26)

A PETG rig that puts tap water behind the gasket or the O-ring. It screws onto a garden tap with a
3/4 inch BSP thread (26.44 mm across, 1.814 mm pitch: the usual outdoor tap in Australia, the UK and
Europe; a US hose thread will not fit). Measure the tap first: about 26.4 mm across the thread.

Rev 2 needs nothing bought and no tools: the four M4 screws, nuts and washers of the first drawing
(2026-12-24, never printed) are gone. The gasket, O-ring and washer printed for it still fit.

![rig](rig_asm.png)

- **body:** the gasket's 50 x 50 flange under a threaded neck, printed flange down. A tap washer
  sits on a step inside and seals to the end of the tap.
- **cap:** a 50 x 50 x 8 blank plate. Flat face to the gasket; turned over, a groove holds the O-ring.
- **yoke:** a C that slides over the flange, gasket and cap from the side: two hooks on the back of
  the flange, a bridge under the cap. Printed on its side, so no layer line crosses the load.
- **screw:** a thumb screw (44 mm knob, thread 16 mm across, 3 mm pitch) through the yoke's bridge.
  Its nose sits in a recess in the middle of the cap and presses the cap onto the seal.
- **washer:** TPU, 24.2 mm across, 15 mm hole, 2.5 mm thick.
- Hardware: none.

Jobs: `rig` (X2D, PETG, 5 walls, solid; 2.45 h, 96 g: body, cap and yoke on one bed), `screw`
(X2D, PETG, the same settings; 0.83 h, 20 g, on its own as a standing threaded part) and `washer`
(X1C, TPU; 1.2 g, printed). As of 2026-12-26 the screw has been printed, on the A1 in black PLA
(job `screw-a1`) rather than in PETG, and printed well; `rig` has been sent to the X2D and its
outcome is not recorded here yet. The body was also printed on its own on the A1 in green PETG
(job `body-a1`, 0.88 h, 24 g) and printed well.

Checked in the model:

- A nominal 3/4 inch BSP male thread goes into the body's thread with no contact, and one 0.5 mm
  larger on the radius collides (85 mm3).
- The assembled rig has no overlaps (`coscad check`): the yoke clears the flange, gasket and cap by
  0.3 mm and the screw's thread clears the yoke's by 0.25 mm.
- The yoke under 1000 N from the screw, held at the hooks (`coscad stress`, PETG, 1 mm cells): it
  opens 0.33 mm; most of it is under 12 MPa and the cell-centre peak is 19.5 MPa. The largest
  Gauss-point value, 33 MPa, is at the edge of the held face and rises with a finer mesh, so it is a
  corner of the model, not a settled number. Water at 500 kPa pushes on the cap with about 350 N.

Not known until it is printed: the two printed threads (the body's flanks print unsupported, and
the yoke's thread prints lying down), and how hard the screw can be turned by hand. By hand
calculation, 3 to 4 N m on the knob gives roughly 800 to 1000 N at the nose; friction in a printed
thread could halve that.

To test: washer in, screw the body onto the tap hand tight. Hold the gasket and the cap (flat face
to the gasket) under the flange, slide the yoke over all three until the screw is under the cap's
recess, and turn the screw up hand tight. For the O-ring, leave the gasket out and turn the cap
over, O-ring in the groove. Open the tap. With the cap on, the rig is a dead end, so it sees full
mains pressure. This is a printed pressure part: stand to the side, and do not leave it under
pressure unattended. A leak shows as water at the flange edge. If the gasket weeps at full
pressure, the screw is not squeezing it hard enough: the 11 mm wide band of gasket needs more force
than the O-ring, which seals in its groove with little. The sealing strip has no place in this rig.
