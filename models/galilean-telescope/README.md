# Galilean telescope, 8x (2026-12-29)

A hand telescope under 200 mm long: a +200 mm objective, a -25 mm eyepiece, and a rack-and-pinion
focuser turned by a thumbwheel on the outside. Drawn to study the insides: how the lenses are
held, how the eyepiece is moved, and whether printed parts are accurate and steady enough.

![Revision 2 longitudinal section and detail through the threaded shaft retainer](section.png)
![Original smooth-pin focuser, before revision 2](focuser.png)

**Revision 2 has been checked in CAD and sliced for the X2D. Physical fit, retainer holding torque and optical performance remain unmeasured.** The cross-section shows revision 2 at infinity focus. The separate focuser illustration shows the original smooth-pin design.

## Optics

| | objective | eyepiece |
|---|---|---|
| lens | OptoSigma S-SLB-40-200P, plano-convex BK7 | OptoSigma S-SLB-15-25N, plano-concave BK7 |
| diameter, focal length | 40 mm, +200 mm | 15 mm, -25 mm |
| centre, edge, radius | 3.9, 2.0, 103.8 mm | 2.0, 4.4, 12.98 mm |

Sizes as read from the maker's pages on 2026-12-29 through a summary, not verbatim: check them
against the lenses in hand before printing. The Edmund lenses in the owner's list are other
shapes (double-convex, and a 25 mm double-concave) and would need other pockets.

- Magnification 200 / 25 = 8. The lenses stand 172.4 mm apart at infinity focus (objective's flat
  face to the eyepiece's concave vertex: back focus 197.4 less 25).
- Field: the objective is the field stop. Through the eyepiece it looks like a 5 mm disc 21.9 mm
  in front of the eyepiece, so with the eye 10 mm behind the eyepiece the view is about 9 degrees
  wide to the eye, 1.1 degrees of sky. Narrow fields are what Galilean telescopes have.
- Length: 182 mm at infinity focus, 194 mm wound fully out (focus at about 3.5 m).
- Both lenses are single BK7 lenses, so colour is not corrected: blue and red leave the eyepiece
  0.55 dioptres apart. That is the same as 0.34 mm of focus travel, and it sets how good the
  mechanism needs to be (below).

## How it is built

One source, `telescope.coscad`. `main` is the cut-open telescope; each part has its own name.

| part | prints | what it does |
|---|---|---|
| `barrel` | standing, eye end down, 170 mm | main tube; guide for the drawtube at the bottom, pinion housing on the side, lens pocket and thread at the top |
| `drawtube` | front flange down | carries the eyepiece and the rack; slides 15 mm |
| `rack` | on its side | 12 teeth, module 0.8; lies in a groove on the drawtube |
| `shaft` | wheel down | 40 mm thumbwheel, journal and 12-tooth pinion in one piece |
| `pin` | hex head down | screws into the housing boss; its smooth tip captures the shaft groove |
| `cap` | eye side down | screws onto the drawtube's rear over the eyepiece: its clamp, and the stop for travel inwards |
| `ring` | flat | 3 mm threaded ring that screws into the barrel's front onto the objective: its clamp |

- **Lens seats.** Each lens sits in a pocket 0.15 mm larger in radius than the glass, on a ledge
  that is a top surface in the print (the flattest thing a printer makes), and is held by a
  threaded part: the ring on the objective's curved face near its edge, the cap on the
  eyepiece's flat face.
- **Guide.** The drawtube is round with two flats, at 50 and 130 degrees. They ride on two pads
  in the barrel. A spring finger cut in the barrel's wall underneath pushes the drawtube up onto
  the pads. So the drawtube always sits on the same two faces: no rattle, it cannot turn, and
  the pads set how deep the rack sits in the pinion.
- **Focuser.** The pinion's shaft crosses above the drawtube. One turn of the wheel moves the
  eyepiece 30.2 mm; 1 mm at the wheel's rim moves it 0.24 mm. The finger's drag is what holds
  focus: a rack and pinion does not lock by itself.
- **Stops.** Inwards, the cap's rim meets the barrel's rear face. Outwards, the drawtube's front
  flange meets the top of the guide, so it cannot be wound out of the back.
- **Order of assembly** (`galilean-telescope.assemble`, 7 steps): rack into its groove, drawtube
  in from the objective end, eyepiece and cap, shaft in from the side over the drawtube's land,
  screw in the retainer until its shoulder seats, then install the objective and screw in its ring. The plan draws the rack already on the drawtube and the ring
  without thread ridges; the file says why.

## Is a printed mechanism good enough?

What the optics ask for, against what the drawing gives. Printing accuracy is taken as 0.1 to
0.15 mm on a face, which is what the fits recorded for these printers suggest.

| what | needed | this design | verdict |
|---|---|---|---|
| focus setting | 0.16 mm (a quarter dioptre at the eye; 1 mm of travel is 1.6 dioptres) | 0.16 mm is 0.65 mm at the wheel's rim, or 1.9 degrees of turn | workable by hand, not generous |
| focus holding | drag above the moving weight, about 0.3 N | finger 1.4 N, drag 0.6 to 1.0 N for friction 0.2 to 0.3 | holds, 2 to 3 times over; PETG relaxes under steady load, so this margin will shrink |
| backlash | no need: drag holds the eyepiece, so backlash is only lost motion at the wheel | 0.21 mm drawn (0.07 to 0.36 if a pad is out by 0.15) | fine |
| gears binding | centres must not close by 0.30 mm | a pad error d closes them by 1.3 d, so 0.23 mm of pad error | fine, with little to spare on a bad print |
| lens centring | about 0.5 mm between the two lens axes: it only shifts where the telescope points (0.5 mm is 1.1 degrees to the eye) | pockets 0.15 + 0.15, pads 0.2, barrel straightness perhaps 0.2 | fine |
| image jump when focusing | under about 0.05 mm of sideways play (2 mrad to the eye) | none while the finger keeps the flats on the pads | fine while the preload lasts |
| lens tilt | about half a degree | ledge flat to 0.05 mm: 0.1 degree (objective), 0.2 (eyepiece); drawtube on 36 mm pads: 0.2 | fine |
| tooth strength | ordinary focusing | nominal pinion tooth bending safety factor 10.58 at 20 N mm | the teeth also carry torque applied against either stop; see the separate stalled-wheel load case below |
| heat | 0.16 mm | PETG grows about 0.2 mm over this length for 20 degrees | refocus after a large change; do not leave it in a hot car |

So the mechanism is not the weak part: the uncorrected colour of two single lenses already blurs
by as much as 0.34 mm of focus error. Stopping the objective down to about 25 mm (a card ring in
front of it) sharpens the image more than any tighter fit would, at the cost of field.

The checks behind the table:

- `coscad check` on eight plan instances at infinity focus found zero overlaps and zero clearance warnings. The rack is combined with the drawtube, the barrel uses the deflected spring position, and the plan uses a smooth objective ring. The free spring and the threaded ring are present on the print plates.
- `coscad analyze gears gear-mesh.json`: verdict ok, backlash 0.21 mm, no interference; with the
  centres 0.25 mm closer still ok (0.03 mm backlash), at 0.30 closer interference.
  The contact ratio is only 1.04 (the pinion's tips are cut back so they are wide enough to
  print), so the feel may be slightly notchy.
- The native-kernel travel and retention probe results for revision 2 are recorded below.
- The finger: 1.6 mm thick, 8 wide, 18 long to the bump, bent 0.5 mm: about 1.4 N and 7 MPa at
  the root (taking 2000 MPa for PETG). `bump_h` in the source sets it: 1.3 gives about 2 N.

## What only a print can tell

- The pitch-2 thread is proven here only at 6 mm; at 28 mm (cap) and 42 mm (ring) it is untried.
- Module 0.8 teeth have not been printed here; the earlier rack was module 1.5.
- The pads and flats are drawn face to face with no clearance. If the drawtube will not go in,
  the flats are the faces to scrape.
- The pinion's bore is a horizontal hole with a 45 degree roof and 0.15 mm of radial clearance
  (the fit proven on a 10 mm post). It may need reaming.
- Whether the finger's drag is right, and how long it lasts.
- The inside is bare plastic. Light scattered off the wall will wash out contrast; a rolled
  sheet of matt black paper in the 37 mm bore is the cheap cure.

## Telescope review and revision 2 checks

1. **Outer travel.** The original barrel and drawtube intersected by 49.859 mm³ at the
   specified 15 mm extension. The revised flange underside and guide flats both end at
   drawtube coordinate 57.8 mm. Using the deflected spring position, barrel/drawtube
   intersection is 0.000 mm³ at 0, 3 and 15 mm of travel, and 32.189 mm³ at 15.2 mm.
2. **Shaft retention.** The original smooth 3 mm pin could fall out of its 3.2 mm bore.
   A 6 mm diameter, pitch-2 printed collar now screws into a barrel boss. Seat the hex
   shoulder lightly. The tip clears the shaft by 0.253 mm in its operating position.
   Pulling the shaft outward by 1 mm produces 0.960 mm³ of interference with the tip.
   Pulling the retainer straight out by 1 mm with no rotation produces 4.330 mm³ of
   interference with the barrel. Thread fit and resistance to loosening require a print.
3. **Assembly plan.** Missing per-part files previously prevented the planner from
   starting. The supplied `plan-parts/` inputs come from `telescope.coscad`. The pin
   and boss have mating frames on their screw axis. The plan completes in seven steps
   with one flip. For the physical ring, screw it down to light contact with the lens;
   its simplified plan step models axial entry only.
4. **End-stop strength.** At either stop the applied wheel torque still loads the
   pinion and rack. At a 20 mm wheel radius, 1 N tangential force gives the original
   20 N mm load. A separate illustrative 5 N rim force gives 100 N mm, 20.83 N at
   the rack, and a nominal pinion tooth bending safety factor of 2.12. This Lewis
   calculation assumes 45 MPa material strength. It does not rate the printed stop,
   shaft, rack seat, layer adhesion or an impact. Stop turning when the travel ends.

## Revision 3 (2026-12-29)

A review of revision 2 found four things, changed here. Nothing of revision 3 is printed.

1. **The boss hung in the air.** It stood 2 mm out of the housing's side face, 1.7 mm past its
   wheel-side wall and 0.25 mm above its top. The housing now reaches out to the pin's seat, is
   2 mm wider on the wheel side and 0.5 mm taller, so the boss lies inside it; its underside
   slopes at 45 degrees. 1.4 mm of wall is left beside the socket.
2. **The pin caught little of the groove.** Raising the pin to clear the groove floor had left
   it 0.75 mm of the groove's sloped wall. The groove floor is now r 4.6 (was 4.9) and the pin
   0.3 mm lower: 0.25 mm clear of the floor, 1.05 mm of catch. Pulling the shaft out by 1 mm
   gives 1.393 mm³ of interference with the tip (was 0.960).
3. **The head was hard to grip.** It is 4 mm thick (was 1.5), with a screwdriver slot in the
   face that prints on the bed.
4. **Housekeeping.** `telescope-check.sol check` takes the compiler as an optional second word
   (the `coscad` on PATH may be an older release). `plan-parts/` is git-ignored: `prepare`
   writes it. The print jobs are `barrel-rev3` and `small-rev3`, named `rev3_telescope_barrel`
   and `rev3_telescope_small`; the `x2d` and `x2d-rev2` folders under `barrel/` and `small/`
   hold slices of revisions 1 and 2 and do not fit revision 3. The pin's thread is 2.5 turns;
   the plan says 4.8 because it counts the smooth tip.

Not changed: the stalled-wheel case in item 4 above. A firm twist against a stop is two to three
times the 5 N it assumes.

Checks after the change: `telescope-check.sol check` passes its seven probes; `coscad check`
finds no overlaps; both gear studies say ok; the plan is seven steps with one flip. Sliced for
the X2D in PETG: barrel 3.44 h, 93.5 g; small parts 1.99 h, 41.8 g.

A revision 1 or 2 pin does not fit a revision 3 barrel, nor the other way round: print the
barrel, the shaft and the pin from the same revision.

Run from this directory with CoScad and Sol on PATH:

```sh
sol telescope-check.sol prepare
coscad validate telescope.coscad
coscad check galilean-telescope.assemble
coscad plan galilean-telescope.assemble
sol telescope-check.sol check
coscad analyze gears gear-mesh.json -o gear-mesh-report.json
coscad analyze gears end-stop.json -o end-stop-report.json
```

## Revised X2D plates

| job folder | plate | material | estimated time | estimated filament |
|---|---|---|---:|---:|
| `barrel/x2d-rev2/` | barrel with threaded boss | PETG | 3.42 h | 92.7 g |
| `small/x2d-rev2/` | drawtube, shaft, cap, ring, rack and two threaded retainers | PETG | 1.98 h | 41.6 g |

Both packages use 0.2 mm layers and no supports. The slicer reports 306 mm²
and 836 mm² of shallow overhang respectively. Printcheck flags the pins and
rack for weak bed adhesion and flags pockets on both plates. The earlier
`x2d/` jobs are the original revision. Use `x2d-rev2` for the revised parts.
