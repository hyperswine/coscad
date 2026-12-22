# Screwless shelf with L-section ties (v3, 2026-12-17)

The v1 shelf printed and went together well, but its top ties bend noticeably. Each v1 tie is two
15 x 10 halves lapped at the middle, where each half is only 5 thick, and each end hangs from one
screw. v3 is the v2 shelf (`../v2`, wedged tenons, no screws) with two changes, and still no nuts or
bolts:

![v3 shelf](shelf_asm.png)

- **L-section ties.** A 4 mm upright leg on the shelf's outer face, 27 tall, and a 4 mm flange 20
  wide: on top of the top ties (z 173..200), under the bottom ones (z 2..29). Solid blocks at the
  shoulder (20 long) and at the splice (30 long) carry the tenon and the dovetail into the L.
- **A splice that carries load.** v2's splice slides together vertically, so a load pressing down on
  the middle of a tie can push one half down out of the other. v3's is an end-to-end dovetail in
  elevation (10 tall at the joint line, 16 at its end, 10 long, 0.25 clearance) through the full
  20 width: the halves slide together from the front or back, and once both tenons are in their
  panels nothing can slide it apart.

| part | size, mm | count |
|---|---|---|
| `parts/shelf_side_left.coscad`, `shelf_side_right.coscad` | 12 x 200 x 200 | 1 each |
| `parts/tie_top_a.coscad`, `tie_bot_a.coscad` (tongue) | 244 x 20 x 27 | 2 each |
| `parts/tie_top_b.coscad`, `tie_bot_b.coscad` (slot) | 240 x 20 x 27 | 2 each |
| `../v2/parts/shelf_wedge.coscad` | 6.5 x 30 x 5.4 | 8 |

- The sides are v2's made 10 taller (200), so the top ties' flange fits above the top box; the
  tenons, mortises, ledges and tiers are v2's. Top tenons z 175..190, bottom z 10..25, as v2.
- Back ties use the same parts as the front: the tongue half turned 180 degrees about z at the right
  panel and the slot half unturned at the left. So there are four tie parts, not eight.
- Build: slide each tie's halves together from the side; push one panel onto the four tenon ends,
  then the other; tap the eight wedges down.

## Stiffness, by beam arithmetic

10 N (about 1 kg) on the middle of one tie, 426 span, solid PETG (E 2100 MPa). The wedged tenon ends
are between pinned and fixed.

| tie | section area, mm2 | I, mm4 | sag, pinned ends | sag, fixed ends |
|---|---:|---:|---:|---:|
| v1, 15 x 10 bar | 150 | 1 250 | 6.1 | 1.5 |
| v1 at its lap, if the halves slip | 75 | 312 | 25 | 6.1 |
| v2, 20 x 15 bar | 300 | 5 625 | 1.4 | 0.3 |
| **v3, L** | **172** | **11 960** | **0.6** | **0.2** |

Printed parts do worse than solid: a v2 bar at 3 walls and 20 % infill is mostly sparse infill,
while v3's 4 mm legs are almost all walls. Print the ties with **6 walls** so the legs come out solid.
Sideways the L (5 530) is stiffer than v1 but not v2 (10 000); the panels and wedged ends carry racking.

## Checked

- `coscad check shelf.assemble`: 0 overlaps; every contact intended (shoulders on bosses, tenons and
  wedges in the panels, the splice faces).
- Splice probes (two halves alone): seated 0 overlap; pulled apart 0.5 free and 1.0 catches (about
  0.9 end play, which the wedges take up by pulling the shoulders out against the bosses); moved
  0.5 up or down catches.
- `coscad next --strict`: 3 beds of 256 x 256, no warnings: a side and a tie each on the first two,
  six ties and the eight wedges on the third. The ties print lying on the outer face of the leg, the
  flange standing up, so the dovetail's flanks are drawn in the bed plane.
- Solid volumes: sides 145 cm3 each, tongue halves 61, slot halves 57.

## Not known

- The elevation splice was not on a coupon. Its flanks print as walls in the bed plane, which
  should fit as well as the seam dovetail, but a half-tie test before the full set would settle it.
- Whether 0.9 of end play is all taken up by the wedges.
- Unprinted.
