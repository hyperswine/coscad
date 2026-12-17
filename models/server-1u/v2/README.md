# Screwless 1U box and shelf (v2, 2026-12-16)

The 1U box and three-tier shelf of `../` redrawn with the joints the joint coupon
(`../joint-coupon/`) proved on 2026-12-16, so they need no screws. The only hardware left is the fan's
four screws. Nothing here is printed.

![Rack](rack_asm.png)
![Exploded](exploded_asm.png)

## Box (`box.assemble`)

| part | size, mm | change from v1 |
|---|---|---|
| `parts/tray_left.coscad` | 223 x 200 x 41.6 | seam wall 6 thick (was 3); four dovetail tongues on the seam face instead of 8 bolt holes; four lid grooves |
| `parts/tray_right.coscad` | 220 x 200 x 41.6 | the left mirrored, with dovetail slots in place of tongues |
| `parts/lid_left.coscad`, `lid_right.coscad` | 220 x 200 x 12 | lip 1.6 thick, 10 deep, with four snap tabs; openings over the fan, the cable notch and the seam window |

- **Seam:** four vertical dovetails, 8 wide at the face, 12 at the tip, 3 deep, at y 25, 60, 140 and
  175, **0.25** clearance (the coupon's rigid fit). The slots are closed 2 mm below the wall top, so the
  right half slides down onto the left and lands on the tongues. Halves pulled 0.5 apart: overlap (it
  holds). The 40 mm cable window stays between the middle pair.
- **Lid:** the coupon's tab (12 wide, ridge 0.7 proud, 0.4 bend, about 1.5 % strain): two on the
  outer side, one on the rear, one on the seam side, each into a 0.6 V groove inside the wall. Not on
  the front, where the air slots are. Lids lifted 1.5: all four tabs catch.
- Everything else is v1's: front air slots, rear 40 mm fan opening and cable notch, the standoff grid.
  Inside width is 3 mm less a half (the thicker seam wall).

## Shelf (`shelf.assemble`)

| part | size, mm | count |
|---|---|---|
| `parts/shelf_side_left.coscad`, `shelf_side_right.coscad` | 12 x 200 x 190 | 1 each |
| `parts/shelf_tie_a.coscad` (splice tongue) | 242 x 20 x 15 | 4 |
| `parts/shelf_tie_b.coscad` (splice slot) | 240 x 20 x 15 | 4 |
| `parts/shelf_wedge.coscad` | 6.5 x 30 x 5.4 | 8 |

- **Tie ends:** the coupon's wedged through-tenon, 12 x 15, through 12 mm (the 4 mm panel plus an
  8 mm boss on its inner face), mortise **0.3** clearance (0.2 fitted on the PETG printers but was too tight on the A1 in PLA). Each wedge pulls a shoulder
  tight against its boss.
- **Tie middle:** the ties are 474 long with their tenons, too long for a bed, so each is two halves
  joined by an end-to-end dovetail (8 wide, flaring to 14 over 8, 0.25 clearance) that slides together
  vertically. Its flanks are shallower than the seam's, so it has about 0.7 mm of end play, which the
  wedges take up; pulled 1 mm it catches. **This splice was not on the coupon.**
- Ties are 20 x 15 (v1 15 x 10). Bottom ties at z 10..25 so their wedges clear the floor by 2; the
  first ledge moved up to z 28. Top ties at z 175..190, 1.4 above the top box. Height 190 (v1 164).
- Build: splice the four ties; push one panel onto the four tenon ends, then the other; tap the eight
  wedges down.

`rack.assemble` puts three boxes on the ledges (z 31, 79, 127).

## Checked (CoScad 2.0)

- `coscad check` on `box`, `shelf` and `rack`: 0 overlaps; every contact intended (seam faces, lids on
  walls, shoulders on bosses, wedges on panels and tenon slots, splice faces, boxes on ledges).
- Probes as above: seam pulled 0.5, lids lifted 1.5, splice pulled 1.0 all overlap (they hold).
- `coscad next --strict`: box 4 beds, shelf 3 beds (a side each, then the ties and wedges), no warnings.
- Solid volumes: trays 210 and 200 cm3, lids 99 each, sides 132 each, tie halves 68 and 67, wedge
  0.85. Not sliced, so no gram figures yet; v1's left tray sliced at 200 g.

## Not known

- The tie splice (not tested on a coupon), and how stiff the shelf is sideways with wedged tenons.
- Whether a 220 x 200 PETG floor stays flat enough for the seam dovetails to slide (v1's left tray
  printed well).
- How hard four tabs make the lid to lift off; the front edge has none.
