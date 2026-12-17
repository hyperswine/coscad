# Screwless joint coupon for the 1U box and shelf (2026-12-15)

One PETG plate to try the three joints proposed in place of the box's and shelf's screws, before
any full part is redrawn. Every part is drawn as it prints.

![Exploded](exploded_asm.png)

| joint | parts | what to try |
|---|---|---|
| Box seam: vertical sliding dovetail | `dovetail_male`, `dovetail_female_025/030/035` | slide each slot piece down over the tongue; it should land on the tongue's top with the floors level. Notches in the far floor edge: 1 = 0.25, 2 = 0.3, 3 = 0.35 mm clearance |
| Shelf tie end: wedged through-tenon | `tie_stub`, `panel_020/030/040`, `wedge` | push the tenon through each mortise (notches: 1 = 0.2, 2 = 0.3, 3 = 0.4), tap the wedge down; the shoulder should pull tight and the tie should not rock |
| Lid: snap tabs | `snap_box`, `snap_lid`, `snap_lid_stiff` | press each lid on; the tabs bend 0.4 mm (about 1.5 % strain), or 0.6 (2.3 %) on the stiff lid (one notch), and the ridges drop into the wall grooves |

- Dovetail: 8 wide at the wall face, 12 at the tip, 3 deep, 23 tall; seam walls 6 thick here
  (the tray's are 3, so a dovetail seam needs thicker seam walls).
- Tenon: tie 15 x 15 (the shelf's is 15 x 10), tenon 12 x 15 through a 12 mm panel, 12 proud.
  Wedge 1 in 12, 5.4 thick in a 6 mm slot; the slot's inner face is 1 mm inside the panel so it draws.
- Lid: lip 1.6 thick, 10 deep, 0.3 clear of the walls; tabs 12 wide on two sides; ridges 0.7 proud.
- The dovetail clearance 0.3 is from the PLA belt crank; none of these fits is proven in PETG.

## Checked

- `coscad check coupon.assemble` (2.0): 0 overlaps; contacts only at the seam faces, tenon
  shoulder, wedge faces and lid on the wall tops.
- Moved 0.5 mm apart, the seam pieces overlap the tongue (the dovetail holds); the lid lifted
  1.5 mm overlaps the walls (the snap holds).
- `coscad next --strict coupon.assemble`: one 256 x 256 bed, no warnings (`coupon_bed1.stl`).
- Solid volume of all nine parts: 58 cm3 (about 74 g of PETG solid; less with infill). Not sliced.

## Prints (2026-12-15)

The same 12 parts on three printers, 0.2 mm layers, 3 walls, 20 % infill, ear brims, no supports.
Job folders `petg/` (X2D) and `pla/` (A1) slice `coupon.assemble`; `petg-x1c/` slices
`coupon-x1c.assemble`, the same plate with a 20 mm margin to keep out of the X1C's cutter corner.

| printer | filament | slicer estimate | outcome |
|---|---|---|---|
| X2D | black PETG (AMS) | 2.1 h, 69.3 g | ok |
| X1C | green PETG (external) | 2.4 h, 69.3 g | ok |
| A1 | white SUNLU PLA+ (AMS) | 2.3 h, 70.4 g | ok |

## Results (owner, 2026-12-16)

All three finished. Corrected the same day: the fits differed by printer.

- **X2D and X1C (PETG):** every joint fitted well at every clearance, without much friction: lid
  snaps (0.4 and 0.6 bend), seam dovetails (0.25, 0.3, 0.35) and tenon mortises (0.2, 0.3, 0.4).
- **A1 (PLA):** the only problem. The wedged tenon fitted too tight, with too much friction; its
  0.2 mortise went in only when turned and forced. Lid snaps and dovetails worked.
- Chosen for v2 (`../v2/`): dovetail **0.25**, mortise **0.3** (it suits the A1 as well; 0.2 only
  on the PETG printers), lid tabs with the 0.4 bend.
