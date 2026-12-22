# 1U box in printed halves, and a three-tier shelf for it

Drawn 2026-12-11. Bed 1 of the box (the left tray half) was sent to the X2D the same day and
bed 2 (the right tray half) on 2026-12-13; both came out well and are bolted together with four
upper M3 screws for now. The shelf's plates printed on the X1C and X2D on 2026-12-14, and the shelf was assembled with the
box on it on 2026-12-17; see Print.

![Shelf with three boxes](rack_asm.png)

A 1U box is 440 mm wide and the beds are 256 mm, so the box is two halves bolted at a seam in
the middle. It is for small single-board computers and microcontroller boards, fans and
cables; no power supply. It does not hang from rack ears: it sits on ledges in the shelf.

## The box (`box.assemble`)

| part | size, mm | count | beds |
|---|---|---|---|
| `parts/tray_left.coscad` | 220 x 200 x 41.6 | 1 | 1 |
| `parts/tray_right.coscad` (the left mirrored) | 220 x 200 x 41.6 | 1 | 1 |
| `parts/lid_half.coscad` | 220 x 200 x 5 | 2 | 2 |

- Outside 440 x 200 x 43.6 with the lid on (1U is 44.45). Walls 3, floor 2.4, lid 2.
- **Seam:** each half has a full-height wall at the seam. The two walls meet face to face and
  take eight M3 bolts with nuts, four low (z 9) and four high (z 33), so the bolt rows resist
  the halves folding. A 40 x 30 window in the seam walls passes cables between the halves.
- **Floor:** a 10 x 9 grid of M3 clearance holes at 20 mm in each half, for standoffs. No board
  pattern is drawn; boards go on standoffs or an adapter plate.
- **Front:** 27 air slots a half. **Rear:** a 36 mm opening with four screw holes for a 40 mm
  fan and a 30 x 14 cable notch open at the top, a half.
- The fan bolts to the **outside** of the rear wall: the inside is 39.2 mm high and a 40 mm
  fan does not fit in it.
- **Lid:** two plates with a lip that drops inside the walls. Nothing holds them down.

## The shelf (`shelf.assemble`)

| part | size, mm | count |
|---|---|---|
| `parts/shelf_side_left.coscad`, `shelf_side_right.coscad` | 12 x 200 x 164 | 1 each |
| `parts/shelf_tie_half.coscad` | 231 x 15 x 10 | 8 |

- Two side panels, each with three 8 mm ledges, 442 mm apart inside. Outside 450 x 200 x 164.
- Tier pitch is **48 mm, not 1U**: ledge 3 + box 43.6 + 1.4 clear.
- Four cross ties, front and rear, top and bottom. Each is two halves lapped in the middle
  with two M3 bolts; each end takes an M3 self-tapping screw through the side panel.
- Two plates, a side panel and four tie halves on each (`parts/shelf_plates.coscad`). `coscad next`
  packs it as three beds, and `cofab` refuses two of them: next plans the side panels lying down
  but writes their STLs standing.

`rack.assemble` puts three boxes in the shelf for the overlap check and the picture.

## Print

`print.json` slices one of `box.assemble`'s beds at a time (`--bed N`): black PETG (GFG00), 0.2 mm
layers, 3 walls, 20 % infill, no supports. It asks for a mouse-ear brim, but the Bambu command-line slicer draws
none, so both trays printed without one.

- **Bed 1, left tray half, X2D, 2026-12-11** (`x2d-bed1/`,
  `server-1u-box-x2d-bed1-cool10-20261211-131141`): 208 layers, 5.12 h, 200.1 g, AMS slot 3,
  textured plate, bed confirmed clear by the owner. Finished; the owner marked it printed well on
  the dashboard the same day.
- **Bed 2, right tray half, X2D, 2026-12-13** (`x2d-bed2/`,
  `server-1u-box-x2d-bed2-cool10-20261213-153618`): same settings and spool as bed 1, 208 layers,
  5.11 h, 200.1 g, bed confirmed clear by the owner. Came out well (owner, 2026-12-14).
- **Bed 3, first lid half, X2D, 2026-12-14** (`x2d-bed3/`): same settings and spool, 25 layers, 2.28 h,
  106.1 g. Outcome not recorded.
- **Second lid half, X1C, 2026-12-14** (`lid/`): green PETG Basic, 2.52 h, 106.3 g. It has its own job, placed
  clear of the X1C's cutter corner, which bed 4 of the assembly enters. Outcome not recorded.
- The slice reports 426 mm2 of overhang flatter than 45 degrees with nothing under it: the tops
  of the fan opening, the seam window and the bolt holes, left as bridges.
- The mass of the PETG spool is not set in the ledger, so whether 200 g was left on it was not
  checked.

The shelf has two jobs, `shelf-left` and `shelf-right`, with the same settings and modelled mouse ears
to trim off: about 4 h and 155 g each.

```
cofab slice models/server-1u/shelf-right --printer x2d
```

- **`shelf-left`, X1C, 2026-12-14:** green PETG Basic. Printed well (owner, 2026-12-14).
- **`shelf-right`, X2D, 2026-12-14:** black PETG Basic, AMS slot 3, 3.7 h, 156 g. Printed
  well (owner, 2026-12-14).
- **Assembled, 2026-12-17:** the shelf printed and went together well (owner). Both side
  panels and all four lapped ties are on, with the bolted box sitting on the top ledges.

## Checked

- `coscad check` on `box`, `shelf` and `rack`: 0 overlaps. Every contact is intended (halves at
  the seam, lids on walls, ties on panels, boxes on ledges).
- `coscad next --strict` on `box` and `shelf`: no warnings; 4 beds and 3 beds of 256 x 256.
- Sag, by beam arithmetic and not by the stress command (the mesh for a 2.4 mm floor is over
  its cell limit): the tray as one piece in PETG, resting on the two ledges with 2 kg spread
  over it, sags about 0.13 mm (second moment about 98 600 mm4, slots ignored). The moment at
  the seam is about 1.4 N m, about 14 N of pull on each low bolt.

## Not known

- Whether a 220 x 200 PETG floor stays flat on the bed. A corner lifting would open the seam.
- Whether the seam faces meet squarely once printed.
- How stiff the shelf is sideways. Nothing braces it against racking but the eight tie screws.
- The M3 self-tapping pilot (2.5 mm) in the tie ends is not a proven fit here.
- Board layouts, and whether the fan and cable openings are in useful places.
- Hardware per box: 8 M3 x 10 bolts and nuts, and 4 fan screws a fan. Shelf: 8 M3 x 12 bolts
  and nuts for the laps, 8 M3 self-tapping screws.
