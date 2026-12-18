# 2020 extrusion bending test (2026-12-17)

A printed 20 x 20 T-slot rail, one in PETG and one in PLA, held at one end with a weight at the other.
The larger sister of [the coupon test](../coupon-bending-test/README.md): same clamp, same hanging
weights, same way of reading it. **Sent to the printers on 2026-12-17; results not in yet.**

![the rail in its holder on the clamp](assembled.png)

Everything is in `parts.coscad`:

| Part | What it is |
|---|---|
| `rail` | 299 mm long. Slot 6 profile (mouth 6.2, pocket 11, 1.8 lips) with solid 45 degree webs. 40 mm goes in the holder, 250 mm from there to the loading hole. The tip is the coupon's own tab (4 mm thick, 6 mm chamfered hole), so its rod, nut and cord fit. Marks on both sides every 50 mm, the first at the holder's front edge |
| `holder` | Open bed for the rail. Two M5 x 12 through its floor into sliding T-nuts in the clamp's top rail; their heads sit below the bed |
| `cap` | 5 mm plate, four M5 x 14 into M5 nuts in side slots |

The holder points the rail out over the clamp's spine, away from the desk, so the weight hangs clear.

## Predicted deflection

At the loading hole, bending only, holder taken as rigid. Section I = 7400 mm4, area 180 mm2.

| Hung weight | PETG (E 2100) | PLA (E 3500) | PLA (E 3200, as the coupon measured) |
|---|---:|---:|---:|
| 300 g | 1.0 mm | 0.6 | 0.65 |
| 500 g | 1.6 | 1.0 | 1.1 |
| 1 kg | 3.3 | 2.0 | 2.2 |
| 2 kg | 6.6 | 3.9 | 4.3 |

- `coscad stress rail-fea.coscad` (PETG, 300 g, 1 mm cells, run with a round bore) gives 1.08 mm at the
  very end, 9 mm past the hole; the beam formula with shear gives about 1.06 there.
- Peak bending stress is 3.3 MPa at 1 kg, so strength is not the question; stiffness is.
- **Use 1 kg if you can.** The coupon's photographs read to about 0.3 mm, half the whole PLA figure at
  300 g. A full 1 litre bottle on a cord through the hole is 1 kg; weigh it.

## Reading it

1. Screw the holder down before the rail goes in (its screws are under the rail). Rail against the
   rear stop, cap on.
2. Fix the phone so it cannot move, side on, with the whole rail in view. One photograph unloaded, one
   5 seconds after loading, one after unloading.
3. Read all the marks, not only the tip. The holder and clamp will rock: 0.3 degrees, which the coupon
   test showed, is 1.3 mm at this tip. Rocking moves the marks in a straight line; bending curves them.
   The two separate by fitting a x + b x^2 (3 x 250 - x) to the marks' drops, x from the holder's edge.
4. Same weight on both rails. The ratio of the two bends needs no scale.

## Print

| Job | Printer and filament | Slicer |
|---|---|---|
| `petg/` | X1C, green PETG Basic | 2.81 h, 77.9 g |
| `pla/` | A1, yellow SUNLU PLA+ (preset beside the job, from Bambu Studio's profile) | 3.17 h, 80.4 g |
| `fixture/` | X2D, green PLA Basic | 3.59 h, 53.3 g, no supports |

- The rails print lying across the bed's diagonal (299 mm on a 256 mm bed), 4 walls, 100 % infill. By
  length of filament, 87 % runs along the rail. Standing up, as the shelf's rails print, the limit is
  250 mm and the layers lie across the bending.
- The lips need supports inside the slots. Pull them out through the slot mouths before testing. An earlier
  rail printed lying down (`../two-tier-2020-shelf`) had poor upper lips with supports from the bed only.
- The bore is a diamond because the slicer filled a round one with supports nobody could reach.

## Checked

`coscad check` of the clamp, holder, rail and cap in place: no overlaps, contact only at clamp x holder,
holder x rail and cap x rail.

## Not known

- The modulus of SUNLU PLA+; the coupon was Bambu PLA Basic. The table's PLA columns are for that.
- How the upper lips come out, and whether any support left in the slots matters.
- How much the holder and clamp move. Creep: read at the same time after loading each time.

## 200 mm span, lying and standing (2026-12-18)

`span200/parts.coscad` is the same rail with the span cut from 250 to 200 mm, so it is 249 mm long and
can also print standing on end (the X2D prints 261 mm tall, the others 256). It goes in the same holder
and cap.

- `rail_standing` stands on its square end with the tab at the top. It needs no supports. Four 0.2 mm
  corner pads are part of the mesh, because the Bambu CLI slices no `brim_ears`; peel them off.
- `rail_plate` lies across the bed's diagonal, as the 250 mm rail prints.
- `span200/pla-x2d-standing` is the standing rail in PLA on the X2D: sent 2026-12-18, result not in yet.
- Lying, the bending stress runs along the layer lines. Standing, it pulls across them, so that rail
  tests the bond between layers as well as stiffness. To compare a 200 mm reading with a 250 mm one,
  deflection goes with span cubed and stress with span.
