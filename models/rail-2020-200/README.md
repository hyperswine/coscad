# 2020 rail, 200 mm (2026-12-24)

> **Not the canonical profile.** Since 2027-01-01 the 2020 rail to use for new work is the diagonal
> one in [../rail-2020](../rail-2020/README.md). This stepped profile stays for what was printed from it.

[rail200.coscad](rail200.coscad): the tank model's printed 2020 T-slot profile
(`../tank-model-2020/rail100.coscad`: slot 6, for M5 drop-in T-nuts) at 200 mm, standing on z 0.

Job `upright`: P1S (0.6 mm nozzle), Voxelab PETG-CF at 230 C, standing on its end, 0.3 mm layers,
3 walls, 25 % infill, no supports. Sliced: 2.08 h, 43.7 g, 667 layers; the G-code reaches 200.1 mm.

It stands 200 mm tall on a 20 mm foot, so the `upright` part adds four mouse ears, discs 16 mm
across and one layer thick under the corners (bed contact 189 -> 858 mm2). Cut them off afterwards.
They are drawn in the model because the slicer's own `brim_ears` setting makes no brim when run
headless: it needs ear points placed by hand in Bambu Studio (checked here: 0 brim moves in the
G-code, and the same in an earlier job that set it).

The first slice of this job was wrong and was not sent: the profile was centred on its middle, so
only the top 100 mm was sliced while cofab's report still said 200 mm tall.

## Result (2026-12-24): failed

The owner reports it came off the bed at about 5 cm and then blobbed; the P1S ended FAILED at
layer 282 of 667 (84.6 mm) with no error code. Cause not established. The same printer and spool
printed the 71 mm temperature tower the same day on a 76 x 20 mm foot, so the tall narrow foot,
one-layer ears and short hot layers (6.4 s, fan at most 40 %, walls at 120 to 150 mm/s) are the
first suspects, ahead of a printer fault.

## Second try (2026-12-24): Cool Plate SuperTack

The owner fitted the Cool Plate SuperTack to the P1S; cofab's P1S preset now slices for it
(`curr_bed_type` "Supertack Plate", bed 70 C for this PETG-CF). The model and settings are the
same as the first try, sliced under job name `supertack` (2.08 h, 43.7 g, 667 layers).

Result: failed. The owner reports it did not adhere at all, almost from the start; the printer
ran on to layer 134 before it stopped (FAILED, no error code). A fresh, tackier plate made it
worse, not better, so the plate was not the cause: first-layer height on this printer is the
next thing to check (nozzle tip residue at Z homing, the 0.6 mm nozzle's seating).

## Rails to join end to end (2026-12-28)

The owner wants 10 cm and 20 cm rails to make up longer ones (30 cm, 50 cm, ...). A 30 cm rail
cannot stand on any of the printers here (tallest build height 261 mm).

- [rail100.coscad](rail100.coscad): the same profile at 100 mm.
- Jobs `upright-a1-petg` (200 mm) and `upright-100-a1-petg` (100 mm): A1, PETG, standing on the
  mouse ears, 0.2 mm layers, 3 walls, 25 % infill. Sliced: 5.4 h and 43 g; 2.8 h and 22 g.
  The 200 mm one was sent on 2026-12-28; no result recorded when this was written.
- [splice.coscad](splice.coscad): a bar that joins two rails. It lies on one face across the
  joint, 80 x 18 x 5 mm, with a 5.9 mm rib that drops into the 6.2 mm slot opening of both rails,
  and four M5 clearance holes 12 and 30 mm either side of the joint. Use two a joint, on adjacent
  faces. Hardware a bar: four M5 x 10 screws and four slot-6 M5 drop-in T-nuts.
  Job `splice-petg`: four bars (two joints), solid PETG, rib up; sliced for the X2D, 1.0 h, 34 g.
  **Unprinted when written: the rib's fit in the slot is untried.**

![splice bar](splice.png)
![two bars on a joint](splice-joint.png)

Checked in CAD only: the bar sits on the face without overlap, a 0.2 mm sideways shift makes the
rib touch a lip (0.15 mm clearance a side), and a 10 mm screw's shank runs clear in the slot.
The joint's strength is the bars' and the T-nuts' hold on 1.8 mm printed lips; it has not been
loaded.
