# Piston vacuum pump, revision 2

The original pump printed and assembled successfully. The new parts have been checked in CAD
and the TPU plate has been test-sliced. The seal, servo fit and pin retention still need bench tests.

![Sections through piston, gasket and SG90 hub](sections.png)

## Upgrade an existing pump

- Reuse the barrel, head, frame, base, rod, wrist pin, clip, bolts and TT stand.
- Print the new **crank** as well as the piston and your choice of handle, TT or SG90 hub.
  The old crank lacks the cross-hole. The rigid upgrade plate includes all three drives and one pin.
- Print the TPU plate once for two rings, a push-on keeper and the valve gasket.
  Use the new STLs or regenerate from source. Older sliced jobs still have the original parts.
- The overview images below show revision 1. Use the sections above for the revised details.

![the pump with its hand crank](preview.png)

| | |
|---|---|
| bore, stroke | 20 mm, 10 mm: 3.1 cm3 a turn |
| size | 102 x 102 x 130 mm on its base, barbs included |
| rigid parts | frame, base, barrel, head, crank, rod, piston, wrist pin, clip, hand crank, 7 bolts |
| TPU 95A parts | two O-rings, pin keeper and one 0.6 mm sheet that is the head gasket and both valves |
| motor drive | coupling, stand and 2 more bolts, in place of the hand crank |
| hose | 6 mm bore, pushed on a barb |

## How it works

The head is a sandwich: barrel end wall, TPU sheet, head. Two U-shaped slits in the sheet leave
two tongues, and each tongue is a one-way valve:

- **Inlet.** Its port is in the head, under the tongue's free end. The barrel's end wall has a
  pocket behind the tongue. When the piston goes down the tongue bends into the pocket and air
  comes in; when it goes up the tongue is pushed flat over the port.
- **Outlet.** The other way round: port in the barrel's end wall, pocket in the head.

The original port and pocket directions were correct. Each 3.2 mm port had only 0.7 mm
of cover at the free end. The revised sheet gives 1.1 mm nominal cover, 0.6 mm slits and
0.25 mm radial play around the bolt shoulders. The notch marks the corner nearest the
collared inlet. In the diagram the dark circles show ports in the rigid parts. Do not
punch holes in the tongues. Check both U cuts are free and the tongues spring back flat.

A 7 mm head and 7.4 mm shoulders leave 0.4 mm at the stops for the 0.6 mm gasket.
That is up to one third compression locally. Tighten evenly by hand and check for bowing.
If the valves bind when clamped, check sheet thickness and face flatness before changing
the piston. A 0.4 mm sheet alone would remove the designed preload.

The two TPU rings have a rounded section with small printing flats. The 16.5 mm groove
root and 20 mm bore leave 1.75 mm radially. A 2 mm section gives about 12.5% nominal
squeeze before stretch and print error. The 2.4 mm groove floors leave room for the rings
to spread. The skirt guides the piston with 0.3 mm radial clearance.

**The inlet is the barb with a collar round its foot.** Put the hose to be emptied on that one.
The other barb blows.

## Putting it together

`piston-vacuum-pump.assemble` is the build plan (19 steps, nothing has to be turned over). In short:

1. Stand the frame on the base and screw in the two foot bolts.
2. Push the crank through the frame from the front and snap the clip on its groove behind.
3. Rod on the crank, then the crank bolt through the rod's big eye. Finger tight: the rod must turn.
4. Roll both rings over the crown, far groove first. Untwist each ring. Either face can go up.
5. Piston over the rod's small eye, wrist pin through both. Nothing holds the pin yet; the barrel will.
6. Lower the barrel over the piston. Use a thin smear of TPU-compatible grease on the rings.
   Two wing bolts hold it to the frame.
7. Gasket, head, two head bolts. Align the notch with the collared inlet. Check the free ends cover the round ports.
8. Slide the chosen adapter over the rear hex. Line up the holes, insert the pin and
   push the TPU keeper onto the exposed end. The hex carries torque. The pin stops
   the adapter sliding off but leaves some rotational play. Do not drill the motor.
   For a more positive retainer try an M3 × 30 bolt and locknut through the 24 mm hub.
   Check nut engagement and clearance through a full turn. Do not crush the hub.

All seven bolts are the same, with a 19 mm hexagon head to turn by hand.

## SG90 micro servo

Try the small `servo_coupon` first. The Ø4.95 × 4.4 mm smooth pilot relies on the
spline imprinting the plastic. It is not a cut spline. Check the actual shaft and adjust
`servo_r` and `servo_depth` if needed. Stop if it requires force or wobbles.
Fit the original horn screw through the open hex before attaching the hub to the crank.
Check the screw reaches through the 2 mm web without bottoming and that its head fits
the Ø7 mm recess with 3.5 mm available before the crank tip. The through hole is Ø2.6 mm.

Support the servo body independently with its axis aligned to the crank. The TT stand is
for the gearmotor only. A positional SG90 can rock the crank between stroke ends within
its travel limits. Use a continuous-rotation servo for full revolutions. Test by hand
first and start unloaded. Available torque under vacuum is unverified.

## TT motor drive

![with the motor stand](motor.png)

The coupling goes on the hexagon in place of the hand crank, the stand is bolted to the back of
the base with two more bolts, and the motor lies in it on its long edge with its shaft in the
coupling. A zip tie through the slot under the seat holds it down.

- The shaft's slot is **looser than before**: 0.25 mm on the round and 0.3 mm on each flat
  (5.9 across the round, 4.3 across the flats, for a 5.4 / 3.7 shaft). The engine and the wire
  winder used 0.15 a side, and that was tight.
- The motor's sizes are the usual TT gear motor's and were **not measured**: body 64 x 22.5 x 18.8,
  shaft 11.25 mm from the gearbox end. Check yours against `seat` and `ax_h` in `pump.coscad`
  before printing the stand.
- A 1:48 TT motor gives about 200 rpm at 6 V with no load, so about 0.6 litres a minute of free
  air at best.
- **The motor is too weak for a deep vacuum.** Against a full vacuum the piston pulls with 32 N,
  which is 0.16 N m at the crank's worst angle; a TT motor stalls at about 0.08 N m at 6 V. So on
  paper it stops at about half an atmosphere, and sooner with the seal's friction. A hand on the
  30 mm crank needs only 5 N. For more from the motor, reduce `throw` (the torque falls with it).

## Printing

Use 0.2 mm layers. Print the rings flat and keep the gasket faces smooth.

| folder | plate | material | notes |
|---|---|---|---|
| `upgrade/` | `plate_upgrade` | PETG or PLA | existing pump, all three adapters |
| `main/` | `plate_main` | PETG or PLA | hand and TT drives, 4 walls. The barrel prints head end down so the valve face is the bed's finish |
| `bolts/` | `plate_bolts` | same | 9 bolts, solid, on their own plate |
| `stand/` | `plate_stand` | same | only for the motor |
| `tpu/` | `plate_tpu` | TPU 95A | two rings, keeper and sheet (3 layers), solid |

No supports anywhere. The job files name PETG and the X1C's TPU preset; change them to what is loaded.

## Checks and first run

The rigid upgrade, main and TPU plates have 6, 12 and 4 closed bed-contacting parts.
The assembly planner found 19 steps without flipping. The only reported overlaps were
the six modeled bolt/thread pairs. Piston, rod and barrel cleared one another every
5 degrees through a revolution. The pin fit all three hubs in CAD. Installed rings and
keeper in the assembly are envelopes, not simulated TPU deformation. Both slits cleared
the opposing pockets and the X1C slice kept separate boundaries for both flaps on all
three layers.

1. Turn by hand with both barbs open. If stiff, check for burrs or twisted rings.
   Compare one crown ring, then two lighter `seal_light` rings (1.9 mm section,
   about 8% nominal squeeze). Do not use motor torque to overcome binding.
2. Use a syringe and hose to check airflow through the assembled head with piston out.
   Air should enter the barrel via the collared barb and leave via the plain barb.
   Check the reverse directions for leakage. Keep grease off the flap seats.
3. Refit the piston. Compare vacuum decay at the same fixed crank position with a
   gauge on the inlet. To isolate piston leakage, test the barrel with a sealed
   temporary face and gauge connection in place of the valve stack. Check hoses,
   gasket edges and printed walls separately. No vacuum or flow rating is established.
