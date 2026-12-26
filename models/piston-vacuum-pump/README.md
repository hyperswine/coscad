# Piston vacuum pump

A small one-cylinder vacuum pump, turned by a hand crank or a TT hobby gear motor. Everything is
printed: no screws, glue, springs or tools. **It has not been printed yet, so the fits and the
seals are untried.**

![the pump with its hand crank](preview.png)

| | |
|---|---|
| bore, stroke | 20 mm, 10 mm: 3.1 cm3 a turn |
| size | 102 x 102 x 130 mm on its base, barbs included |
| rigid parts | frame, base, barrel, head, crank, rod, piston, wrist pin, clip, hand crank, 7 bolts |
| TPU 95A parts | piston seal, and one 0.6 mm sheet that is the head gasket and both valves |
| motor drive | coupling, stand and 2 more bolts, in place of the hand crank |
| hose | 6 mm bore, pushed on a barb |

## How it works

The head is a sandwich: barrel end wall, TPU sheet, head. Two U-shaped slits in the sheet leave
two tongues, and each tongue is a one-way valve:

- **Inlet.** Its port is in the head, under the tongue's free end. The barrel's end wall has a
  pocket behind the tongue. When the piston goes down the tongue bends into the pocket and air
  comes in; when it goes up the tongue is pushed flat over the port.
- **Outlet.** The other way round: port in the barrel's end wall, pocket in the head.

The rest of the same sheet is squeezed between the two faces as the gasket. The two head bolts
have a shoulder that stops them when the sheet has been squeezed from 0.6 to 0.4 mm, so they cannot
be over-tightened.

The piston's seal is a TPU ring with a thin lip, 0.35 mm larger in radius than the bore. The lip
points towards the crank, so when the pump pulls a vacuum the outside air pushes the lip onto the
wall. The piston's skirt guides it (0.3 mm a side); the crown has 0.8 mm of air round it.

![cut through the middle](section.png)

**The inlet is the barb with a collar round its foot.** Put the hose to be emptied on that one.
The other barb blows.

## Putting it together

`piston-vacuum-pump.assemble` is the build plan (17 steps, nothing has to be turned over). In short:

1. Stand the frame on the base and screw in the two foot bolts.
2. Push the crank through the frame from the front and snap the clip on its groove behind.
3. Rod on the crank, then the crank bolt through the rod's big eye. Finger tight: the rod must turn.
4. Stretch the seal over the piston's crown into its groove, **lip towards the skirt**.
5. Piston over the rod's small eye, wrist pin through both. Nothing holds the pin yet; the barrel will.
6. Lower the barrel over the piston. A drop of light oil or silicone grease in the bore helps.
   Two wing bolts hold it to the frame.
7. Gasket, head, two head bolts. The gasket fits one way: each slit over its pocket.
8. Hand crank on the hexagon behind the frame.

All seven bolts are the same, with a 19 mm hexagon head to turn by hand.

## Motor drive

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

Four jobs, none sliced or sent yet:

| folder | plate | material | notes |
|---|---|---|---|
| `main/` | `plate_main` | PETG or PLA | 4 walls. The barrel prints head end down so the valve face is the bed's finish |
| `bolts/` | `plate_bolts` | same | 9 bolts, solid, on their own plate |
| `stand/` | `plate_stand` | same | only for the motor |
| `tpu/` | `plate_tpu` | TPU 95A | seal (lip down) and sheet (3 layers), solid |

No supports anywhere. The job files name PETG and the X1C's TPU preset; change them to what is loaded.

## What was checked, and what was not

- `coscad check` on the assembly: no part overlaps another, apart from 2 to 6 mm3 where a bolt's
  thread crosses its hole's thread. That comes from the angle the bolt is drawn at, and the
  one-cylinder engine's bolts show the same.
- The piston, seal stand-in, pin and rod were also checked against the barrel at the bottom of
  the stroke.
- `coscad plan` finds an order for every part.

Not known until it is printed:

- **Whether it holds a vacuum at all.** Printed TPU is not airtight by default, the bore has layer
  lines, and a 0.6 mm flap may not lie flat on its port. Expect a weak vacuum, not a laboratory one.
- The best it could do if nothing leaked: the space left above the piston at the top of the stroke
  (0.6 mm, plus the valve pockets) is about a ninth of the swept volume, so about 0.1 bar absolute.
- Seal friction. If the crank is too stiff, the lip is too proud: reduce the 10.35 in `seal`.
- The flaps' stiffness. If the pump moves no air, they are too stiff: print the sheet 0.4 thick
  (`sheet_t`), and change `head_t` so the head plus sheet is still 0.2 over the bolts' 7.4 shoulder.
- The thread, bearing and hexagon fits are the engine's, which printed and fitted in PLA; they
  are untried in PETG at this size.
