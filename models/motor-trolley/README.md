# Motor trolley (draft 0, 2026-12-31, drawn, checked and sliced, not printed)

A four-wheeled trolley, 204 long, 128 wide, 50 tall. One small DC motor drives the front axle
through a three-stage printed gearbox that comes out as one unit. Behind it is a battery bay with
an electronics tray for a lid. Everything is printed except the motor, the breadboard, the
ESP32-C3 Super Mini and the battery: no screws, bearings or rods to buy.

![assembled](trolley_asm.png)
![gear train, motor plate off](gearbox-open_asm.png)

## Assumptions

These were not given and were chosen here. Each one names what changes if it is wrong.

| Assumed | Why | If it is wrong |
|---|---|---|
| The motor is the bare DC motor of [../dc-hobby-rack](../dc-hobby-rack/README.md): 19.7 x 14.8 mm can, 29.4 long, 2 mm shaft | "The red one, not the servo nor the yellow hobby motor": it is the only other motor in this repository. Owner, 2026-12-31: "I think so" | [plate.coscad](plate.coscad) (the sleeve) and [pinion.coscad](pinion.coscad) (the bore) |
| Its shaft reaches at least 6.7 mm beyond the front face | the rack drive's pinion sat there | the pinion's place on the shaft, or the plate's web |
| About 10 000 rpm under load at 5 V, about 3 N mm at stall | typical for this kind of motor; not measured | speed (about 1 m/s) and push (about 2 N); PWM covers too fast, nothing covers too weak |
| The breadboard is no bigger than 47 x 35 mm | the size of a 100-point board was not to hand; a 170-point board is 47 x 35 | the frame on [tray.coscad](tray.coscad) |
| The C3 has no header pins underneath | a board with pins down plugs into the breadboard instead | the cradle on the tray |
| The battery fits in 84 x 64 x 21 mm | the battery is not chosen yet | the bay's length (the rear axle moves with it) or the rails' height |
| One motor drives both front wheels on one axle | "the front two wheels have a small simple gearbox driven by a 5 V DC motor" | a second gearbox, mirrored, and a split axle |
| It runs on floors and desks | 44 mm wheels leave 3.5 mm under the gearbox | bigger wheels |
| PLA for everything but the tyres | the fits used were proven in PLA or PETG | none: PETG prints the same files |

## Parts

| Part | File | Count | What it is |
|---|---|---|---|
| Chassis | `chassis.coscad` | 1 | two rails, floor, two crossmembers; snap blades and hooks for the tray |
| Tray | `tray.coscad` | 1 | lid of the battery bay; breadboard frame, C3 cradle, lead hole |
| Gearbox case | `case.coscad` | 1 | far wall and side walls, three tapped bosses, tongue |
| Gearbox motor plate | `plate.coscad` | 1 | near wall with the motor's sleeve |
| Motor pinion | `pinion.coscad` | 1 | 10 teeth, pressed on the 2 mm shaft |
| Gear A, gear B | `gear-a.coscad`, `gear-b.coscad` | 1 each | 28/10 and 29/10 cluster gears on 4 mm pins |
| Gear D | `gear-d.coscad` | 1 | 30 teeth on the front axle, driven by the axle's flat |
| Spacer, gear pins, screws | `spacer.coscad`, `gear-pin.coscad`, `screw.coscad` | 1, 2, 3 | inside and on the gearbox |
| Axle | `axle.coscad` | 2 | r 3.9 bar with a flat and two cross holes, front and rear the same |
| Wheel, washer, wheel pin | `wheel.coscad`, `washer.coscad`, `wheel-pin.coscad` | 4 each | spoked wheel pinned to the axle |
| Tyre | `tyre.coscad` | 4 | TPU 95A, the rev 2 tyre of [../one-wheel-suspension](../one-wheel-suspension/README.md), unchanged |

`motor.coscad`, `breadboard.coscad` and `c3.coscad` are stand-ins for the bought parts.
[trolley.assemble](trolley.assemble) is the whole trolley, [gearbox.assemble](gearbox.assemble) the
gearbox alone.

The build plan (`coscad plan`, the manual's builds page "trolley-build") is
[trolley-build.assemble](trolley-build.assemble): the same parts in the same places, with the
gearbox as a planned unit ([gearbox-build.assemble](gearbox-build.assemble)) and the motor plate
with its motor and pinion as a unit inside that ([motor-plate.assemble](motor-plate.assemble)).
Each file's header says where the plan differs from the hardware: the printed gearbox screws
appear as "M6x13" screws, the tray's hinge-and-snap is not checked, and tyres are shown going on
after their wheels.

## Gearbox

Module 1, 20 degree teeth. Motor pinion 10 -> gear A 28, its pinion 10 -> gear B 29, its pinion 10 ->
gear D 30 on the axle: 2.8 x 2.9 x 3.0 = **24.4 to 1**. Each centre distance is the pitch radii
plus 0.35.

That ratio is what fits, not what was aimed for: a big gear may not reach the next shaft, and gear D
may not reach the ground, so three stages on 44 mm wheels stop at about 25 to 1.

To build it: lay the case on its back; push the two pins into their sockets; drop in gear D, then
gear B (pinion down), gear A (hub down) and the spacer on pin 2. Push the motor into the plate's
sleeve, press the pinion onto the shaft from the other side until it is 0.5 off the plate, lower
the plate onto the case and turn in the three screws.

**Taking it off the trolley:** pull the pin from one front wheel, take that wheel and washer off,
slide the axle out the other side, pull the gearbox forward 6 mm (its tongue leaves the
crossmember) and lift it out. Nothing inside comes loose: the gears are shut in the case. The front
axle is the only thing that holds the gearbox in.

## Wheels

A wheel is held and driven by one 4 mm pin through its hub and the axle, outside the wheel where a
finger reaches it. Pull the pin and the wheel slides off. All four wheels, both axles, the pins and
the washers are the same parts. The front wheels turn together (no differential), so the trolley
scrubs a little in a turn; it is built to go straight.

## Battery and electronics

- **Battery bay**: 84 x 64 mm, 21 deep, under the tray. No battery is drawn. A 9 V block fits
  (48.5 x 26.5 x 17.5). Holders for AAA or AA cells and 18650 holders vary by maker: measure before
  choosing; anything up to 84 x 64 x 21 goes in.
- **Tray**: back edge under the two hooks, front pressed down between the two snap blades. Pull
  the blades apart to lift it.
- **Breadboard frame**: 48 x 36 inside, sized for a 170-point mini board (47 x 35). I do not have
  the size of the 100-point board; it is smaller, so it sticks inside the frame on its foam pad.
  Tell me its size and the frame can be made to fit it.
- **C3 cradle**: 18.4 x 22.9 inside for the 18 x 22.5 board, open at one end for the USB-C plug, with
  two slots for a small cable tie. It holds a board without header pins underneath (pins up, or wires
  soldered on); a board with pins down plugs into the breadboard instead.
- A GPIO pin cannot run the motor directly. Put a driver between them on the breadboard: a logic-level
  MOSFET with a diode across the motor for one direction, or a small H-bridge module for both.

## Fits

| Fit | Value | From |
|---|---|---|
| Motor in sleeve | section + 0.3, two r 0.55 ribs | proven, dc-hobby-rack rev 2 |
| Pinion on the 2 mm shaft | 2.30 bore | proven, dc-hobby-rack rev 2 (X1C, PLA) |
| Axle in rear rails, in the gearbox walls, in the wheels | r 4.15 on r 3.9 | proven running fit (8 mm shafts; push toy axle) |
| Wheel pin in hub and axle | r 2.1 on r 2 | proven, push toy pin |
| Tyre on rim | r 18 on r 18.5, rev 2 lips | proven, push toy |
| Screws | size 6: pitch 2, nut +0.3 radial, +0.15 a flank; 0.6 radial clearance hole | proven in PETG (bolt test); new in PLA |
| Snap blades | 1.6 thick, 12 wide, 10 bend, 0.6 ridge | lid tabs of the 1U box coupon, new shape here |
| Gears on 4 mm pins | bore r 2.3 | new |
| Pins in wall sockets | r 2.15, 2.2 deep | new |
| Gear D on the axle | axle section + 0.2 | new |
| Gear centre distance | pitch + 0.35 (0.28 mm backlash) | new for module 1 |
| Front rail holes | r 4.4 (loose on purpose) | new |
| Tongue in slot | 0.3 a side | new |

## Checked

- `coscad check trolley.assemble`: the only overlaps are the four tyres stretched on their rims
  (meant). `coscad check gearbox.assemble`: the only overlap is the two sleeve ribs gripping the
  motor (2.5 mm3, meant). The gears clear each other by 0.13 as drawn.
- `coscad analyze gears mesh/mesh-a.json`, `mesh-b.json`, `mesh-d.json`: verdict ok for all three, no
  interference with the 10-tooth pinions, 0.28 mm backlash at the pitch line, always at least one
  tooth pair in contact. Lewis safety 13 at the last stage, for an assumed 3 N mm at the motor.
- `coscad next --strict` on the four beds in `print/`: exit 0, no printability warnings.

## Print jobs (sliced and queued 2026-12-31)

| job | bed | printer, filament | time | filament |
|---|---|---|---|---|
| `trolley-frame` | chassis, tray, both axles | A1, SUNLU PLA+ | 1.72 h | 50.6 g |
| `trolley-gearbox` | case, motor plate, gears A, B, D, four wheels | A1, SUNLU PLA+ | 3.51 h | 83.7 g |
| `trolley-small` | four screws (one spare), pinion, spacer, two gear pins, four washers, five wheel pins (one spare) | A1, SUNLU PLA+ | 0.47 h | 4.9 g |
| `trolley-tyres` | four tyres | X1C, TPU 95A | 3.6 h | 42.5 g |
| `trolley-gearbox-petg` | the gearbox bed again | X2D, PETG | 3.25 h | 85 g |

- Sent so far (2027-01-01): the small parts printed on the A1. The gearbox bed failed on the A1 at
  layer 12 of 120 because the filament spool stuck and could not turn, not because of the model.
  It is sliced again for the X2D in PETG (`print/trolley-gearbox-petg.assemble`); the press fits
  and gear clearances were chosen for PLA and are untried in PETG.
- The job files, packed beds and slices under `print/` are not in the repository: `coscad next`
  on each `print/*.assemble` writes the beds again.
- 4 walls and 40 % infill on the gearbox and small beds; the frame is the preset's default.
- The small parts have a bed of their own: the slicing check flags the pins, the spacer and the
  standing screws as holding the bed weakly, and standing threaded parts are printed apart anyway.
- The chassis floor is slotted and the tray's underside grooved so neither lies on the A1's smooth
  plate as one large unbroken face.
- The four tyres print together, layer by layer, so the nozzle travels between them: this TPU
  strung on travels before. Printing them one at a time needs 70 mm between tyres.

## Not known

- Nothing is printed yet.
- **The motor's speed and torque are not measured.** If it turns about 10 000 rpm under load at 5 V,
  the trolley runs near 1 m/s at full power, which is fast: slow it with PWM. If it stalls at about
  3 N mm, the wheels push with about 2 N. Both figures are typical for this kind of motor, not this one.
- Gear A turns a few thousand rpm on a printed PLA pin. A drop of grease helps; if the pin wears,
  a 4 mm rod or the shank of an M4 screw fits in its place.
- Ground clearance under the gearbox is 3.5 mm: for floors and desks, not carpet.
- Whether a 0.6 mm snap ridge and a 45 degree hook hold the tray when the trolley is turned over.
