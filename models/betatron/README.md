# Betatron model

A desk model of a small ring accelerator with its control console and detector. It does nothing;
it looks the part. The ring with its pump is 191 x 147 x 42 mm; with the console and detector
set out as drawn the scene is 316 x 232 mm.

![closed](preview.png)
![open](preview-open.png)
![console face](preview-face.png)

- **Chamber:** a doughnut tube (orbit radius 55 mm) split at mid-height into two halves.
- **Field coils:** 50 single turns of 3.2 mm "wire" wound around the tube in six packs.
- **Flange joints:** four, each two discs with eight bolts.
- **Pump port and pump:** a side port with a model turbomolecular pump; its spigot plugs 14 mm
  into the port.
- **Electron gun:** inside, under the wiring header: a cathode block, grid and anode plates, and
  three pulses on the orbit ahead of it.
- **Deflector and opening:** two plates kick the beam out through the open extraction pipe.
- **Detector:** a "lead sheet" on a foot in front of the opening, with a ring where the beam lands.
- **Control console:** a sloped desk with twelve push buttons and four lamps, joined to the
  wiring header on the ring by four pieces of filament.

Lift the top half to see the orbit, the electron, the gun and the deflector.

## The buttons

The console face is one flat print. Each button hangs in its hole on three spiral arms
(1.2 x 1.2 mm, 240 degrees each), printed with the face, so there is nothing to assemble and it
springs back by itself. A pocket in the desk lets a button travel 1.8 mm and then stops it.
Print the face in PETG. A rough hand estimate puts the push at about 1 N at full travel and
the arm stress near 16 MPa; neither is measured.

## Parts

`betatron.coscad` holds everything. `main` is the whole scene; `open` is the same without the top
half. Five plates, none needs supports:

| definition | what | size on the bed | material |
|---|---|---|---|
| `plate_bottom` | bottom half with feet, split face down | 154 x 147 x 26 mm | PLA |
| `plate_top` | top half with the wiring header, split face down | 155 x 147 x 16 mm | PLA |
| `plate_small` | the beam (flat), the pump and the detector (standing) | 122 x 136 x 51 mm | PLA |
| `plate_desk` | the console desk | 96 x 84 x 31 mm | PLA |
| `plate_face` | the console face with its buttons | 96 x 86 x 6 mm | PETG |

## Assembly

1. Lay the beam in the bottom half: its five bars drop into the notches.
2. Push eight 10 mm pieces of 1.75 mm filament into the pin holes beside the flange joints.
3. Press the top half on, then plug the pump into the port.
4. Press the console face onto the desk's four pegs.
5. Cut four pieces of filament about 55 mm long and push them into the header (7 mm deep) and the
   back of the desk (8 mm deep).
6. Stand the detector in front of the extraction pipe.

## Checked

Every printed part is one body. The beam, pump, halves, detector, console and wires do not
overlap (intersections are empty or zero volume, and shifted controls are caught), and the face
sits on the desk without cutting into it. `analyze printcheck` raises no flags on any plate.

Not printed yet. Untested: the button feel, the pin and wire holes (2.0 mm for 1.75 mm filament),
the peg fit (3.8 mm pegs in 4.2 mm holes), and the pump spigot (0.2 mm clearance).
