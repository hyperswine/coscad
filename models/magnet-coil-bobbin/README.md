# Magnet coil bobbin

A winding former for the coil of the pulse magnet board
(`pcb-planner`, `src/designs/magnet.fpr`): 200 turns of 0.5 mm enamelled
wire, 30 mm long.

- `bobbin.coscad`: 12.4 mm winding tube (1 mm wall) with a fixed 26 mm
  flange and a 10.3 mm bore. Print flange down.
- `cap.coscad`: the other flange. Its 2 mm cup slides over the tube end
  (0.1 mm radial clearance) and bottoms on it, so the winding length is
  always 30 mm. Print cup up.
- Each flange has a 1.4 mm slot for a lead.

Wind with the cap taped or glued on. To take the coil off the former,
pull the cap and slide the coil out; tape or varnish it first so the
turns hold together. Left on, the bore takes a 10 mm rod or M10 bolt as
an iron core, which strengthens the field well beyond the air-core
90 mT the board's notes work out.

200 turns are about four layers: the finished coil is about 17 mm across,
inside the 26 mm flanges. On a 12.4 mm tube the wire is about 9 m long,
about 0.8 ohm, above the board's 0.3 ohm minimum.

Checks (2026-12-18): `coscad stl` volumes 2069 and 1666 mm3 (hand
estimate 2074 and 1670); `coscad check coil.assemble`: no overlaps,
bobbin x cap contact only. Not printed yet; the cup fit is unproven.

## Revision 2: a screw-on flange (`rev2/`)

The loose flange is now a nut, so it stays on while winding and comes
off to free the coil.

- `rev2/bobbin.coscad`: 12 mm winding tube, 30 mm between the flanges,
  hex fixed flange 26 mm across the flats. The tube's last 8 mm carry a
  thread no wider than the tube, so the finished coil slides off over it.
  Print flange down.
- `rev2/nut.coscad`: a 10 mm thick hex flange that screws on until the
  tube's end meets its 2 mm roof, which sets the 30 mm winding length.
  Print roof down.
- The bore is 8.4 mm (it was 10.3): an M8 bolt, an 8 mm rod or a nail
  goes through both parts as the core. The smaller bore leaves 0.85 mm of
  wall under the thread. A long M8 bolt with a nut also makes an arbor for
  winding in a drill.
- Start lead: the slot in the fixed flange, at the tube. Finish lead: the
  slot in the nut, outside its thread.

Thread: size 12 from `models/petg-bolt-test` (pitch 3, root r5.05, crest
r6.0; nut +0.35 radial, +0.18 a flank), proven in PETG printed upright.

Checks (2026-12-21): `coscad stl` volumes 3065 and 4728 mm3 (hand estimate
for the bobbin about 3100); `coscad check rev2/coil.assemble`: no overlap
with the nut seated (turned 105 degrees), overlap when it is turned or
moved off that seat; `coscad next --strict`: no warnings. Sliced for the
X1C in PETG: about 1 h, 6 g. Printed 2026-12-21 on the X1C in
PETG: the nut fits and screws on fine, so the 0.85 mm wall under the thread
prints well enough for this. Not yet wound.
