# Rail-mounted 300 g coupon bending test

Reusable fixture for checking whether a printed cantilever beam bends roughly as much as CoScad predicts. Bolts to the fixed-jaw 2020 accessory rail of [`../general-purpose-clamp/rail-body.coscad`](../general-purpose-clamp/rail-body.coscad).

## Parts

| File | Description | Print orientation | Volume |
| --- | --- | --- | --- |
| `coupon.coscad` | 104 mm flat strip (20 mm square root, 75 mm span to hole center, 18 mm round loading tab with 6 mm chamfered hole, 12 × 4 mm beam) | Flat (`▽bot`), solid | 5,081 mm³ |
| `holder-base.coscad` | 35 × 30 mm rail-mounted open bed (12.6 mm wide × 20 mm bed, 3.9 mm cheeks so a 4 mm coupon sits flush, 6.6 × 1.5 mm underside locating rib, M5 rail hole behind stop, two side-entry M5 captive nut slots; the three screw holes are teardrops so they print on its side without support) | On its side (`▽fwd`; `holder_base_side` in the plate) | 7,994 mm³ |
| `holder-cap.coscad` | 20 × 30 × 5 mm flat clamping cap with two M5 clearance holes, flush with bed front edge, 0.1 mm clearance above holder cheeks on a 4 mm coupon | Flat (`▽bot`) | 2,763 mm³ |
| `weight-cube.coscad` | 50 × 50 × 47 mm hollow ballast cube (~75 cm³ cavity, >300 g steel washer/nut capacity), central 8 mm clear tube, 20 mm × 7 mm underside washer/knot recess with support-free 2-layer bridge roof | Upright (`▽bot`) | 37,316 mm³ |
| `weight-lid.coscad` | 50 × 50 × 3 mm slip-fit fill lid (0.25 mm clearance per side, 4 mm centering skirt, 8 mm chamfered bore, pry notch) | Inverted (`▽top`) | 8,944 mm³ |
| `weight-solid.coscad` | 62.6 mm solid weight that needs no steel (about 296 g in PLA Basic at 100% infill): 1 mm chamfers on the vertical and top edges, 8 mm cord bore with a 1 mm chamfered top entrance, 20 mm × 10 mm underside washer/knot recess with a support-free bridge roof | Upright (`▽bot`), 100% infill | 239,243 mm³ |
| `hanger.coscad` | Rigid hanger for `weight-solid`, in place of the cord: a rod (18 × 3 mm head, 7 mm shank in the weight's bore, 4.8 mm through the coupon's hole, 12 mm of 5.6 mm thread) and a dome nut that seats in the hole's top chamfer; the plate has two rods and two nut fits | Rods on their heads, nuts grip down (`hanger_print`) | 3,358 mm³ rod, 819 mm³ nut |
| `cord-fit-scrap.coscad` | 40 × 20 × 6 mm quick fit-check bar with both 6 mm and 8 mm chamfered holes | Flat (`▽bot`) | 4,282 mm³ |

All parts are designed to print without supports. Every string entrance has a 1 mm × 45° chamfer.

## Hardware

- **Rail mount:** 1× M5 sliding 2020 T-nut + 1× **M5 × 12 mm** screw (with optional 1 mm washer). The holder bolt pad is 7.0 mm thick; the clamp's `rail-body.coscad` slot floor (`tipRelief`) is 6.5 mm below the rail face, leaving ~1.5 mm of tip clearance before bottoming out.
- **Holder cap:** 2× **M5 × 14 mm** screws + 2× M5 hex nuts (8 mm AF, 4 mm thick; slide into the side-entry slots in `holder-base` before fitting it to the rail). An M5 × 16 ends flush with the rail face, so use it only with a washer under the head. (M3 screws until 2026-12-04.)
- **Hanging assembly:** 1.5–2 mm braided cord, small washer + stopper knot on top of the coupon tab, fender/M6–M8 washer + stopper knot inside the cube's underside recess, steel washers/nuts adjusted so the complete hanging assembly weighs **300 g** (2.942 N). With `weight-solid` there is no steel: an M6 fender washer (18 mm) and the knot go in its recess, and M6 washers on the cord there trim it up to 300 g (see Solid 300 g weight). Or hang `weight-solid` on the printed rod and nut of `hanger.coscad`, with no cord, knots or washers (see Rigid hanger).

## Assemblies and commands

```sh
# Interference and contact verification against general-purpose-clamp/rail-body.coscad
coscad check models/coupon-bending-test/fixture.assemble

# Example: the holder, coupon and cap seated on the clamp rail (no weights); renders rail-example_asm.png
coscad check models/coupon-bending-test/rail-example.assemble
coscad design models/coupon-bending-test/rail-example.assemble

# First-prototype bed (coupon, holder base + cap, cord-fit scrap)
coscad next models/coupon-bending-test/prototype.assemble

# Full kit bed (adds 50 mm weight cube + lid)
coscad next models/coupon-bending-test/fixture.assemble

# The rigid hanger in place, cut in half along the coupon; renders hanger_asm.png
coscad design models/coupon-bending-test/hanger.assemble

# CoScad Hex20 FEA of the redesigned coupon (20 mm clamped root, 2.942 N at 6 mm hole center)
coscad stress models/coupon-bending-test/coupon-fea.assemble \
  --bonded models/coupon-bending-test/coupon-petg-analysis.json -o /tmp/coupon-petg-stress.json
```

`coscad check` confirms 0 overlaps and 0 clearance warnings, with contact only on the four mating pairs (`clamp × holder_base`, `holder_base × coupon`, `holder_cap × coupon`, `weight_cube × weight_lid`) and a 0.1 mm gap between `holder_cap` and the `holder_base` cheeks (0.8 mm before 2026-12-04). `rail-example.assemble` gives the same three contacts without the weights.

Note on `holder_base` printability: standing on `▽rt` gives a height/width ratio of 2.99 over the 11.7 mm narrowest base width, which triggers `coscad next`'s slenderness warning (`--strict`); keep `brim=5` enabled when slicing so the front span-defining edge prints flat against the bed without supports.

## CoScad FEA predictions (300 g / 2.942 N at x = 95 mm)

| Material | E (MPa) | ν | Cell size | Hole-center deflection (`x = 95 mm`) | Rectangular-beam baseline |
| --- | ---: | ---: | ---: | ---: | ---: |
| PETG (default) | 2100 | 0.38 | 2 mm (12,432 DOF) | **3.06 mm** | 3.08 mm |
| PETG (refined) | 2100 | 0.38 | 1 mm (79,080 DOF) | **3.08 mm** | 3.08 mm |
| PLA (default) | 3500 | 0.36 | 2 mm (12,432 DOF) | **1.84 mm** | 1.85 mm |

## Readout and first test

1. Bolt `holder-base` to the fixed-jaw rail (draw a pencil witness line across holder and rail to check for movement). Seat `coupon` against the rear stop and snug `holder-cap`. Place an index card fixed to the table beside the loading tab without touching it.
2. With the 300 g weight supported, mark the unloaded height at the 6 mm hole center, then draw a second line **3 mm below** it (for PETG; ~1.8 mm for PLA).
   A first PLA reading, taken from photographs instead, is under "First PLA result" below.
3. Gently lower the weight until the cord carries the full load, read after **5 seconds**, then lift the weight and confirm return to the unloaded mark.
4. Repeat once. If readings disagree, check for coupon slip or holder rotation; if the rail mount flexes, clamp the same coupon directly to the tabletop for comparison.

## Printing the prototype plate (2026-12-02)

`print.json` prints the four parts of `prototype.assemble` from
[prototype-plate.coscad](prototype-plate.coscad), which holds the part files' definitions
(prefixed) in their print orientations, because a `.coscad` file cannot include another. Keep
it in step with the part files.

```
sol models/print.sol slice coupon-bending-test --printer p1s --job p1s-prototype --colour "#00AE42"
```

- Solid: 4 walls, 100% zig-zag infill at 0 degrees, so the coupon's lines run along the beam.
  Record these with any deflection reading; the coupon's stiffness depends on them.
- Mouse-ear pads (0.2 mm discs) are modelled at the holder base's four footprint corners and
  at the coupon's clamped end, because the Bambu command-line slicer draws no `brim_ears`.
- P1S, Bambu PETG Basic, textured plate 70 C, nozzle 255 C: 1.08 h, about 25 g. Sent
  2026-12-02 (`p1s-prototype/print-run.json`).

### Outcome of the prototype plate, and the holder base on its side (2026-12-03)

The plate printed. The owner reported the holder base, printed standing on its front
face, sagged at its top so the coupon could not be fitted properly. In that orientation
the G-code bridges four times; the one that matters is the rear stop at 20 mm, which
closes the end of the 12.6 x 3.2 mm coupon slot and was printed as a 12.6 mm bridge over
it, sagging into the slot where the coupon's root should seat. (The others are the tops
of the M3 nut slots at 12 to 13 mm and of the M5 hole at 31 mm.)

`holder-base-side/print.json` prints the holder base alone, lying on its side (the
y = -15 face down, `holder_base_side` in `prototype-plate.coscad`). The rear stop, the
slot floor and the cheeks are then vertical walls, and the longest bridge is 3.2 mm (the
cheek over the slot); the rest are the tops of the round M3 and M5 holes. 30 mm tall on
a 35 x 10.2 mm face, ears at both ends. P1S, 0.67 h. `prototype.assemble` and
`fixture.assemble` now give it `▽fwd` instead of `▽rt`. Printed 2026-12-03 (`holder-base-side/p1s`): the owner
reported overhangs still printed badly.

**With tree supports (`holder-base-side/p1s-trees`, 2026-12-03).** The same side-lying
holder base, sliced with `--set` values recorded in its `job.json`: tree(auto) supports
from the bed and from the part, threshold 50 degrees (more conservative than the 30
default: any face flatter than 50 degrees from horizontal is supported), 0.2 mm top and
bottom gaps, 0.35 mm from the walls, two interface layers. Supports reach from the bed to
27 mm, under the slot cheek and the tops of the M3 and M5 holes, so some sit inside those
holes and need clearing after. 0.7 h. Sent to the P1S 2026-12-03.

**Surface (owner, 2026-12-09):** every P1S PETG print of this holder base came out with a surface that
looks and feels melted, more like moulded plastic. Photo and settings in
[PETG-BASIC-OBSERVATIONS](../../docs/2026-12-09-PETG-BASIC-OBSERVATIONS.md).


## PLA set on the X1C (2026-12-04)

`pla/print.json` prints the same set in Bambu PLA Basic: the coupon, the holder cap and the
cord-fit bar as on the PETG plate, and the holder base lying on its side with the tree-support
settings of `holder-base-side/p1s-trees` (the supports apply to the whole plate, so the hole
chamfers of the coupon and cord-fit bar may get small supports too). The side-lying holder base
overlaps the cap in the plate layout, so its part expression moves it 27 mm along -y.

```
sol models/print.sol slice models/coupon-bending-test/pla --printer x1c --colour "#FFFFFF"
```

X1C, white PLA Basic on the external spool: 0.81 h, 25.9 g, 150 layers. Sent 2026-12-04
(`pla/x1c/print-run.json`); reached layer 1. Outcome not yet known.

## Revision 2: flush coupon, M5 cap screws, bed-only supports (2026-12-04)

The PLA set printed. Changes since, all in `holder-base.coscad` and `holder-cap.coscad` (and their
copies in `prototype-plate.coscad`):

- **Flush coupon.** The cheeks and rear stop rise from Z = 10.2 to 10.9, so a 4 mm coupon sits flush
  in the bed. They stop 0.1 mm short of its top so the cap still clamps the coupon, not the cheeks.
- **M5 cap screws with captive nuts.** The cap screws are M5 (5.5 mm clearance holes at Y = ±10.5)
  and each goes into an M5 hex nut in a side-entry slot in the holder base. The slot is an 8.4 mm
  channel that ends in a 45-degree gable, so the nut's flats ride on the walls and its corners stop
  within 0.3 mm of the screw axis. The rail screw is unchanged: M5 × 12 into a 2020 sliding T-nut.
- **No supports inside holes.** Printed on its side, the holder's rail hole and cap-screw holes run
  sideways. Tree supports "on the build plate only" still reached into them from the bed and into
  the lower nut slot, so the holes are now teardrops (45-degree flanks, 1.1 mm flat top) and the slot
  ends in a gable instead of a flat ceiling or a 30-degree hex roof. The support threshold went from
  50 to 30 degrees so the 45-degree chamfers of the coupon and cord-fit holes are not supported either.
- **`rail-example.assemble`** places the holder base, coupon and cap on the clamp's fixed-jaw rail.
  `coscad check` gives contact only at clamp × holder base, holder base × coupon and cap × coupon,
  with no overlaps; [rail-example_asm.png](rail-example_asm.png) is the assembled view.

`pla/print.json` now uses tree(auto) supports from the build plate only (`support_on_build_plate_only`
1, threshold 30). Sliced for the X1C in white PLA Basic into `pla/x1c-v2/`:

```
sol models/print.sol slice coupon-bending-test/pla --printer x1c --colour "#FFFFFF" --job x1c-v2
```

0.79 h, 25.6 g, 150 layers. The G-code's support paths all lie in the open coupon slot of the holder
base, under the cheek that overhangs it (contact layers at 21.0 to 21.2 mm); none are in the screw
holes, nut slots, or the coupon and cord-fit holes. Sent to the X1C 2026-12-04
(`pla/x1c-v2/print-run.json`); the outcome is not recorded here.

## Solid 300 g weight (2026-12-06)

[`weight-solid.coscad`](weight-solid.coscad) is a weight you print, instead of filling the hollow
cube with more than 300 g of steel. It is a 62.6 mm solid cube of Bambu PLA Basic (1.26 g/cm³)
with the hollow cube's cord path:

- an 8 mm bore from the top, with a 1 mm chamfer at its entrance;
- a 20 mm wide, 10 mm deep underside recess for an M6 fender washer and the stopper knot.

The recess roof prints without supports as three one-layer bridges: a 20 × 10 slot, a 10 × 10
square, then the bore.

The slicer set the side. The cube alone is 296.2 g. The M6 fender washer (about 2.8 g), the small
washer on the coupon tab and the cord add about 4 g, which brings the hanging assembly to about
300 g. A 62 mm cube gave 287.7 g: the slicer's estimate is about 98% of volume × 1.26 g/cm³, which
is PLA Basic's flow ratio. 62.6 mm is also a whole number of 0.2 mm layers (313), so the top face is
not cut mid-layer.

```
sol models/print.sol slice coupon-bending-test/weight-solid --printer x1c --colour "#FFFFFF"
```

- **Slice:** X1C, white PLA Basic on the external spool (629.8 g left by the ledger). 3 walls,
  100% zig-zag infill, no supports, and mouse-ear pads (0.2 mm discs) modelled at the four corners.
  4 h 15 min, 296.2 g, 313 layers. The only bridges in the G-code are the three roof layers
  (Z 10.0-10.6). Sent to the X1C 2026-12-06 at 22:10 (`weight-solid/x1c/print-run.json`); it
  passed its first layer.
- **Weighing:** weigh the cube with its cord, both washers and both knots on a kitchen scale.
  - Under 300 g: add M6 washers (about 1 g each) on the cord inside the recess, above the knot.
    There is room for about two.
  - Over 300 g, or if you would rather not trim: scale the prediction by the measured mass *m*.
    For the PLA coupon that is 1.84 mm × *m* / 300 g.

## Rigid hanger (2026-12-06)

[`hanger.coscad`](hanger.coscad) hangs `weight-solid` from the coupon on a printed rod and nut
instead of a cord. There are no knots to tie, nothing to stretch, and the load stays on the hole's
axis.

![the hanger in place, cut in half along the coupon](hanger_asm.png)

- **Rod.** An 18 mm round head 3 mm thick, then a 7 mm shank that fills the weight's 8 mm bore.
  A 45-degree step takes it down to 4.8 mm where it passes through the coupon's 6 mm hole (0.6 mm
  clear all round), and it ends in 12 mm of 5.2 mm thread, the belt crank's section (ridges 3 mm
  apart, 0.95 mm deep). It is 80.8 mm long. It goes up through the weight from the underside
  recess, and the weight hangs with the recess roof resting on the rod's head.
- **Dome nut.** A hex grip 12.1 mm across the flats and 6 mm tall, over part of a 10 mm sphere.
  The sphere sits in the 45-degree chamfer at the top of the coupon's hole and touches it on a
  7.1 mm circle. A sphere resting in a round seat pushes through its own centre, and that centre is
  on the hole's axis. So the load stays at x = 95 mm while the coupon bends and tilts under it. A
  rod fixed to the coupon would tilt with it and swing the weight towards the root, which for PLA
  would give about 3% less deflection than the prediction.
- **Two nuts.** Nut a has the belt crank's thread fit (0.35 mm radial, 0.18 mm per flank). Nut b is
  cut 0.1 mm looser on both and has a notch in one corner. Use whichever turns freely on the rod.
- **The gap.** With the nut screwed down to its stop (its thread against the end of the shank),
  the weight hangs 10 mm below the coupon.

The rod and one nut weigh about 5 g (the slicer gives 9.8 g for two of each), so the cube, rod and
nut come to about 301 g.

**Fitting and reading:**

1. Try both nuts on a rod and keep the one that turns freely.
2. With the coupon clamped and nothing on it, mark its unloaded height (Readout, steps 1 and 2).
3. Push the rod up through the weight from underneath, thread first, until its head is in the
   recess.
4. Hold the weight under the coupon and pass the thread up through the 6 mm hole from below. Screw
   the nut on, dome down, until it stops. Press the rod's head up against the roof with a
   fingertip so the rod does not turn with the nut.
5. Lower the weight slowly until the nut settles into the chamfer and carries it. Read after 5
   seconds.
6. To unload, lift the weight: the roof leaves the rod's head, and only the rod and nut stay on the
   coupon. Their 5 g bends it about 0.03 mm (0.05 mm in PETG), too little to see against the mark.

**Weighing.** Weigh the cube, rod and nut together.
- Under 300 g: slip M8 washers (about 1.8 g each) over the rod on top of its head. Up to four fit
  in the recess, and each lowers the weight 1.6 mm.
- Over 300 g, the likely case: scale the prediction by the measured mass *m*, as above.

**Friction in the seat.** As the coupon tilts, the dome rubbing in the chamfer can resist with at
most about μ N r = 0.3 × 2.94 N × 3.5 mm ≈ 3 N·mm. That would reduce the deflection by 2% at most. A
drop of oil in the chamfer and a light tap on the coupon before reading bring it down.

**Checked in the model** (the weight, coupon, rod and nut as placed in `hanger.coscad`, intersected
with the kernel):

- The thread turns freely over a 125-degree window of nut angle, 1.04 mm of axial play. That is the
  same play as the belt crank's thread.
- The parts touch only where intended. The dome rests on the chamfer and the rod's head on the
  recess roof: moving either 0.05 mm further in makes them overlap. The rod is clear of the coupon
  and the weight, and the nut is clear of the weight. The nut sits 0.07 mm above its stop.
- Tilting the coupon about the sphere's centre: the rod stays clear of the hole up to ±5° and
  touches it at 6°, and the dome stays seated. The coupon's predicted slope at the hole is about 2°
  for PLA and 3.5° for PETG.
- `coscad check` on a copy of `fixture.assemble` with `weight-solid`, the rod and the nut in
  place: no overlaps, and contact only at clamp × holder base, holder base × coupon, cap × coupon,
  coupon × nut and weight × rod.

**Print.** `hanger/print.json` puts two rods (standing on their heads, with mouse-ear pads round
each head) and both nuts (grip down) on one plate. PLA, 0.2 mm layers, 4 walls, 25% gyroid, no
supports:

```
sol models/print.sol slice coupon-bending-test/hanger --printer a1 --colour "#FFFFFF"
```

A1, white PLA Basic from the AMS: 1.07 h, 9.8 g, 404 layers, no support paths. Sent 2026-12-06 at
23:05 (`hanger/a1/print-run.json`); it started its first layer with no errors.

### Thicker thread, PETG (2026-12-07)

The PLA rod snapped in its thread just below the nut, where the load passes through the thread's
3.3 mm core with the layers lying across it. Two changes:

- **Thread 5.6 mm, core 3.7 mm** (was 5.2 and 3.3): 26% more area and 41% more bending strength.
  The section and pitch are unchanged, and 5.6 mm still passes the coupon's 6 mm hole.
- **Dome R 5.3** (was 5): it touches the chamfer on a 7.5 mm circle and keeps 0.6 mm of dome between
  the thread and that circle. The gap between weight and coupon stays 10 mm.

The dimensions in the section above are the first version's. Checked again in the model: the rod
is clear of the coupon and the weight, both nuts are clear of the rod at the meshing angle and
60 degrees either side of it, the dome rests on the chamfer and the head on the recess roof, and
the nut meets its stop within 0.1 mm below its seated height. The tilt range and `coscad check`
were not re-run.

`hanger-petg/print.json` is the same plate in black PETG with solid infill, for the X2D's textured
plate: 1.51 h, 9.7 g, 404 layers, no support paths. Sent 2026-12-07 at 14:09
(`hanger-petg/x2d/print-run.json`); it started its first layer with no new errors. The older PLA
nuts do not fit the new rod.

## First PLA result, from photographs (2026-12-07)

The printed white PLA coupon and holder on the clamp, loaded with `weight-solid` on the
rigid hanger. Read from four of the owner's phone photographs, two loaded and two unloaded, each
from a different camera position. No index card was used.

| | Unloaded | Loaded |
| --- | --- | --- |
| Coupon's tilt against the holder, where it leaves it | 0.1° (±0.25°) | 0.4° (±0.25°) |
| Bending along the 75 mm span, at the hole | none (straight within 0.1 mm) | 2.0 mm (±0.3 mm) |

- **Bending: 2.0 mm (±0.3 mm)**, against the 1.84 mm predicted. The two loaded photographs gave
  1.97 and 2.05 mm.
- **Root rotation: about 0.3° under load** (anywhere from 0° to 0.6°), which lowers the hole by a
  further 0.4 mm or so. It is the coupon rocking in its slot or the holder flexing; the FEA clamps
  the root rigidly and has no such term.
- **Total at the hole: about 2.4 mm (±0.4 mm).** This is what a mark on an index card would read.
- **Stiffness:** the bending alone gives E of about 3200 MPa (2800 to 3700) against the 3500
  assumed, if the hanging mass is the designed 301 g. The weight and hanger have not been weighed.
- The owner laid the coupon on the desk afterwards and it lay flat: no bend of its own.

**Method.** The coupon's lower edge was traced in each photograph to a fraction of a pixel (the
steepest brightness step in each column). To the loaded edges a cantilever curve was fitted: a
straight line leaving the holder plus the shape of a beam loaded at its end, c x² (3L − x). The
scale is the 75 mm from the holder's face to the hole; the coupon's thickness then measures 4.00
and 4.04 mm. The range on the bending comes from moving the assumed clamp point by ±2 mm and
changing how much of the edge is fitted.

The tilt against the holder allows for perspective, which makes parallel edges at different
heights slope differently in a photograph. Two holder edges parallel to the coupon were traced,
the cap's top edge above it and the holder base's bottom edge below it, and the slope a parallel
line would have at the coupon's height was interpolated between them. The coupon's tilt is its
own slope less that.

**Limits.** The loaded photographs were 1024 pixels wide (about 4 pixels per mm) and the four
camera positions differ, so angles were compared instead of one image being subtracted from
another. A loaded and an unloaded photograph from a fixed camera would give the deflection to
about 0.1 mm and separate the root rotation properly. Creep was not controlled: the time under
load before each photograph is not known. The photographs and the scripts are not in the
repository.
