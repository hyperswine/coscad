# Rail-mounted 300 g coupon bending test

Reusable fixture for checking whether a printed cantilever beam bends roughly as much as CoScad predicts. Bolts to the fixed-jaw 2020 accessory rail of [`../general-purpose-clamp/rail-body.coscad`](../general-purpose-clamp/rail-body.coscad).

## Parts

| File | Description | Print orientation | Volume |
| --- | --- | --- | --- |
| `coupon.coscad` | 104 mm flat strip (20 mm square root, 75 mm span to hole center, 18 mm round loading tab with 6 mm chamfered hole, 12 × 4 mm beam) | Flat (`▽bot`), solid | 5,081 mm³ |
| `holder-base.coscad` | 35 × 30 mm rail-mounted open bed (12.6 mm wide × 20 mm bed, 3.2 mm cheeks, 6.6 × 1.5 mm underside locating rib, M5 rail hole behind stop, side-entry M3 captive nut slots) | On front face (`▽rt`), `brim=5` | 8,350 mm³ |
| `holder-cap.coscad` | 20 × 30 × 5 mm flat clamping cap, flush with bed front edge, 0.8 mm clearance above holder cheeks on a 4 mm coupon | Flat (`▽bot`) | 2,909 mm³ |
| `weight-cube.coscad` | 50 × 50 × 47 mm hollow ballast cube (~75 cm³ cavity, >300 g steel washer/nut capacity), central 8 mm clear tube, 20 mm × 7 mm underside washer/knot recess with support-free 2-layer bridge roof | Upright (`▽bot`) | 37,316 mm³ |
| `weight-lid.coscad` | 50 × 50 × 3 mm slip-fit fill lid (0.25 mm clearance per side, 4 mm centering skirt, 8 mm chamfered bore, pry notch) | Inverted (`▽top`) | 8,944 mm³ |
| `cord-fit-scrap.coscad` | 40 × 20 × 6 mm quick fit-check bar with both 6 mm and 8 mm chamfered holes | Flat (`▽bot`) | 4,282 mm³ |

All parts are designed to print without supports. Every string entrance has a 1 mm × 45° chamfer.

## Hardware

- **Rail mount:** 1× M5 sliding 2020 T-nut + 1× **M5 × 12 mm** screw (with optional 1 mm washer). The holder bolt pad is 7.0 mm thick; the clamp's `rail-body.coscad` slot floor (`tipRelief`) is 6.5 mm below the rail face, leaving ~1.5 mm of tip clearance before bottoming out.
- **Holder cap:** 2× **M3 × 14 mm or 16 mm** screws + 2× M3 hex nuts (slide into the side-entry pockets in `holder-base`, clear of the 20 mm rail).
- **Hanging assembly:** 1.5–2 mm braided cord, small washer + stopper knot on top of the coupon tab, fender/M6–M8 washer + stopper knot inside the cube's underside recess, steel washers/nuts adjusted so the complete hanging assembly weighs **300 g** (2.942 N).

## Assemblies and commands

```sh
# Interference and contact verification against general-purpose-clamp/rail-body.coscad
coscad check models/coupon-bending-test/fixture.assemble

# First-prototype bed (coupon, holder base + cap, cord-fit scrap)
coscad next models/coupon-bending-test/prototype.assemble

# Full kit bed (adds 50 mm weight cube + lid)
coscad next models/coupon-bending-test/fixture.assemble

# CoScad Hex20 FEA of the redesigned coupon (20 mm clamped root, 2.942 N at 6 mm hole center)
coscad stress models/coupon-bending-test/coupon-fea.assemble \
  --bonded models/coupon-bending-test/coupon-petg-analysis.json -o /tmp/coupon-petg-stress.json
```

`coscad check` confirms 0 overlaps and 0 clearance warnings, with contact only on the four mating pairs (`clamp × holder_base`, `holder_base × coupon`, `holder_cap × coupon`, `weight_cube × weight_lid`) and a 0.8 mm gap between `holder_cap` and the `holder_base` cheeks.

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

