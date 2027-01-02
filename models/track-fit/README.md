# Track fit coupon v1 — 12 mm pitch

An unpowered first-fit specimen, not a complete track or a load-rated design. No assumptions about motor shafts, bearings, vehicle mass, or drivetrains. All components are designed for PETG; no separate hardware is needed for this hand test. See [#87](https://github.com/hyperswine/coscad/issues/87).

## Generate the plate and individual parts

- `track-fit.coscad`: editable CoSCAD source. `main` is the pre-arranged coupon; replace only `main` with `wheel ⊕ wrapped` to inspect the nominal assembled half-wrap (not for printing). The 14 pocket angles are explicit. Recheck the clearance and plate layout if changing dimensions.
- Generated `track-fit.stl`: one plate, 9 links, 1 sprocket, and 10 headed pins (8 needed, 2 spare). Approx. 136 × 154 × 8.5 mm; native total solid volume 26.62 cm³.
- Generated meshes are intentionally not tracked. Run from this directory:

  ```sh
  coscad validate track-fit.coscad
  coscad stl track-fit.coscad
  ```

  For individual parts, make a temporary copy of the source, set `main = link`, `main = wheel_print`, or `main = pin`, then export with `coscad stl <copy.coscad> -o <part.stl>`. Try two links and one pin first if you want to test fit with even less material.

| Feature | Nominal |
| --- | ---: |
| Hinge pitch | 12 mm |
| Tread width | 40 mm |
| Hinge pin | Ø3.0 mm, flattened underside, 42 mm shaft |
| Hinge bore | Ø3.6 mm (0.30 mm radial clearance before printing) |
| Engagement | 14 pockets, 25.714° apart |
| Pitch circle diameter | 53.93 mm |
| Sprocket outer blank diameter | 56.13 mm |
| Sprocket plate thickness | 5 mm |
| Hand-grip bore | Ø8.4 mm; intentionally not a motor interface |

Material: PETG. Keep the supplied flat print orientations on a 0.6 mm nozzle. Start with a 0.20 mm layer height and preview the horizontal bores and pins in your slicer; use brim if adhesion is poor. The holes are deliberately loose for this coupon but bridging and actual printer variation may still require a revised bore. No slicer or physical print has been run. Don't force a jammed pin or hinge.

## Assembly and pass criteria

1. Put the central tongue of one link between the two outer lugs of the next; align the horizontal bores. Slide in a PETG pin by hand. The heads are loose stops, not permanent locks. Eight pins connect all nine links; the other two are spares.
2. Bend the strip in the direction that puts the tread faces outside the wheel. There are seven 12 mm pitches around the half-wrap, with one straight lead at each end. It is not intended to bend equally far backwards.
3. Introduce the hinge barrels to the sprocket pockets; pull gently at the leads and rotate the exposed wheel by hand in both directions. Keep fingers away from pinch points; no motor or load.
4. Pass: all eight hinges articulate smoothly on the nominal wrap; the hinge centers seat in the pockets, the links enter and leave without binding, tooth climb, lateral rubbing, or pins migrating out. Note any tight bore, tight pocket, or poor pin fit separately. A failed coupon is a useful result: adjust bore/pin clearance or pocket clearance rather than the entire vehicle.
5. If the coupon passes, an initial equal-sprocket geometry is 46 links per side at 192 mm nominal axle center spacing (or 48 at 204 mm); allow adjustment via an idler slot. Use actual measured pitch and fit before freezing mounting holes.

## Reproduce the nominal geometry checks

Use temporary copies of the same source so that the print plate remains unchanged. For each probe replace only `main`; use `coscad validate` followed by `coscad stl` on the copy. An empty native mesh is the expected result for the nominal intersections below, not for arbitrary failed exports. The shifted controls should produce positive volume.

| Probe | `main` expression |
| --- | --- |
| Wheel and complete half-wrap | `wheel ∩ wrapped` |
| Entry lead | `lead_in ∩ link0` |
| Exit lead | `lead_out ∩ link6` |
| Straight joint | `link ∩ (χ pitch link)` |
| Wrap bend (use each angle 0, 5, 10, 15, 20, 25.714285714 with a minus sign) | `link ∩ (χ half_pitch (ζ axis_z (ϕ -25.714285714 (ζ -axis_z (χ half_pitch link)))))` |
| Pin fit | `(link ⊕ (χ pitch link)) ∩ (χ half_pitch (ζ (axis_z - 1.2) pin))` |
| Positive wheel control | `wheel ∩ (χ -2 link0)` |
| Positive pin control | `(link ⊕ (χ pitch link)) ∩ (χ (half_pitch + 0.6) (ζ (axis_z - 1.2) pin))` |

## CAD validation

CoSCAD 2.1.0.1 doctor and native validation/export passed; native STL generated. Mesh triangle-edge incidence check: exactly 20 closed edge-connected bodies, every mesh edge occurs twice; each standalone STL has exactly one closed body. Nominal boolean probes of the full half-wrap vs. sprocket, the lead joints, and adjacent links at 0°, 5°, 10°, 15°, 20°, and 25.714° wrapping bend produced empty meshes. Nominal pin/linked bores also produced an empty mesh. Positive controls: shifting a link 2 mm inward into the wheel produced 39.393 mm³ interference; shifting a pin 0.6 mm crosswise produced 19.563 mm³. These are discrete checks of nominal CAD, not a continuous swept-volume guarantee. Reverse bending past roughly 10° produces interference in sampled geometry (outside intended motion).

Not tested: sliced layer/toolpaths, as-printed tolerance, repeated motion, loaded pin shear, profile strength, wear, retention, turnout, dirt, impact, or ground pressure. Do not use this coupon as a powered transmission or suspension part.
