# Compound microscope, revision 2

This is a nominal 42× tube with coarse and fine focus. A stand holds the new
fixed plate. The stage, illumination and stand are separate. No physical print,
lens measurement or bench test has been made for this revision.

The printer folders under `small/` and `tube/` were sliced again from this source on
2026-12-29, after the retaining pin change below. The old `section.png` still shows the
first design. The two `print.json` recipes select the current model's named outputs.

## Optics

Use the 3 mm nose first. Focus on a well-lit target about 19 mm below the nose.
The three caps share one thread, stop height and lens seat. Support the tube and
objective when changing a cap. The cap also retains the glass and limits travel.

| Aperture | Flat face to sample | Nose to sample | RMS exit angle | Front washer radial margin |
|---|---:|---:|---:|---:|
| 3 mm | 21.535 mm | 19.035 mm | 2.52 arcmin | 2.803 mm |
| 4 mm | 21.365 mm | 18.865 mm | 6.07 arcmin | 2.235 mm |
| 7 mm | 20.540 mm | 18.040 mm | 35.31 arcmin | 0.515 mm |

These are best-focus estimates from `python3 optics.py`. It minimizes the RMS
angle after the eyepiece for an on-axis point, sampling equal areas of the
entrance aperture at index 1.517. Lower is better for a relaxed eye. Aperture
also trades brightness against aberration. The model omits diffraction, colour,
eye pupil, decentring, surface errors and field aberrations. It cannot predict
resolved detail. The paraxial flat-face distance is 24 − 3.4/1.517 = 21.759 mm,
or 19.259 mm below the nose. The intermediate image is 120 mm from the curved
objective vertex. The 10 mm field stop gives about 2 mm of nominal object field.

Both plano-convex lenses have their flat face toward the specimen. The nominal
objective is Ø12 mm, f +20 mm, R10.34 mm. The eyepiece is Ø15 mm, f +30 mm,
R15.5 mm. Both are 3.4 mm thick at centre. Confirm actual glass dimensions,
edge bevel and focal lengths before making the tube. Revisit the seat cones,
washer profiles, spacing and ray model if these change.

## Make and assemble

Print PETG `bodytube_print` upright on the eyepiece end with a brim, and
`plate_small` on its flat bed face. The latter includes the sleeve, three noses
(in order of increasing hole diameter from left to right), eyecap, pinion shaft,
rack, two retaining pins including a spare, and the fixed plate. Clean the brim,
threads and sliding faces. Check the guide bores against the actual rods.

1. **Rack.** Dry-fit teeth outward, centred in the groove with about 0.15 mm
   at each end. Put a small amount of PETG-compatible adhesive in the two
   3 × 6 × 0.5 mm wells. Hold the rack against the original floor until cured.
   Keep the lands, teeth and guides clean. The bond is required to remove the
   0.30 mm of potential axial float. Verify by reversing the wheel under load.
2. **Retainers.** Cut soft silicone sheet 1 mm thick into rings. Use Ø11.8/9 mm
   OD/ID for the objective and Ø13.8/12 mm for the eyepiece. Fit each into its
   cap's 0.8 mm recess. The front washer bears on a flat. The eye washer first
   touches at its inner lip. Tighten just enough to remove rattle without
   tilting the glass. Full-area compression is not assumed. The mesh leaves
   0.026 mm at the curved eye surface with a flat 0.8 mm envelope. Check
   actual retention with the free 1 mm washer before inverting the instrument.
3. **Tube.** Rest the tube on its eyepiece end and steady it. Seat the
   objective curved end first. Slide the sleeve over the objective end with
   pads on flats. Fit the chosen nose with its washer. Insert the shaft from
   the wheel side while gently meshing the pinion, then screw the retaining pin
   into the housing (2.5 turns) until its head seats; its tip sits in the groove. Flip the tube and fit the eyepiece flat end first, followed
   by the washer and eyecap. Tap both holes in the sleeve before fitting glass.
4. **Drag.** Tap the rear bridge's Ø2.5 pilot M3×0.5 before assembly. Use a
   blunt M3×12 screw, initially backed off. The 1.2 mm bump gives 0.6 mm of
   nominal deflection. Advance the screw against the middle of the finger in
   small increments until the tube stays put vertically and still slides.
   The drawing shows the head 0.4 mm off the bridge. This is a starting
   reference, not a torque setting. Recheck after PETG creep.
5. **Fine carriage.** Tap the moving ear's Ø5 pilot M6×1. Bond two straight
   Ø4 × 26 mm pins flush with the top of the 8 mm fixed plate, on 24 mm
   centres. Keep them parallel and keep adhesive out of the sliding ear.
   Put one compression spring around each pin (Ø8 OD, Ø5 ID, free length
   12 mm, solid height below 6 mm). Slide the ear onto the pins and insert
   an M6×1 × 25 mm socket screw from above through the clearance hole into
   the ear. The head bears directly on the plate. Use light matched springs
   and verify the screw stays seated. Mount the plate by the outer pair of
   Ø4.5 holes on 24 mm centres, leaving clearance underneath for the ear.
6. **Focus.** Start at an 8 mm gap between plate and ear. The rack gives
   15.1 mm coarse travel. The screw raises the whole sleeve 1 mm per turn,
   about 0.028 mm per 10°. Stay within a 6–10 mm gap (4 mm fine travel,
   at least 8 mm of rod engagement). These are operating limits without hard
   stops. Gravity and springs load the screw in one direction. Check for
   carriage tilt, drift, binding and movement on reversal before using glass.

## Verification

**Retaining pin (2026-12-29).** The pin, its socket, the shaft's groove and the housing are the
telescope's revision 3: a size 6, pitch-2 thread on the pin, so it cannot fall out, with 1.05 mm
of catch in the groove. The earlier smooth pin could drop out of its hole. The slices under
`small/` and `tube/` were made again after this change, for the X2D, X1C, A1 and P1S.

The figures here came from two Python scripts, `optics.py` and `verify.py`, run with CoScad
2.1.0.1. They are not in the repository, which keeps its scripts in Sol; they have not been
ported yet. The build plan is made with the manual, from the parts that
`scripts/manual-parts.sol` writes out of `microscope.coscad`.

The last command needs a new directory. It makes the seven-step tube plan
(one flip), with the rack and soft rings grouped with their hosts. Follow the
separate carriage instructions above. The two assembly specifications use
parts generated by the script. Never print the fitted meshes.

The native 18-part checks returned zero overlaps and zero clearance warnings
at (coarse travel, fine gap, aperture) in mm of (0, 6, 4), (7.6, 8, 3) and
(15.1, 10, 7). Each pose clocks the pinion to the rack. The gear study sampled
24 positions in one tooth pitch with no interference and 0.212–0.215 mm
backlash. The script rejects more than 0.23 mm. Fine focusing bypasses this
mesh. The free finger control produced the expected 8.055 mm³ interference.

The fit model uses a shortened bump for loaded contact, thread envelopes for
tapped holes, annular spring envelopes and nominal compressed washers. These
are static checks of selected positions. They do not simulate force, friction,
thread life, adhesive strength, print shrinkage or actual optical performance.
