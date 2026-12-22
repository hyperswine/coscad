# Calibrating bending from a physical coupon

22 December 2026. [Issue #65](https://github.com/hyperswine/coscad/issues/65)
asks how much of the experimental mechanics model the existing data can check.
Use one homogeneous coupon to fit stiffness while keeping material presets and
strength limits unchanged.

## Reproduce the experiment

```sh
coscad stress models/coupon-bending-test/coupon-fea.assemble \
  --bonded experiments/bonded/coupon-pla-fit.json -o /tmp/coupon-fit.json
```

Source: [the 7 December measurements](../models/coupon-bending-test/README.md#first-pla-result-from-photographs-2026-12-07).
The 12 × 4 mm beam has 75 mm from holder to hole. Two photographs of
the same loaded coupon gave 1.97 and 2.05 mm of bending, summarised as
2.0 ± 0.3 mm. The assembly geometry is shared with the PETG experiment.
The PLA analysis explicitly sets Young's modulus to 3500 MPa and Poisson
ratio to 0.36. The two equal loads sum to 2.95180 N, assuming 301 g at
9.80665 m/s². The older 300 g reference used 2.942 N.

In the sampled assembly JSON, add this request to the loads and probes:

```json
"calibrate": {
  "fit": "young_mpa",
  "probes": ["hole_center_pos_y", "hole_center_neg_y"],
  "axis": "z",
  "target_mm": -2.0,
  "uncertainty_mm": 0.3
}
```

For one solid body without joints or infill, average the named probe
displacements equally on the chosen axis. With fixed load, geometry,
supports and Poisson ratio, displacement varies as 1/E. Fit
`E = E0 × predicted_mm / target_mm` and solve again with that E. The
target must have the same sign as the prediction, and its uncertainty
must be nonnegative and smaller than its magnitude. The report keeps the
request and both predictions under `calibration`. Spring calibration keeps
its existing request format.

| 2 mm sampled Hex20 mesh | Result |
|---|---:|
| Predicted downward motion at 3500 MPa | 1.8443 mm |
| Error against the central measurement | −0.1557 mm (−7.8%) |
| Fitted effective modulus | 3228 MPa |
| Measurement-only range for 2.3 to 1.7 mm | 2807 to 3797 MPa |
| Forward solve with the fit | 2.0000 mm |

The original prediction also falls inside the measurement interval.
The bounds omit uncertainty in load, section dimensions, print orientation,
material variation and discretisation. At fixed displacement a 1% change
in assumed load scales the inferred E by 1%. The observed root rotation of
about 0.3° contributes another 75 sin(0.3°) ≈ 0.39 mm, consistent with
the 2.4 ± 0.4 mm total from the same photos. Using total motion as bending
would attribute the fixture's flexibility to the material.

## What remains to measure

The refit is a numerical check. There is no independent loaded rail reading
in the [rail experiment](../models/extrusion-bending-test/README.md).
Weigh the complete hanger, measure the strip, fix the camera, measure root
motion separately, and hold back a second load or rail for prediction.
Repeat for PETG and across print orientations before generalising the fit.
Belt relaxation and tooth jump require independent tension, time and load
measurements. This experiment supplies no failure strength, creep curve or
safety rating.
