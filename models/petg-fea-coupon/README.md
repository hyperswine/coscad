# PETG bending calibration coupon (2026-11-30)

The same 100 x 12 x 4 mm bar as [../pla-fea-coupon](../pla-fea-coupon/README.md) (its `coupon.coscad`),
in black Bambu PETG Basic on the X2D: 0.20 mm layers, 2 walls, 20 top layers so the 4 mm is solid,
textured plate at 70 C, nozzle 245/250 C. Sliced: 0.23 h, 5.7 g.

```
sol models/print.sol slice petg-fea-coupon --printer x2d
sol models/print.sol send  petg-fea-coupon --printer x2d --dry-run
```

Measure it as the PLA README describes. The PLA bar was printed on the P1S, so a difference between the
two bars is material plus printer.

The filament preset, `models/presets/x2d/filament/petg.json`, is Bambu Studio 2.8.2's
"Bambu PETG Basic @BBL X2D 0.4 nozzle" with its parent profiles merged in.

Printed on the X2D on 2026-11-30 (`x2d/print-run.json`): 20 of 20 layers, no errors. Not measured yet.
