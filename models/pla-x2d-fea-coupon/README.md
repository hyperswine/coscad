# PLA bending calibration coupon (2026-12-03)

The PLA twin of [../petg-fea-coupon](../petg-fea-coupon/README.md): the same 100 x 12 x 4 mm bar
([../pla-fea-coupon](../pla-fea-coupon/README.md)'s `coupon.coscad`) with the same process (0.20 mm layers,
2 walls, 20 top layers so the 4 mm is solid, no brim, no supports), in Bambu PLA Basic. The filament colour
is left open; `--colour` picks the loaded spool.

```
sol models/print.sol slice pla-x2d-fea-coupon --printer x2d --colour "#0ACC38"   # green, external spool
sol models/print.sol slice pla-x2d-fea-coupon --printer x1c --colour "#FFFFFF"   # white, external spool
sol models/print.sol send  pla-x2d-fea-coupon --printer x1c --dry-run
```

Planned for the X2D, so both bars would come from one printer (`x2d/`: green PLA Basic, 220/55 C, 0.4 h,
6 g). The X2D refused the job (an HMS alert while its AMS was drying the PETG; see
[X2D-OPERATIONS](../../docs/X2D-OPERATIONS.md)), so on 2026-12-04 it was printed on the X1C instead
(`x1c/`: white Bambu PLA Basic, "Bambu PLA Basic @BBL X1C" preset, 0.26 h, 6.3 g, 20 layers). The PETG
bar is from the X2D, so a difference between the two is material plus printer again.

Measure it as the [PLA README](../pla-fea-coupon/README.md) describes: clamp 20 mm, load mark 75 mm past
the jaw, 102 g (about 1.00 N), E (MPa) ≈ 2197 / deflection_mm for nominal dimensions (re-compute with the
measured width and thickness).

Sent to the X1C on 2026-12-04 (`x1c/print-run.json`); reached layer 1. Outcome and measurement pending.
