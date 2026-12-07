# Printed GT2 belt in TPU (2026-12-07)

A trial: can a printed loop stand in for the bought 540-2M-06 belt (540 mm, 270 teeth, 6 mm wide)
of [the belt crank](../gt2-belt-crank/README.md) and [the screw lift](../gt2-screw-lift/README.md)?

[`belt.coscad`](belt.coscad) is the belt as a 173 mm circle standing on its edge, teeth pointing
inwards. Printed that way the tooth outline is drawn in the layer plane, and every layer runs
unbroken round the loop. It has no cords, so it will stretch far more than the bought belt.

| | this model | GT2 standard |
|---|---|---|
| pitch line | 540.0 mm, radius 85.944 | belt length |
| surface between the teeth | radius 85.690 | 0.254 mm inside the pitch line |
| tooth | 0.76 high, tip radius 0.555, 1.3 wide at its base | 0.76 high, tip radius 0.555 |
| back | 0.85 mm (two 0.42 mm lines) | 0.62 mm |

## Compared with a downloaded model

Measured against a third-party model of the same belt (`GT2-540-06 Timing Belt.STL`, not in this
repository), both cut at mid-width:

| | downloaded | this model |
|---|---|---|
| teeth | 270 | 270 |
| tooth height | 0.752 | 0.760 |
| tooth width 0.20 / 0.38 / 0.60 mm below its base | 1.19 / 1.06 / 0.76 | 1.21 / 1.05 / 0.78 |
| tooth width 0.05 mm below its base | 1.46 (it has a root fillet) | 1.30 |
| back | 0.63 | 0.85 |
| radius of the surface between the teeth | 86.74 | 85.69 |
| pitch line length (0.254 behind that surface) | 546.6 mm | 540.0 mm |

The teeth agree within 0.03 mm except at the root, where the downloaded model has a fillet. The
downloaded loop is 1.2% larger: it measures 540 mm round its tooth tips, where the standard puts
540 mm on the pitch line in the back. As drawn it is a belt about three teeth too long for 270
teeth, so this model keeps the standard's size.

## Print

Bambu TPU for AMS, black, on the X2D's textured plate at 35 C, nozzle 230 C. 0.2 mm layers, Arachne
walls (the classic wall generator left the tooth cores empty), no supports or brim:

```
sol models/print.sol slice gt2-belt-tpu --printer x2d
```

0.62 h, 4 g, 30 layers. Sent 2026-12-07 at 17:56 (`x2d/print-run.json`); it started its first layer
with no new errors. The filament preset `presets/x2d/filament/tpu-ams.json` is Bambu Studio's system
profile `Bambu TPU for AMS @BBL X2D 0.4 nozzle` with its inherited values resolved, laid over the
X2D PETG preset so every key is present; it is not an export from Bambu Studio.

## Not yet known

Whether it prints cleanly, whether the teeth seat in the printed pulleys, and how far it stretches
under the tensioner.
