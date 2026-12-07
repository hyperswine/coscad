# Snap-in cable clip for a 2020 rail, in TPU for AMS (2026-12-08)

A small part that uses what TPU for AMS is good at. The filament is hard (Shore 68D, about
1190 MPa), so it made a rigid pad on `../tpu-jaw-clamp/`. What it does have is a very long stretch
before it breaks (over 650%), so a thin section of it can be folded far past where PLA or PETG
would crack, and it springs back.

![cross-section](preview.png)

| Feature | Size | What it does |
|---|---|---|
| Foot | 14 x 1.4 mm | Sits on the rail's face across the slot |
| Legs | 0.85 mm thick, barbs 0.6 mm proud | Fold inwards through the 6.2 mm mouth, spring out under the lips |
| Ring | 10 mm bore, 1.2 mm wall, 0.7 mm slit | Opens to take a cable, closes round it |
| Width | 8 mm | Along the rail |

Pushing the clip in bends each leg 0.6 mm over about 2 mm of free length, roughly 20% strain at
the root by the simple beam formula. PLA cracks at 2 to 3%.

It is drawn as a profile and printed lying on its side, so each layer is the whole outline and no
bend crosses a layer line.

**Assumed slot:** mouth 6.2 mm, lips 1.8 mm thick, cavity 11 mm wide and 6.1 mm deep. The barbs
catch 0.2 mm below the lip. **Checked in the model:** the seated clip does not overlap that rail.

## Print

Four clips on the X2D in black TPU for AMS, solid, arachne walls, no supports:

```
sol models/print.sol slice tpu-rail-clip --printer x2d
```

0.27 h, 2.5 g, 40 layers, 10-minute fan cool-down in the G-code. Sent 2026-12-08 at 04:30
(`x2d/print-run.json`); it finished with no new errors. How it came out has not been reported.

Temperatures the printer reported (room about 22 to 24 C by the chamber sensor):

| | End of printing, 04:49 | After the 10-minute cool-down, 04:59 |
|---|---|---|
| Bed | 34 C (target was 35) | 24 C |
| TPU nozzle | 210 C, heater just off | 27 C |
| Other nozzle | 36 C | 24 C |
| Chamber | 24 C | 22 C |

The bed was at 27 C after five minutes and 26 C after seven.

## Not yet known

- Whether the barbs hold in the owner's rails, whose slot has not been measured.
- Whether 0.85 mm legs are too soft to hold or too stiff to push in by hand.
- Whether the 0.7 mm slit prints open.
