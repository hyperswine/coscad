# Beacon tower

A tall PLA tower with a flat apex, printed on PETG supports on the X2D. It
builds on the [X2D support test](../x2d-support-test/README.md): the same
PLA-on-PETG settings, on a part 201 mm tall.

The tower is octagonal throughout:

- a 6 mm plinth (55 mm across flats), chamfered in to the shaft;
- the shaft, which tapers from 22 to 11 mm corner radius over 160 mm;
- a corbel that flares out to a gallery floor (corner radius 20);
- a narrow lantern (corner radius 9), 12 mm tall;
- a 5 mm deck (corner radius 18). Its top, at 201 mm, is the flat apex.

Only the deck needs support. Its flat underside overhangs the lantern by
9 mm all round, 196 mm above the bed. The deck is 2 mm narrower than the
gallery, so the PETG supports stand on the gallery floor and are only 12 mm
tall. The corbel flares at 48 degrees from horizontal or steeper, which is
above the 35-degree support threshold, so it needs no support. The plinth
chamfer and the shaft narrow going up.

## Print

`sol models/print.sol slice beacon-tower --printer x2d --job x2d --cooldown`

Settings: 0.2 mm layers, three walls, 15% infill, no brim. Supports are snug
normal supports, allowed on the model, in black PETG with three top and two
bottom contact layers, zero gaps and 0.35 mm XY distance. The prime tower is
on, with its rib wall and internal ribs, because it has to rise to 196 mm.
After the print, 10 minutes of fans.

Slicer estimate: 5.86 h, 108.5 g PLA, 5.9 g PETG, 60 tool changes. Support
runs only from 184.2 to 196.0 mm, within 18.2 mm of the axis. PLA comes from
the external spool on nozzle 2 and PETG from AMS slot 3 on nozzle 1, as
loaded on 2026-12-06.

## Support style, in three slices

The first two slices put PETG on almost every layer:

| support | result | why |
|---|---|---|
| tree(auto), allowed on the model | 11.17 h, 75.1 g PETG, 980 tool changes | the trees grew from the bed, up to 52 mm from the axis, and went round the gallery to reach the deck |
| normal(auto), default (grid) style | 10.61 h, 61.6 g PETG, 890 tool changes | the grid region was wider than the deck; its outer edge missed the gallery and ran down to the foot of the shaft |
| normal(auto), snug style, gallery widened from 19 to 20 | 5.86 h, 5.9 g PETG, 60 tool changes | follows the deck outline and stands on the gallery floor |

So for a supported overhang high on a tall part, use snug normal supports,
and give the supports a surface below that is clearly wider than the
overhang.

## Status

Sent to the X2D on 2026-12-06 at 15:21, after the owner confirmed the bed was
clear and nothing showed on the printer's screen. It reached its first layer
at 15:31.

The X2D was still reporting an alert from the cancelled 2026-12-03 globe job:
HMS attr 83886592, code 196618 (0500-0300-0003-000A). The owner chose a one-off
override, so the job was sent with `--accept-stale-hms 83886592:196618`. That
accepts only this occurrence, and `print-run.json` records it.

The two spools have no mass set in the ledger, so only the grams used were
recorded.
