# X2D purge waste bin

A freestanding open bin that stands on the table behind the Bambu X2D and
catches the filament purged from the chute at the back.

| | |
|---|---|
| Footprint | 190 x 90 mm |
| Mouth | 244 x 134 mm (about 327 cm2), overhanging the footprint by 27 mm on the long sides and 22 mm on the short |
| Height | 120 mm |
| Volume | about 2.9 litres |
| Walls | about 1.0 mm (two lines), 2 mm band around the top 8 mm, 1.2 mm floor |

The walls lean 12.7 degrees outward, so it prints upright without supports.

**Not measured:** the height of the X2D's purge chute above the table and
the space behind the printer. The bin's height (`h` in `purge-bin.coscad`)
must be less than the chute's height. No official figure was found; a
commercial X2D/P2S bin is listed at 155 x 55 x 150 mm, which suggests there
is room, but that one hangs from the printer.

## Print

`sol models/print.sol slice x2d-purge-bin --printer p1s --colour "#FFF144" --cooldown`

P1S, yellow SUNLU PLA from the external spool, 0.2 mm layers, two walls, no
supports, no brim: 122 g, 2.46 h, then 10 minutes of fans.

This is the first job with the fan cool-down on the P1S. Its end G-code has
no air-purification step to anchor to, so `models/lib/bambu.sol` now puts
the fan run after the hotend is switched off and before the bed is lowered.
That placement is untested on the printer.

The first slices were wrong and are worth remembering: a prismoid is
centred on the origin, and a part that straddles z = 0 is sliced from z = 0
up, so the bin lost its floor and lower half until it was lifted by h / 2.

## What happened (2026-12-01)

- **P1S (job `p1s/`):** sent at 00:15 after the owner confirmed a clear bed
  and that 120 mm fits under the chute. The printer paused at layer 1 with
  error 0300-8004, "Filament ran out", and the owner had the job cancelled.
  The fan cool-down placement was therefore not exercised. The P1S also
  carried an older notice, 0300-3100-0001-0001 (part cooling fan too slow or
  stopped), dated 17 October; the owner suspects a weakly seated fan plug.
- **A1 (job `a1/`):** sliced without a cool-down, white SUNLU PLA from AMS
  slot 1 (122 g, 2.67 h), sent at 00:35 after the owner confirmed a clear
  bed, and accepted. The script's watch ended on a missed status reply; a
  direct status read a moment later showed the job running. The outcome of
  the print is not recorded here yet.
