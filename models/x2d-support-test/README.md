# X2D support test

A small test of the X2D's two-filament support preset: a green PLA part on
black PETG tree supports that stand on the bed only.

The part is a round table on one leg: a 48 mm top, 3 mm thick, whose flat
underside is 22 mm above the bed, on a 14 mm leg. The whole underside is an
overhang, so trees rise all the way round the leg. The underside is the
surface to judge: PLA laid straight on PETG contact layers with no gap.

## Print

`sol models/print.sol slice x2d-support-test --printer x2d --job x2d-petg-trees --cooldown`

0.2 mm layers, three walls, 15% infill, no brim, tree supports from the bed
only with three PETG contact layers and zero top gap, prime tower on, then
10 minutes of fans: 1.58 h, 12.2 g PLA and 16.3 g PETG, 110 tool changes.

PLA comes from the external spool on the Bowden nozzle (3 mm retraction,
220 C); PETG from the AMS on the direct-drive nozzle (0.4 mm, 250 C).

## The prime tower position

The first slice failed with "Found G-code in unprintable area of
multi-extruder printers". The X2D's second nozzle cannot reach x < 20.5 mm,
and with a small part the slicer's default tower position fell there.
`print.json` now places the tower at x 180, y 170, clear of the part and
inside both nozzles' reach.
