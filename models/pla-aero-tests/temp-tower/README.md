# 3D META Light Weight PLA: settings tests (A1)

Maker's sheet: nozzle 190-270 C, bed 45-60 C, 60-200 mm/s, part fan 50-80 %, dry at 55 C for at
least 6 h. No flow ratio or foaming temperature is given, so they are found here.

## Temperature tower (2026-12-22, printed, undried spool)

`temp-tower/`: a 30 mm square tube, one wall, vase mode, flow 1.0, 200 C at the bottom to 260 C at
the top in 10 C steps every 10 mm (a corner notch grows with each band). 0.73 h, 4.6 g.

Result from the owner's photo: the lower bands (about 200-220 C) are smooth; from about 230 C up
the wall is rough and grainy, and the top bands have pinholes. Read as: the filament starts to foam
at about 230 C, and at flow 1.0 the foamed wall is over-filled. Wall widths are not measured yet;
flow to use at a temperature = 0.42 / measured wall.

Consequence for `fin-stability-darts/print/aero-a1`: that job ran at 220 C with flow 0.6 (Bambu's
PLA Aero values). If this filament does not foam at 220 C, those darts were printed with about 40 %
too little plastic.
