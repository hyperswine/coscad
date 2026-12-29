# PETG-CF tests

Tests for carbon-fibre PETG on the P1S, which has a 0.6 mm hardened steel nozzle since 2026-12-24.

## Temperature and print-quality tower (2026-12-24, sliced, not sent)

[temp-tower/tower.coscad](temp-tower/tower.coscad): seven identical bands, 10 mm each, on a 1.2 mm
foot; 76 x 20 mm on the bed, 71.2 mm tall. The job's layer-change G-code sets one nozzle temperature
per band. Since 2026-12-24 the job is set for the spool on the P1S, Voxelab PETG-CF (Marsala), whose
label says 220 to 240 C and bed 80 C: the tower runs from 10 C above that range down to its bottom.
(The first slice, for Bambu PETG-CF, ran 270 down to 240 C.)

| band (from the bed) | 1 | 2 | 3 | 4 | 5 | 6 | 7 |
|---|---|---|---|---|---|---|---|
| nozzle, C | 250 | 245 | 240 | 235 | 230 | 225 | 220 |
| slot width on the back, mm | 1.5 | 2.1 | 2.7 | 3.3 | 3.9 | 4.5 | 5.1 |

![tower](temp-tower/tower_asm.png)

What each band tests:

- **Stringing:** two 12 mm columns 30 mm apart; the head crosses the gap on most layers.
- **Bridging:** a 30 mm bridge, 1.2 mm thick, closes the top of each band. Look at its underside.
- **Overhangs:** a 45 degree ramp on the left column and a 60 degree one on the right (from upright),
  each reaching 6 mm out, unsupported.
- **Layer bonding:** try to snap a ramp off each band by hand; the coldest bands should go first.
- The slot in the back of the left column tells the bands apart once it is off the bed: the
  narrowest slot is the hottest band.

Job `temp-tower` (`cofab slice temp-tower --printer p1s`): preset `voxelab-petg-cf` (Bambu Studio's
Generic PETG-CF values with the label's temperatures: flow 0.95, bed 80 C), cofab's P1S 0.6 mm presets (0.3 mm layers, 0.62 mm lines), 2 walls, 15 % infill,
no supports, no brim. Slice: 0.9 h, 19.8 g, 237 layers. Checked in the G-code: the seven temperature
steps fall at z 0.3, 11.4, 21.3, 31.5, 41.4, 51.6 and 61.5 mm, and nothing else resets the nozzle.

Notes before printing:

- The first layer also prints at 250 C (the preset's own value is 240 C), because the layer-change
  line runs before layer 1.
- Every band prints at the same speeds and fan, so only temperature differs between bands.
- The P1S spool record was set to PETG-CF, Generic id GFG98, on 2026-12-24 to match this preset.
- Dry the spool first: damp PETG-CF strings at every temperature and the tower then says nothing.
- The profile caps flow at 11.5 mm3/s, which the slicer applies; that is what holds the speed down.

### Result (2026-12-24, Voxelab PETG-CF, P1S, from the owner's three photos)

The tower printed whole, on the first try, with the replaced part fan. Read from photos only:

- **Stringing:** almost none in any band; a hair or two near the bottom (hottest) bands.
- **Bridges:** the 30 mm bridges sag and shed loose strands in the bottom three bands (250 to 240 C)
  and get straighter and cleaner going up; the top bands (225, 220 C) are the best.
- **Overhangs:** the 45 degree ramps are clean in every band. The 60 degree ramps curl up at the
  tip in every band, a little worse low down.
- **Surface:** rougher and fuzzier in the hot bands, crisper in the cool ones.

By looks the cool end wins, 220 to 230 C. **Not yet tested:** layer bonding (snapping a ramp off
each band), which usually favours the hot end, so the looks alone do not pick the temperature.
Working value until then: 230 C. cofab's `voxelab-petg-cf` preset was set to 230 C on 2026-12-24.
