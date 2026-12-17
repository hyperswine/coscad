# PETG bolt and nut break test (2026-12-16)

Five sizes of printed bolt and nut, two of each, to find how much a printed thread takes before it
strips or snaps. All printed upright (bolts head down), so a bolt pulled along its length is pulled
across its layers: that is its weak direction and the one these test.

| size | thread (root r / crest r / pitch) | nut clearance (radial / flank) | bolt thread length | head and nut, across flats | nut height | status |
|---|---|---|---:|---:|---:|---|
| 6 | 2.3 / 3.0 / 2 | 0.3 / 0.15 | 16 | 10 | 6 | new size |
| 8 | 3.05 / 4.0 / 3 | 0.35 / 0.18 | 20 | 13 | 8 | proven (engine, belt crank) |
| 10 | 4.05 / 5.0 / 3 | 0.35 / 0.18 | 24 | 16 | 10 | proven (tesseract coupon) |
| 12 | 5.05 / 6.0 / 3 | 0.35 / 0.18 | 24 | 18 | 12 | new size, proven form |
| 16 | 6.75 / 8.0 / 4 | 0.35 / 0.2 | 30 | 24 | 16 | new size |

Each bolt has a 2 mm plain neck at full diameter under the head. "Size" is the major diameter.

## Checked

- Each nut on its bolt, at a matching phase: no overlap. Pushed 0.8 mm along the axis, every pair
  overlaps (it binds); 6 already binds at 0.5. So they mesh with about 0.5 mm of axial play, like the
  proven threads.
- Sliced for the X2D in green PETG (`x2d-petg/`): 2.95 h, 57.9 g; 4 walls, 40% gyroid, no supports.

## Results

**X2D, green PETG, printed 2026-12-16 (owner, 2026-12-17):** all five sizes worked: every nut ran on
its bolt, including the three new sizes (6, 12, 16). Bent a little by hand, they held. The owner
thinks being thick rather than tall helps. The longest is 43 mm on a 16 mm thread, and the thinnest
(size 6) is 22 mm tall.

Not yet measured: the force or torque at which each one strips or snaps, and how it fails.
