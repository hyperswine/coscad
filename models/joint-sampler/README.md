# Joint sampler (2026-12-16)

Five joints that need no screws, glue or other hardware, all printed in plain PLA or PETG with
no supports. Each is a different kind from the ones already in the repo (dovetail slide, wedged
tenon and snap-lid tabs in `server-1u/joint-coupon`; threads, globe, pin and bearing in `stdlib`).
Every part is drawn the way it prints.

![Assembled](joints_asm.png)

| joint | files | how it goes together | fit |
|---|---|---|---|
| Bayonet twist-lock | `bayonet_male`, `bayonet_female` | push the collar down over the pins, twist 60 degrees, let go. When the two halves are pulled apart, each pin drops 1.2 mm into a notch and can't turn back until you push the halves together again (like a bulb socket) | 0.2 radial; groove 0.3 each side of the pin, 0.6 axial |
| Split snap pin | `snap_pin`, `snap_plate` ×2 | push the pin through both plates; the two prongs close up and spring back behind the barb | hole r3.2 on a r3.0 shaft; barb r3.55; each prong bends 0.35 (about 1.8 % strain) |
| Bowtie key | `bowtie_tile` ×2, `bowtie_key`, `bowtie_key_tight` | butt the two tiles together (the second is the same file turned 180 degrees) and drop the key in from above | 0.15 clearance (`bowtie_key`), 0.05 (`bowtie_key_tight`, tap in) |
| Crush-rib press fit | `crush_block`, `crush_peg` | push the peg into a hole. Three thin ribs in the hole crush on the first push and then grip | r4 peg; ribs 0.15 into it (left hole) or 0.25 (right hole) |
| C-clip snap hinge | `clip_hinge_pin`, `clip_hinge_clip` | press the open C of the clip leaf straight down onto the pin | 0.2 radial; 4.4 mouth on a 5 mm pin (each lip springs 0.3); 0.6 end play |

- The clearances come from the tested PLA fits (rotating bore 0.15, dovetail slide 0.3). None of these
  five joints has been printed yet.
- The strain figures are cantilever estimates. 1.8 % is fine for PETG, and for PLA it is near the limit
  for a joint you open and close many times. If a PLA snap pin cracks, cut the barb to r3.45.
- The bayonet only locks while the halves are pulled apart. Pushed together, there is 0.6 mm of axial
  play. A clip-on spring or an O-ring under the flange would take that play out.
- The hinge swings from folded flat over the pin leaf (180 degrees) round to about 115 degrees the
  other way. The pin rests on the bed when printed, so nothing has to bridge. The clip's knuckle has a
  0.4 mm flat and a 0.5 mm pad underneath, so its first layer is a plain rectangle (cofab checks each
  part's placement against its first layer).

## Checked

- `coscad check joints.assemble`: 0 overlaps. Contacts appear only where parts are meant to touch (the
  bayonet flange, the pin head, the plates against each other, the tiles' joining edge).
- Motion probes (temporary `check` runs with poses changed):
  - Bayonet:
    - No overlap at the entry position, after a 30-degree twist, after a 60-degree twist, or when locked
      and pulled out 1.2 mm.
    - Pulled out and turned back 10 degrees: overlap, as intended (the lock holds).
  - Snap pin: plates pulled 0.5 mm apart overlap the barb (it holds).
  - Hinge:
    - Free at 0, 90, 110, -90, -150 and 180 degrees (180 is folded flat).
    - Turned the other way, the leaves meet from about 125 degrees.
    - Pulled 0.5 mm toward the mouth: overlap, so the snap holds.
  - Tight key: 0.05 mm gap in the tile.
- `coscad next --strict joints.assemble`: one bed (`joints_bed1.stl`, 13 parts), exit 0. The margin is
  26 mm: the X2D's second nozzle can't reach x below about 20.5, and 30 mm needs two beds.
- `coscad analyze printcheck`: the snap pin is the smallest foot (43 mm2, tip index 45). Use brim ears.

## Build plans (manual site)

The manual's builds page has one build per joint: `joint-bayonet`, `joint-snap-pin`, `joint-bowtie`,
`joint-crush-rib`, `joint-clip-hinge` (the `.assemble` files here, listed in `scripts/build-manual.sol`,
with notes in `scripts/manual-parts.sol`). The planner moves rigid bodies, so three parts have
stand-ins for planning only: `plan_snap_pin` (no barb), `plan_crush_block` (no ribs) and
`plan_clip_hinge_clip` (5.4 mouth). Each plan is one or two steps with no flips. `coscad site` built
all five pages (checked in a scratch folder, not the full manual).

## Print jobs (sliced 2026-12-16, not sent)

One cofab job folder per printer, each slicing `joints.assemble` for the spool loaded at the time.
Settings: 0.2 mm layers, 3 walls, 20 % infill, ear brims, no supports.

| folder | printer | filament | slicer estimate |
|---|---|---|---|
| `a1-pla/` | A1 | white SUNLU PLA+ (AMS slot 1) | 1.5 h, 40.1 g |
| `x1c-petg/` | X1C | green PETG (external) | 1.6 h, 39.6 g |
| `x2d-pla/` | X2D | green Bambu PLA Basic (external spool, Bowden nozzle 2, 3 mm retraction) | 2.3 h, 41.3 g |

All 13 parts are placed within 0.001 mm of where coscad put them, and no layer is shorter than the
filament's minimum layer time. The overhangs the slicer reports are small (largest 57 mm2, the
bayonet collar's groove roofs). To print: `cofab send JOB --printer P --confirm-bed-clear --note ...`
from this folder.

## To record after a print

Note which bowtie key and which crush-rib hole fit by hand, whether the bayonet lock holds when pulled,
whether the snap pin went in without cracking (and which material), and how stiff the hinge snap was.
