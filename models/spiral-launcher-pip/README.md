# Spiral launcher, print-in-place (draft 0, 2026-12-18)

The spiral spring launcher of [`../spiral-launcher`](../spiral-launcher) cut down to as few prints as possible:
**three printed parts on one bed and no hardware**. Revision 2 of the original has 19 printed parts, 21 M5×10
screws, 20 T-nuts and a hex nut. The spring, the gearing and the 180 mm stroke are kept, so it throws the same
10 g glider from [`../pla-bow-launcher`](../pla-bow-launcher).

![At full draw, glider loaded](launcher-draw_asm.png)

| Part | What it is | Replaces |
|---|---|---|
| `rotor` | The spiral spring, its hub and the pinion as one piece. The pinion is a 45 degree funnel above the spring with the teeth on its rim, so it prints standing on the spring with no support | spring, pinion, cap, the post's nut and screw |
| `frame` | Floor, a rail wall with a dovetail rib on top, the rotor's washer and post (split top, snap lip), the clamp pocket, stop block B, and latch finger L | base, two beams, two feet, four corner brackets, splice, two stops, stopper guide, stopper, every screw and nut |
| `carriage` | Rack (48 teeth, module 1.25), a dovetail groove that rides the rib, rungs, two stop lugs, and the glider mast with its pin | carriage, mast |

`rotor.coscad`, `frame.coscad` and `carriage.coscad` are drawn as printed. The rotor sits 4 mm up in the
launcher and the carriage 48.75 mm up; the three `launcher-*.assemble` files place them.

## How it works

- **Rail:** the carriage's groove slides along the rib on the wall top. The rib widens at 45 degrees above its
  neck, so the carriage can't lift off. It slides on from the frame's rear end.
- **Snap post:** the rotor drops over the post. The post's top is split, and its lip springs back over the hub
  top with 0.3 mm of end play.
- **Latch finger L:** a flexure standing beside the rail, holding two teeth.
  - **Catch tooth T1:** has a ramp, so the carriage's front lug rides over it on the draw. At full draw it holds
    the lug.
  - **Overdraw tooth T2:** stops the lug 1 mm further back.
  - **To fire:** push the finger's tab outward, about 2 mm.
- **Stop block B:** stands in a lane the front lug doesn't use. The rear lug meets its back face with the
  carriage 8 mm past rest.

**To launch:**
1. Pull the carriage back by its mast until the latch clicks.
2. Hook the glider on the pin.
3. Push the tab outward.

**Assembly** (corrected 2026-12-20; the first order written here, carriage first, cannot be done):
1. Drop the rotor over the post, its clamp block above the pocket, and press it down until it is about
   10 mm short of home (7 to 16 mm works). The split post grips it there.
2. Slide the carriage onto the rib from the rear end. The rack passes under the raised pinion without
   turning it. Hold the latch finger out while the front lug passes, and push on until the rear lug meets
   block B.
3. Press the rotor home until the post snaps and the clamp block is in the pocket. At the stop the rack is
   clear of the pinion, so nothing has to mesh.

Why not carriage first: the spring (r 34) is wider than the gap to the rack (teeth at y 26.25), so with the
carriage on the rail the rotor cannot come down past it (`coscad check`: 133 to 328 mm3 of overlap on the
way). Why not the rotor fully home first: the rack would turn the pinion as it slides in, and wind the
spring backwards by more than a turn. `snapshots/fit1..3` show the three steps; with the rotor 7 to 16 mm
up, the carriage is clear of it everywhere along the rail.

## Build plan and the manual page

`spiral-launcher-pip.assemble` is the plan for the manual's builds page (two steps), with
`spiral-launcher-pip.use.json` listing the fitting and launch snapshots shown under them. The planner
cannot flex a part or hold one part-way, so it uses two stand-ins: `plan-frame.coscad` (no snap lip, no
latch teeth) and `plan-rotor.coscad` (no pinion teeth).

## Checked (model only, nothing printed)

- **Overlaps:** `coscad check` at full draw, rest and the stop (`launcher-draw`, `-end`, `-stop`) and along
  the insertion path (carriage only) finds two overlaps, both expected:
  - **The spring at full draw:** a wound spiral can't be drawn as a rigid part, so the rotor is drawn turned
    375 degrees with its clamp out of the pocket. This is the same artefact as in the original.
  - **The glider and the breakaway fin:** the fin under the pin overlaps the glider in every pose. It is
    snapped off after printing; without it the poses are clear.
- **Gaps:**
  - Rack to pinion: 0.14 mm.
  - Groove to rib: 0.21 mm.
  - At full draw the front lug sits between T2 (1 mm behind) and T1 (0.5 mm ahead).
- **Rack release:** the rack lets go about 3.4 mm after rest and the carriage stops at 8 mm.
  - I removed the tooth the original rack has at x -3.9. That tooth keeps the rack in mesh to about 7 mm, past
    the original's 5 mm stop, which would stop the spinning rotor through the teeth.
- **Slice:** one P1S bed in PLA, 4.7 h and 185 g, no supports. The frame starts at y 28.5 to stay out of the
  filament-cutter corner.
  - **Flat overhangs:** the 7 mm bridge over the carriage's groove, the glider pin, and 6.9 mm² under the latch
    teeth.
  - **Slicer warning:** "floating cantilever" is the glider pin on its fin.
- **Speed:** about **7.8 m/s** for the 10 g glider, against 8.3 m/s for the original. That's the original
  study's 1.51 J and 0.85 efficiency, with the masses changed:
  - **Carriage:** prints at 15.7 g, against 13.2 g.
  - **Pinion:** acts like 6.1 g on the rack, integrated from its mesh. The study's spoked pinion is 4.4 g.

## Not known

- **Every fit is new:** the snap lip, the dovetail rib in PLA (a sliding fit), and the latch teeth and how hard
  the finger is to push.
- **Release friction:** the groove on the rib may rub more than the original's T-keys.
- **The stop:** the carriage hits block B at about 8 m/s with no foam. The original planned foam tape on its
  front stop.
- **The rest:** everything listed under "Not checked" in `../spiral-launcher/README.md` (spring model, hub on
  the post, re-meshing after a launch).

## Files

- `print/launcher-print.assemble`: the bed (`plate 256 256 3`, `layout=elegant`).
- `print/cofab.json`: the P1S job, black SUNLU PLA+ 2.0. It has been sliced but not sent.

## Launch snapshots

`snapshots/tNN_NNms.assemble` place everything at a time after the latch lets go, each with a render
(`_asm.png`). The times are an estimate: a linear spring (375 degrees of wind-up over the 180 mm stroke)
reaching 7.8 m/s at rest, then constant speed, with gravity but no lift on the glider.

| t (ms) | Carriage x | What happens |
|---|---|---|
| 0 | -180 | Latched at full draw; glider on the pin, nose forward (+x), boom in the mast's slot |
| 10, 20, 30 | -163, -117, -48 | Spring drives carriage and glider together through the rack |
| 36.25 | 0 | Rest, at 7.8 m/s; the rack lets go 3.4 mm later |
| 37.3 | +8 | Rear lug hits stop block B; the glider keeps going |
| 40, 50 | +8 | Glider slides off the pin, its boom running along the mast's slot floor |
| 51.4 | +8 | The tail leaves the mast: free flight |
| 60 | +8 | Glider 185 mm on, 0.4 mm lower |

`coscad check` on each: from 40 ms on, no overlaps. Before that only the two known ones: the breakaway fin
(until it is snapped off) and, at 0 and 30 ms, the rigid spring, whose clamp block turns with the hub
in the drawing (at 100 degrees it lands in the frame wall). After 36.25 ms the rotor is drawn at 0; it
really spins on, free of the rack.

The boom rests on the mast's slot floor while it slides off, so the glider doesn't drop until 51.4 ms.
Gravity alone would only lower it 0.9 mm by 50 ms.
