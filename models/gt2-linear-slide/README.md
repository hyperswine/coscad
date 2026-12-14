# GT2 linear slide (2026-12-13)

A table on a dovetail rail, pulled by the closed 540 mm GT2 loop (Bambu Lab RD015, 540-2M-06) and
turned with a knob. **159 mm of travel, 120 mm for each turn of the knob.** All printed: no bearings,
rods, bolts or springs. The belt is the one in [the screw lift](../gt2-screw-lift/README.md), so it
moves over from that build. **Sent to print 2026-12-13; nothing assembled yet.**

![assembled](preview.png)

## How it works

- **The belt is not cut or clamped.** It presses edgewise, from above, into a slot in the table's
  arm. The teeth stand in eleven grooves and the wall behind the belt leaves them no room to climb out.
- **60-tooth pulleys.** They put the axles 210 mm apart, the longest stroke whose base (232 mm)
  prints in one piece. Thirty teeth are in mesh. (Twenty-tooth pulleys would give about 180 mm of
  travel, on a base too long for the bed.)
- **The rail is beside the loop**, so the knob and pulleys clear anything within the table's footprint.
- **The tensioner is inside the loop.** It is the belt crank's carriage turned round: the screw is
  wound *out* of the nut, and its knob pushes against a wall. 5 mm either way.

![table](table.png)

## Parts

| job | parts | A1, white SUNLU PLA+ 2.0 (`main/`, `threads/`) | PETG Basic (`main-petg/`, `threads-petg/`) |
|---|---|---|---|
| main | base, table, drive pulley, idler, knob, carriage | 6.27 h, 196 g, not sent | X1C, green: 6.4 h, 198 g, sent 2026-12-13 |
| threads | tension screw, stop screw, nut, 2 caps | 0.74 h, 10 g, not sent | X2D, black: 0.91 h, 13 g, sent 2026-12-13 |

The carriage, nut and caps are the belt crank's, unchanged; printed ones can be reused. Small standing threaded parts have their own job because such parts have come off the bed before.

Both PETG plates have an extra throwaway tube as tall as the plate's tallest part. On the main plate, above 40 mm only the drive
post's thread is left, and its layers take 6 s against the 12 s the PETG preset asks for; the tube
fills the rest. The belt crank's fits are proven in PLA, not in PETG.

## Assembly

1. Slide the table onto the rail from the open end, arm towards the loop. Screw in the stop.
2. Drop the nut into the carriage and wind the tension screw fully in. Turn the knob's flat side down
   and slide the carriage into its rails, knob first, until the knob meets the pin on the wall.
3. Put the belt round both pulleys, teeth inwards. Lower them onto the posts together (hexagon up on
   the drive post), letting the front run enter the slot in the table's arm. Press the belt down to
   the slot's floor.
4. Screw a cap onto each post until it stops. Drop the knob over the hexagon.
5. Wind the tension screw out of the nut until the belt is lightly taut. Keep it light, and slacken it for storage.

Four blind holes in the table (4.6 mm, 10 deep, 40 x 22 mm apart) take M5 screws that
cut their own thread. The rail runs best dry or with a little PTFE.

## Checked in the model

- `coscad check`: the only overlaps are the plain stand-in belt with the teeth of the pulley and the
  slot. A strip with GT2 teeth fits the slot with none, and collides when pulled 0.2 mm along.
- Table at both ends of its stroke: clear of pulleys, knob, carriage and stop (3 mm off the idler's
  flange, 1 mm off the drive's). Between 0.25 and 0.35 mm of play sideways, about 0.35 mm up.
- The build plan includes the belt, drawn in place with its 270 teeth (`belt_on`): no overlap with
  either pulley or the slot.
- Paths: the table along the rail, the carriage with nut and screw along its rails, both pulleys
  down their posts. The carriage is clear at both ends of the tension travel.
- All three thread pairs have an angle with no overlap.
- `coscad analyze belt drive.json` (5 N of resistance at the table, bearing friction 0.3): holds from 2.7 N of
  belt tension; a 10 N push on the peg stalls above 15.8 N. The tooth hold estimate is uncalibrated.

## Not known

- The belt slot is new: 0.9 mm wide for a belt back of 0.62 mm by the standard. The belt has not been measured.
- The printed TPU belt ([gt2-belt-tpu](../gt2-belt-tpu/README.md)) has a 0.85 mm back, so in the model it only
  just fits that slot: no overlap when it sits 0.15 mm inwards of its pitch line, overlap at 0 and at 0.18. Expect
  a snug press. If it will not go in, widen the slot (`sl_y`, `sl_l`) and reprint the table.
- How much the table rocks. The rail's play over a 55 mm table allows about 0.7 degrees of yaw.
- 60-tooth pulleys are new; 90 teeth in the same profile works on the belt crank.
- No stress analysis was run.
