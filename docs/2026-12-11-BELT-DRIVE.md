# Belt drive analysis: `coscad belt` (2026-12-11)

The tall lift's hand crank slips its belt at every tension the owner tried
(`models/gt2-screw-lift/README.md`, First assembly). Nothing in CoScad looked at a belt: the lift's
path length and teeth in mesh were worked out by hand. `coscad belt` does that arithmetic and adds
the loads, and prints a list of warnings and notices about what to look for.

It reads no meshes. The layout is typed in: pulley centres in a plane, tooth counts, the belt.

```
coscad belt drive.json [-o report.json]
```

The report (`coscad.belt-drive-report/1`) goes to stdout or the `-o` file. Notices and warnings
are also printed to stderr as `Note:` and `Warning:` lines. Any warning makes the exit status 2.

## The spec

```json
{"schema": "coscad.belt-drive/1",
 "belt": {"pitch_mm": 2, "teeth": 70},
 "tension_n": 5,
 "pulleys": [
  {"name": "motor", "at": [0, 0], "teeth": 20, "drive": {"torque_n_mm": 180}},
  {"name": "load", "at": [50, 0], "teeth": 20, "drag_n_mm": 20,
   "bearing": {"radius_mm": 5, "friction": 0.3, "clearance_mm": 0.15}}
 ]}
```

Pulleys are listed in the order the belt meets them. Lengths are mm, forces N, torques N mm.

| Key | Meaning |
|---|---|
| `belt.pitch_mm`, and `belt.teeth` or `belt.length_mm` | the belt |
| `belt.stiffness_n` | optional: force for 100 % stretch (EA). With it, tensioner travel is given in newtons |
| `tension_n` | optional static tension. Without it the loads are reported at the least tension that holds |
| `flank_deg` (25), `belt_friction` (0) | the tooth hold estimate's two inputs, see below |
| `min_teeth_in_mesh` (6) | the usual rule for timing belts |
| pulley `teeth`, or `pitch_radius_mm` | a toothed pulley, or a smooth one by the radius of the belt's pitch line on it |
| pulley `side` | `left` (default) or `right`: which way the belt turns round it, in listed order. A back-side idler is the other side from the rest |
| pulley `drive` | exactly one pulley. `{}`, `{"torque_n_mm": M}` or `{"arm_mm": a, "force_n": F}` |
| pulley `tensioner` | at most one: `{"along": [dx, dy], "from": a, "to": b}`, travel in mm from `at` |
| pulley `bearing` | `radius_mm`, `friction`; optional `clearance_mm` (radial, only reported), `thrust_radius_mm`, `weight_n` |
| pulley `screw` | a lead screw on this pulley: `lead_mm`, `radius_mm` (mean), `friction`, `axial_n`, optional `flank_deg` (half angle) |
| pulley `drag_n_mm` | a plain resisting torque, for a measured or suspected drag |

Unknown keys are refused.

## What it works out

**Path.** Tangents between neighbouring pitch circles, the wrap on each, and their sum. For a
tensioner: the path at both ends of the travel, the position where the path equals the belt, the
path's change per mm of travel there, and the path with that pulley left out (how much slack there
is to get the belt on).

**Loads.** Each driven pulley resists with its screw's raising torque, its `drag_n_mm`, thrust
friction (friction x axial load x thrust radius) and journal friction (friction x the belt's side
load on the shaft x bearing radius). The side load depends on the tensions, so this is iterated.

**Span tensions.** The belt is one loop of uniform stiffness on fixed centres, so its total stretch
stays what the static tension made it: the spans go up and down about the static tension by the
pulls across the pulleys. Both directions of travel are run and the worse figure kept.

**Tooth hold.** The belt's tension presses it into a pulley's grooves with wrap x mean tension.
A pull across the pulley pushes the teeth up their flanks with pull x tan(flank - friction angle).
The pulley holds while the first is larger. A span whose tension reaches zero counts as a jump.

**Thresholds**, each found by bisection on the same model:

- the least static tension at which every span stays taut and every pulley holds;
- for a drive of known torque, the tension above which bearing friction stalls it;
- for each driven pulley, the extra drag there that makes the belt jump at the analysed tension,
  and whether the drive has the torque to do that or stalls first.

**Screws.** Raising and lowering torque by the square-thread formula with the flank correction. A
negative lowering torque means the thread is not self-locking.

## Warnings and notices

Warnings (exit 2): the belt is outside what the tensioner's travel allows, or slack with no
tensioner; a pulley under the minimum teeth in mesh; a screw that friction locks; a given tension
under the holding tension, saying which span goes slack or which pulley is short; no tension that
holds; a drive that cannot turn the loads, or stalls below the holding tension.

Notices: the working tension window; drive torque added per newton of tension; what a mm of
tensioner travel does; the jump drag at each pulley; each bearing with a drawn clearance, as a
thing to turn by hand; screws that wind down.

## Checked

- Two equal pulleys: path, wrap, holding tension (half the pull) and drive torque agree with hand
  arithmetic; a crossed belt's spans are the inner tangents (tests in `test/Tier/Analysis.hs`).
- The lift: path 534.45 to 546.88 mm over the tensioner's travel, 527.80 mm without the idler,
  and 5.2, 7.5, 7.5 and 16.1 teeth in mesh. The README's hand figures are 5.5 mm short and 6.9 mm
  long of 540, 527.8 mm, and 5.2, 7.5 and 16.

## Not known

- **The tooth hold estimate is not calibrated.** No belt has been loaded to its jump and compared.
  It treats the load as spread evenly over the teeth in mesh, and a printed pulley's pitch error
  puts it on the first few. The default 25 degree flank and zero belt friction are meant to err
  low, but that is a judgement. Read `teeth_hold_n` as a comparison between pulleys and between
  tensions.
- Friction coefficients are inputs. A printed bore that came out tight has more drag than a
  coefficient gives; `drag_n_mm` is where a measured figure goes.
- Binding that grows with tension is not modelled: a screw tilted on its post by the belt's side
  load, or three screws disagreeing in one platform.
- A belt's stiffness is not known for the 6 mm GT2 loop here, so tensioner travel is reported in
  mm of path unless `belt.stiffness_n` is given.
- Only one plane, one belt, one drive, one tensioner. No speed, inertia or belt mass.
