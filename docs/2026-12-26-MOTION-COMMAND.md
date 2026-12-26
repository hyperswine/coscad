# Prescribed mechanism motion

From the repository root, run either example and open the corresponding
HTML file. The page contains all meshes and sample data. Drag to orbit,
scroll to zoom, and play or scrub the samples. Playback speed is for
inspection only. Building a site with `coscad site /tmp/guide examples/motion/pump/pump.assemble`
also puts a playback link and the motion report on the build page. A sweep
that collides, passes a limit or stops part way is a warning there: the
build page is still written, with the playback of what was found.

```sh
coscad motion examples/motion/pump/pump.assemble --view -o /tmp/pump.json
coscad motion examples/motion/pump/four-bar.assemble --view -o /tmp/four-bar.json
```

## Declaring motion

Place the ground with `fixed` and name one joint to drive. The following
lines use the oriented frames defined by the four pump parts.

```
fixed base
hinge axle crank @axle base @axle
hinge pin rod @pin crank @pin
hinge wrist rod @wrist piston @wrist
slide travel piston @guide base @guide initial=38 min=22 max=38
drive axle 0 360 steps=72
resist piston @wrist -20 0 0
```

- `hinge name child @frame parent @frame` uses the same opposed normals and
  aligned up axes as a zero-roll `mate`. Positive roll is right-handed
  about the parent's outward normal, in degrees.
- `slide` takes the same arguments. Zero means coincident origins. Positive
  displacement separates them along the parent normal in mm.
- `initial=` seeds each passive coordinate at the first pose (default zero).
  Choose a seed near the desired assembly branch. `min=` and `max=` check
  each sample using the assembly's position or angular tolerance. Values
  are numeric literals. Use distinct aliases for separate moving bodies.
  A referenced subassembly moves as a rigid body at its first pose.
- `drive` names a joint. Use distinct endpoints and 1 to 10000 intervals.
  Both endpoints are included. Up to 64 moving joints are accepted.
  Rigid mates can coexist with moving joints. Static commands use the
  first pose, which needs the loops to close there and nothing more: a
  start on a toggle loads, although `motion` cannot leave it. The separate `joint` line remains an assembly instruction.
- `resist part @frame fx fy fz` applies a world-space force in N at the
  named moving frame's origin. Forces add. Drive effort cancels their
  virtual work. A positive effort drives the positive coordinate.
- `allow-contact a b` permits the initial overlap of that pair. The same
  rule applies to mated and jointed pairs. Their overlap is still measured
  at every step. Growth beyond 0.01 mm³ fails, as does any overlap above
  that threshold on other pairs. Inspect the initial pose with `coscad check`
  to catch unintended starting overlaps. A constant volume can mask a
  changing interference pattern.

## Interpreting the report

`coscad.motion/1` stores sampled poses as three rotation rows followed by
translation in mm. Apply them to part-local points as R p + t. Each
sample includes joint coordinates, velocity ratios, world origin rates,
angular rates, signed effort, travel violations and per-pair surface gaps
and intersection volumes. All rates are per radian of a hinge drive or
per mm of a slide drive. Angular rates and hinge ratio numerators use
radians. Effort is N m for a hinge, N for a slide. The summary gives peak
absolute effort, signed sampling interval and the smallest sampled gap
both overall and excluding connected or allowed pairs.

A spanning forest propagates fixed and moving frame transforms. Remaining
edges supply position and rotation closure equations. The solver uses
damped least squares with column scaling, checks both closure tolerances
and differentiates the loop equations for the velocity ratios. These
ratios seed the next pose. Reduce the step near a toggle or a narrow gap.
The solver can change branches and collisions can occur between samples.
The analysis omits friction, backlash, compliance, inertia and impact.

Exit 0 means all samples passed. Exit 2 covers collision, joint limit or a
proven lock-up. One geometric proof compares the two reachable circles
of a floating pin with the distance between their centres. A singular
tangent or failed iteration without such evidence exits 1. After a valid
start, a failed loop step leaves the successful samples and a
`failed_step` diagnostic. Invalid input or an invalid starting pose can
prevent report creation.

## Checks

The pump uses an 8 mm crank, a 30 mm rod and a constant 20 N load.
Its slider position is 8 cos(a) + sqrt(900 − 64 sin²(a)) mm. Effort is
0.020 times the derivative with respect to radians, giving −0.160 N m
at 90° and a sampled absolute peak of about 0.166 N m. This example
prescribes the load independently of chamber pressure. The four-bar is
a parallelogram with a unit angular velocity ratio on its open branch.

The regression suite also uses the 5 mm throw, 40 mm rod and prescribed
32 N force from `models/piston-vacuum-pump`. Over 361 samples the magnitude
is 0.160 N m at 90° and peaks at 0.16125 N m. This tests the linkage
equations independently of valve behaviour and pressure.

Run the structural, thermal and motion tests together with
`cabal test coscad-test --test-options=--simulation-only`.
