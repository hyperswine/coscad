# Kinematics and analysis files

Proposal for coscad at 2.1.1.0 (unreleased), 26 December 2026. See [the implemented subset](MECHANICAL-STUDIES.md) for M1–M4. Reach, study chaining and standalone mechanism inspection remain proposals. It changes where the inputs of the simulation commands are written,
not what the solvers do. The commands it would reorganise are described in
[MOTION-COMMAND](2026-12-26-MOTION-COMMAND.md),
[THERMAL-COMMAND](2026-12-26-THERMAL-COMMAND.md) and
[STRESS-COMMAND](2026-10-27-STRESS-COMMAND.md).

## Intent

Separate what a model is from what is asked of it.

- A `.coscad` part and a `.assemble` assembly say what the thing is and how
  it is built.
- A new `.kinematics` file says how an assembly can move: its joints and
  their limits.
- A new `.analysis` file states one study of a model: the supports, loads,
  temperatures, driven motion or targets, and what to report.

A model can then have many studies, and none of them changes the model.

## Motives

1. **Analysis inputs are in three places.** `support`, `load`, `stress`,
   `hold`, `heat`, `convect` and `thermal` are lines in the part. `hinge`,
   `slide`, `drive`, `resist` and `allow-contact` are lines in the assembly.
   Gears, float, flight, mass and bonded assembly stress take JSON files.
   Each new analysis has had to choose one of the three.
2. **One study per model.** A part carries one `stress` setup and one
   `thermal` setup. An assembly carries exactly one `drive`. Comparing two
   load sets, two cell sizes or two sweeps means editing the model or copying
   it.
3. **Inverse kinematics needs somewhere to go.** `coscad motion` already
   solves a position problem: given the driven joint, damped least squares on
   the loop equations finds every passive joint. Reaching a target with the
   tip of an arm is the same residual with a different source. What it lacks
   is a way to state a target pose or a path of them, more than one driven
   coordinate, and a rule for chains with spare freedom. Targets and paths
   are study inputs: one arm has many of them. They do not belong in the
   assembly, and a single `drive` line cannot express them.
4. **Static poses and studies have different needs.** Inline loading already
   solves the first pose without a tangent, including valid toggle positions.
   A sidecar lets a static assembly stay independent of the chosen sweep.
5. **Coupled runs are joined by hand.** Thermal expansion is two commands and
   a report path: `thermal --full`, then `stress --thermal REPORT --ref-temp
   C`. A study file can name both steps.
6. **Compatibility.** Preserve inline examples and compare migrated reports
   across all samples, including transforms, effort, rates, limits and contact.

## The `.kinematics` file

It names an assembly and turns some of its mates into joints. The assembly
keeps ordinary `mate` lines for the rest pose, so every static command reads
the `.assemble` exactly as it does today and never solves a mechanism.

```
// arm.kinematics
model arm.assemble
hinge shoulder upper @root base @mount min=-90 max=90
hinge elbow fore @root upper @tip min=0 max=150
slide grip jaw @rail fore @rail min=0 max=18
allow-contact jaw fore
```

- `model FILE` names the assembly. Parts and frames are the assembly's.
- Each framed joint unlocks exactly one matching mate in child/parent order.
  A hinge retains the gap and a slide retains the roll. Ordinary mates define
  static rest. The passive solver seed `initial=` defaults to zero. Drive
  endpoints are absolute joint values. A seed can select a closed-loop branch.
- World slides and hinges replace fixed placements without requiring frames.
  Zero means the original placement. Signed coupling equations use radians
  and mm internally. See the study guide for units and examples.
- `allow-contact` stays here: it is a fact about the mechanism, not a study.
- Mates that no joint replaces stay rigid.

## The `.analysis` file

One file is one study. It names a model, which is a `.coscad`, a `.assemble`
or a `.kinematics` file, and the kind of study follows from the lines used.

```
// sweep.analysis: what the motion command does today
model pump.kinematics
drive axle 0 360 steps=72
resist piston @wrist -20 0 0
```

```
// reach.analysis: inverse kinematics
model arm.kinematics
reach fore @tip 120 40 60
reach fore @tip 120 40 20
reach fore @tip 60 90 20
resist fore @tip 0 0 -5
prefer least-motion
```

```
// hot-bar.analysis: temperature, then the stress it causes
model bar.coscad
hold lft 70
hold rt 70
thermal material=steel cell=1
then
stress material=steel cell=1 ref-temp=20
```

- Structural and thermal lines are the ones a part accepts today, with the
  same meaning. Faces and datums are the model's.
- `drive` and `resist` are today's motion lines.
- `reach PART @FRAME x y z [rx ry rz]` is a target for a frame's origin, and
  for its orientation when the three angles are given. Several `reach` lines
  form a path, solved in order, each seeded from the one before.
- `prefer least-motion` or `prefer mid-range` chooses among the poses of a
  chain with spare freedom.
- `then` runs the next block on the result of the one before. The first use
  is temperature into stress on the same grid.

## Proposed command extensions

```sh
coscad run reach.analysis --view      # the study's kind chooses the solver
coscad motion pump.kinematics         # a mechanism alone: validate it, report its freedom
```

- `coscad run FILE.analysis` writes the same reports the present commands
  write (`coscad.stress`, `coscad.thermal/1`, `coscad.motion/1`), with the
  study file's path and digest added.
- `coscad stress part.coscad` and `coscad thermal part.coscad` keep working
  on the lines in the part. They are the short form for a single study.
- `coscad validate` accepts both new file types and resolves every part,
  frame, face and datum they name.

## Inverse kinematics

What exists: `closeLoop` and `tangent` in `Coscad.Mechanism.Closure`, pose
propagation over a spanning forest, clearance checks at each pose, effort by
virtual work, joint limit checks and the HTML playback.

What must be added:

1. **A target residual.** The difference between a frame's world pose and
   the target, scaled by the closure tolerances, appended to the loop
   residual.
2. **More than one unknown set.** `sweep` assumes one driven coordinate and
   solves the rest. With targets, every joint is unknown.
3. **Underdetermined systems.** `eliminate` rejects a singular Jacobian and
   `tangent` expects one velocity. A chain with spare freedom has many
   answers. The damped least-squares step stays; the solve must accept a
   wide Jacobian and apply the `prefer` rule in its null space.
4. **Limits inside the solve.** `min=` and `max=` are checked after the
   fact today. Here they bound each step, otherwise the answer can be a pose
   the joints cannot reach.
5. **Unreachable targets.** Report the best sampled pose and residual. Exit
   2 only for a proven bound violation. Nonconvergence alone exits 1.
6. **Rank.** Project the target Jacobian onto the null space of the closure
   equations, with separate translation and rotation scales. A four-joint
   crank slider has one independent coordinate. A planar two-link arm has
   at most two independent translational directions even with an XYZ target.

Limits to state in the report: the solver follows one branch from its seed
(elbow up or elbow down), it can stall near a singular pose, and it does not
enumerate solutions.

Check cases: a two-link planar arm against the closed-form angles for both
branches; a target outside the reach circle; a three-link planar arm reaching
a point, compared with the least-motion answer worked by hand; the pump
driven by a target on the piston, compared with the forward sweep.

## Compatibility

2.x is additions only.

- `stress` and `thermal` lines in a part are released. They stay, unchanged.
- Inline motion remains supported. Sidecars reference static assemblies.
- New file types, a new `run` command and new report fields are additions.
- The JSON specs for gears, float, flight and mass stay. They could gain a
  line form in `.analysis` later; that is not part of this proposal.

## Costs and open questions

- **Names defined elsewhere.** A study names faces, datums and frames from a
  model it does not contain. Renaming one breaks a file the model's own
  check cannot see. `validate` on the study, and a project-wide check that
  finds every study of a model, are the answer; the second does not exist.
- **Two more file types** for the editor extension, the reference, the
  manual page and the release check.
- **Does `.kinematics` earn its own file?** The joints could live in the
  study. They are kept apart because several studies share one mechanism and
  because limits and allowed contacts are design facts.
- **Site pages.** `coscad site` adds a motion link when the assembly has
  motion lines. It would take the studies to show as arguments instead.
- **Subassemblies.** A referenced assembly moves as one rigid body today.
  Whether a `.kinematics` file can name another one is undecided.

## Order of work

M3 and M4 share the existing sweep and report. Keep the 73-pose pump parity
test. Future M8 starts with rank-aware reach and bounded steps, then adds
preferences for spare freedom. Preserve existing material, grid, coordinate
and reference-temperature checks when adding thermal-to-stress chaining.
