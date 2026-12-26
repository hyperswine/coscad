# Simulation: temperature, mechanism motion and flow

Proposal for coscad at `50892c5` (2.0.2.0), 26 December 2026. Temperature is
built, released in 2.1.0.0 and described in
[THERMAL-COMMAND](2026-12-26-THERMAL-COMMAND.md). Since 2.1.1.0 the temperature viewer is built too, as are
[thermal expansion](2026-12-26-THERMAL-COMMAND.md#thermal-expansion)
and [prescribed motion](2026-12-26-MOTION-COMMAND.md). Follow those
command references for the implemented syntax and validation rules.
The design discussion and review below preserve the earlier alternatives.

## Intent

Answer three kinds of question about a model without leaving it for another
tool, at the level `coscad stress` already works at: good enough to choose
between two designs and to catch a part that will not work, on a desktop, in
seconds to a few minutes.

- **Temperature.** How hot does this part get under this heat, and does it
  soften? How long until it does?
- **Mechanism motion.** As this crank turns, where does everything go, does
  anything collide, and what torque does the load ask for?
- **Flow.** How much pressure does this duct or valve cost, and how fast does
  this pump empty this volume?

High accuracy, turbulence, large deformation and rigid-body dynamics with
contact are out of scope. Each simulation says what it leaves out in its
report, as `stress` does.

## Composing simulations

Keep each analysis useful on its own. Build two concrete, typed couplings
first—`stress` consuming a `thermal` report, and a piston-pump `mechanism`
coupled to a `flow-network`—before generalizing into a declarative wiring
syntax. The piston pump chain at prescribed crank speed looks like this:

| Producer | Quantity | Consumer |
|---|---|---|
| Crank and rod | Piston travel (mm) and speed (mm/s) | Chamber volume and its rate of change |
| Flow network | Pressure on each face (kPa absolute) | Piston load from pressure difference times area |
| Piston load | Axial force (N) | Required crank torque (N m) by virtual work |
| Thermal solve | Temperature field (°C) and reference temperature (°C) | Expansion strain in the structural solve |
| Structural solve | Relative displacement normal to the gap (mm) | Updated clearance for a leakage estimate |

Declare units, positive direction, frame and time or crank angle on each
connection. Resolve names and check dimensions before solving. Record the
connections, conversions and assumptions in the report so a result can be
reproduced. A field also needs its voxel grid metadata (origin, cell size,
dimensions and geometry hash). Reject a mismatched mesh unless a transfer
rule is provided.

Start with one-way evaluation. At prescribed speed the pressure changes the
**required torque**, while the crank trajectory stays fixed. Prescribing
motor torque instead makes speed an unknown. Then advance the mechanical
and fluid states together, checking the pressure and speed residuals at
each time step. Reject undeclared cycles. On convergence failure, write the
report up to the last converged step plus a `failed_step` record
(`time`, `crank_angle`, `residual_pressure`, `residual_speed`, `last_state`)
and exit 1 (distinct from exit 2 for a design limit or collision). Check the
pump against the work balance between shaft torque integrated over angle and
pressure difference integrated over swept volume, allowing for declared
losses and changes in stored energy.

## What exists to build on

| Piece | Where | Reused by |
|---|---|---|
| Voxel grid from the rendered mesh, with partial cells | `Coscad.Stress.Voxel` | temperature, flow |
| Sparse matrices, conjugate gradients, multigrid | `Coscad.Stress.Sparse`, `.Multigrid` | temperature |
| Faces chosen by an anchor or a datum | `Coscad.Stress.Region` (new, lifted out of the stress driver) | temperature, flow |
| Analysis lines beside the geometry | `Coscad.Directive` | temperature |
| Surface field viewer and pictures | `Coscad.Stress.Field`, `.View` | temperature, flow |
| Mates, frames, `joint` lines, fixed-mate loop checks | `Coscad.Assemble`, `Coscad.Constraint` | motion (frame & diagnostic conventions) |
| Mesh intersection | `coscad check` | motion |
| A moving-part sweep with a verdict | `coscad analyze gears` | motion |

## Temperature

Heat conduction is the elasticity problem with one unknown per node instead
of three, so it is the cheapest of the three and was built first.

Built:

- `hold`, `heat`, `convect` and `thermal` lines in a `.coscad` part.
- A steady solve, and a transient one (`thermal time=SECONDS`) by implicit
  Euler from a uniform start.
- A report of the hottest and coldest points, the temperature at every datum,
  the heat each line puts in or takes out, and a verdict against the
  material's softening temperature (exit 2 when it is exceeded).
- Thermal values for the eight materials of the stress table.
- Tests against four problems with known answers.

Proposed thermal work, in order within this area:

1. **A picture and the viewer.** `thermal --view` writing the same page and
   PNG that `stress --view` does, coloured by temperature. `Coscad.Stress.Field`
   takes a stress report today and needs a neutral scalar-field input.
   Use the corner temperatures already available with `thermal --full`.
   Check the colour scale and probe values against the slab solution.
2. **Thermal stress.** Feed a saved thermal report into `stress` as an
   expansion strain (`stress thermal=REPORT --ref-temp=T`). `Coscad.Thermal.Solve`
   produces trilinear (Hex8) corner temperatures while `Coscad.Stress.Hex20`
   uses 20-node serendipity elements; evaluate the trilinear temperature
   directly at Hex20 Gauss points (or average corner values to mid-edge
   nodes). Record voxel grid identity (origin, cell size, dimensions and
   geometry hash) in `coscad.thermal/1` so `stress` verifies an exact grid
   match up front and rejects drift. Add expansion coefficients to the
   material table and a body-strain term to the Hex20 load vector. Require an
   explicit stress-free reference temperature. Test a uniformly heated free
   bar for expansion with zero stress and an axially restrained bar for the
   expected compressive stress.
3. **Printed conductivity.** An effective conductivity for infill and across
   layers, measured on a coupon, as the stress side is doing for modulus
   ([COUPON-CALIBRATION-INTENT](2026-12-22-COUPON-CALIBRATION-INTENT.md)).
4. **Assemblies.** Several bodies with a contact conductance at each mate,
   following the bonded assembly solver.
5. **Radiation** to surroundings, which makes the problem nonlinear; only if
   a model above about 150 C asks for it.

## Mechanism motion

Mates today fix parts rigidly. A mechanism needs joints that leave one
freedom open, a driver, and a solver for closed loops.

Proposed `.assemble` syntax mirrors `mate`'s two-frame convention and uses
`hinge` and `slide` so the existing `joint` assembly instructions keep their
meaning:

```
hinge crank @axle frame @axle
hinge rod @bigend crank @pin
hinge rod @wrist piston @wrist
slide piston @bore barrel @bore min=0 max=25
drive crank 0 360 steps=72
resist piston 0 0 -30        // optional: a load, for the torque
allow-contact cam follower   // optional: pairs allowed to touch
```

- **Solver.** `Coscad.Constraint` only propagates rigid fixed mates and
  checks loop residuals; mechanism motion needs a dedicated `Coscad.Mechanism`
  solver. Planar mechanisms embedded in 3D are overconstrained in 6-DOF
  rigid-body coordinates (the slider-crank above has 18 DOF and 20 scalar
  constraints, giving a rectangular, rank-deficient Jacobian). Solve in
  minimal joint coordinates with damped least-squares (Levenberg-Marquardt /
  SVD pseudoinverse) on the loop-closure equations, verifying the converged
  residual norm against `tolerance`. This handles both 3D-embedded planar
  loops and near-singular dead-center positions. Loops of this size are tens
  of unknowns.
- **Outputs.** Position and velocity ratio of every part against the driven
  coordinate, the travel of each joint, collisions at each step from the
  existing mesh intersection (ignoring pairs directly connected by a declared
  `hinge`, `slide` or `mate`, plus any `allow-contact` pair), the smallest
  **sampled** clearance with its sample spacing, and an animation in the site
  viewer.
- **Quasi-static forces.** With a `resist` line, the driving torque at each
  step by virtual work (velocity ratio times load), and the peak.
- **Verdict.** Exit 2 on a collision, a joint driven past a declared limit,
  or a confirmed lock-up; exit 1 on numerical solver failure. Distinguish
  numerical failure from a confirmed lock-up.
- **First-stage limits.** No inertia, impact, compliance, backlash or
  friction. The gear and belt analyses stay as they are and can be linked in
  as ratio joints.
- **Check cases.** A four-bar linkage against its closed form, a slider-crank
  against `x = r cos a + sqrt(l^2 - r^2 sin^2 a)`, and the piston vacuum
  pump's hand-worked torque (0.16 N m at full vacuum).

Size of the first stage: medium. The syntax and minimal-coordinate damped
least-squares solve are modest; the bulk of the work is diagnostics on par
with `Coscad.Constraint` and animation in the viewer.

### From prescribed motion to dynamics

Stage the additions in order of solver complexity:

1. **Springs and viscous damping.** Add a spring with a rest length or angle
   and viscous damping. Both remain pure virtual work; a speed-dependent
   force needs an explicit time law for the drive.
2. **Joint reactions and Coulomb friction.** Coulomb friction depends on
   normal joint reaction forces (such as piston side-load and pin radial
   loads), which cannot be obtained from virtual work alone and require
   solving static force/moment equilibrium (Lagrange multipliers / constraint
   reactions) on every body. Report the assumed friction law and what happens
   at zero speed.
3. **Single-DOF torque-driven dynamics.** Allow a torque-driven mechanism
   with masses, moments of inertia and initial positions and velocities,
   keeping the first dynamic solver to one independent coordinate. Stop at
   contact or a hard limit and report the event. Impact response remains out
   of scope.

Check static spring deflection, the period and decay of a damped oscillator,
and the angular acceleration of a flywheel under constant torque. For a
crank sweep, refine the step near small gaps and singular positions. Report
the smallest **sampled** clearance and the sample spacing. A failed
iteration alone does not prove a mechanism has locked.

## Flow

Two tools at two prices.

**A network model first.** Volumes, pipes, orifices, check valves and a
source, kept in its own JSON spec (`coscad.flow-network/1`, like `gears` and
`float`) so it works standalone for plumbing and tank sizing, with an
optional binding to an `.assemble` joint when coupled:

```json
{"schema": "coscad.flow-network/1", "fluid": "air", "gas_model": "isothermal",
 "nodes": [{"name": "tank", "volume_cm3": 500, "pressure_kpa": 101.3},
           {"name": "ambient", "pressure_kpa": 101.3}],
 "elements": [{"kind": "piston", "from": "tank", "to": "ambient",
               "swept_cm3": 3.14, "dead_cm3": 0.35, "rpm": 120},
              {"kind": "orifice", "from": "ambient", "to": "tank", "diameter_mm": 0.2}]}
```

- **Integrator and stability.** Small dead volumes near vacuum and check
  valves switching at $\Delta P = 0$ make explicit RK integrators stiff and
  prone to chattering or negative pressures. Use an adaptive implicit-capable
  integrator (backward Euler or BDF2 with step halving), a small smooth
  cracking band on check valves, and enforce $P > 0$.
- **Gas model.** Require an explicit `gas_model` (`"isothermal"` or
  `"adiabatic"`) so chamber energy accounting and the pump work-balance check
  are unambiguous.
- **Outputs and checks.** Reports pressure against time, the limit pressure
  and the flow through each element. Accuracy is bounded by the supplied loss
  coefficients. Check cases: Hagen-Poiseuille in a pipe, the isothermal
  pump-down of a volume, choked flow through an orifice.

**A field solver second, and only if the network proves too coarse.** Lattice
Boltzmann (D3Q19, single relaxation time) on the voxel grid of the fluid
region, which is the bounding box or a named envelope less the part. It needs
no body-fitted mesh, takes any printed geometry, and is a few hundred lines.
Lines in the part: `inlet lft 0.5` (m/s), `outlet rt`, `flow fluid=air cell=0.5`.
It reports pressure drop, the velocity field, and force on the part.

Its limits are firm: low Mach number, Reynolds numbers in the hundreds at an
affordable grid, no free surface, no compressibility. So it suits ducts,
valves and slow drag, and does not suit a glider wing, a propeller or the
waves on a hull; the flight and float analyses stay the tools for those.
Check cases: plane Poiseuille flow, flow past a cylinder at Reynolds 20 and
100 (drag coefficient and shedding frequency).

Size: the network is small; the field solver is large, mostly in run time and
in the checks.

### A small leakage model for a greased shaft

Consider a 4 mm shaft in a 4.4 mm bore with two 12 mm sealing lengths and
a vented chamber between them. Each submerged end is a separate path
into the chamber. Use the water head relative to the chamber, radial gap,
wetted length and viscosity to estimate leakage. For a stationary concentric
shaft and a narrow gap filled with one Newtonian liquid, start with the
laminar annular-flow solution. Check the thin-gap limit, where doubling
the radial gap increases flow about eightfold at fixed pressure difference.

That baseline cannot predict water displacing grease. The proposed field
solver also lacks a moving interface and a grease rheology model. Measure
time to first water ingress at several heads and shaft speeds, first with
an ungreased control, then with a known grease and measured printed gap.
Keep the vent clear and record dry trials as a lower bound on ingress time.
Only add a speed-dependent or yield-stress model when measurements support
it. Report the calibration range and leave unsupported cases unresolved.

## Order

Steady and transient temperature are available in 2.1.0.0. Next:

1. Show temperature in the field viewer and PNG output (`thermal --view`).
2. Couple thermal expansion to structural stress (`stress thermal=REPORT --ref-temp=T`),
   closing the thermal-structural loop while both solvers share `Coscad.Stress.Voxel`.
3. Sweep mechanisms, check collisions and compute quasi-static torque.
4. Add springs and viscous damping, then joint reactions, Coulomb friction
   and single-DOF inertia.
5. Build the flow network and couple it to the piston pump (prescribed speed
   first, then motor torque feedback), and use structural displacements to
   update clearances where the small-deformation assumption holds.
6. Add 3D flow only for questions the network cannot answer. Evaluate
   specialized models such as grease leakage against bench measurements
   before committing to a more general fluid solver.

## Rule for all of them

No simulation is released without a set of cases with known answers in the
test suite, and each report lists what it does not model. `stress` was wrong
in several ways until it was compared with beam theory
([STRESS-CORRECTIONS](2026-11-10-STRESS-CORRECTIONS.md)); the same will be
true of each of these.

## Settled decisions

- **Thermal-to-stress invocation.** `stress thermal=REPORT --ref-temp=T`
  reads a saved thermal report; coexisting thermal and stress directives stay
  independent. A `--run-thermal` convenience flag can be added later without
  making coupling implicit.
- **Mechanism joints and allowed contacts.** `hinge` and `slide` mirror
  `mate`'s two-frame syntax with optional `min=`/`max=` limits. Collision
  checks ignore pairs directly connected by a declared `hinge`, `slide` or
  `mate` by default, with `allow-contact <partA> <partB>` for other
  intentional contacts.
- **Flow network location.** Standalone JSON (`coscad.flow-network/1`) like
  `gears` and `float`, with an optional `"drive": {"assembly": ..., "joint": ...}`
  binding when coupled to a mechanism.
- **Coupled solver controls.** Expose only `dt_max`, `tol` and `max_iter`
  with sensible defaults; on failure, write the partial report plus a
  `failed_step` diagnostics object and exit 1.

## Review comments, 26 December 2026

Comments on the two amendments above (`ba4a3a1` and `30486b7`) and on the
first change built from them, `thermal --view`, as it stood uncommitted that
afternoon. They are comments: nothing above has been changed to match them.

### On the amended proposal

1. **"Settled decisions" have not been settled by the owner.** The second
   amendment turned the open questions into decisions (joint syntax, where
   the flow spec lives, the solver controls). Read that section as proposed
   answers until the owner has agreed to each.
2. **Skipping collisions between jointed parts hides real failures.** The
   sweep ignores any pair connected by a `hinge`, `slide` or `mate`. A rod
   that hits the crank web and a piston that binds in its bore are such
   pairs. Compare each connected pair's overlap with its overlap at the
   starting pose and report growth, in place of ignoring the pair.
3. **The joint lines leave four things undefined.**
   - Which axis of a frame a hinge turns about and a slide moves along
     (`mate` opposes the normals; say whether the normal is the axis).
   - Where a slide's `min=0` is measured from.
   - Which joint `drive crank 0 360` drives. A part can carry two hinges
     (the rod does), so `drive` should name a joint, not a part.
   - The frame a `resist` force is given in and the point it acts at. On a
     turning part the point changes the torque.
4. **`stress thermal=REPORT --ref-temp=T` mixes two forms.** `key=value` is
   how a `stress` line in the file takes settings; `--ref-temp` is a command
   flag. Say which it is. The coupling also needs corner temperatures by
   grid index: today only `--full` writes the corners, and by position.
   "Geometry hash" should be defined as a hash of the set of solid cells.
5. **The solver text asks for an SVD.** The package has no linear algebra
   library. Damped normal equations (Levenberg-Marquardt on `J^T J + λI`)
   solved with what `Coscad.Linalg` and `Coscad.Stress.Sparse` already have
   do the same job. The count for the slider-crank (18 freedoms, 20
   constraints) is right.
6. **Order item 5 bundles three things.** The flow network, its coupling to
   the pump, and clearance updates from structural displacement. The last
   belongs with thermal stress (item 2), which produces the displacement.
7. **Add to "Rule for all of them": a new line word lands with the editor's
   parser.** `hold`, `heat`, `convect` and `thermal` shipped in 2.1.0.0
   without it; CI's comparison of the editor syntax with the compiler failed
   on the release commit and extension 2.0.3 had to follow in 2.1.0.1. This
   applies to `hinge`, `slide`, `drive`, `resist` and `allow-contact`.
   `allow-contact` would also be the first hyphenated line word; check the
   `.assemble` lexer takes it, or use one word.
8. **The exit codes agree with the contract** (1 could not run, 2 the design
   has a problem), and a partial report on exit 1 is consistent with the
   stress report being written when a safety factor is missed.
9. **Small.** The flow example has no check valve though the text relies on
   them. The integrator paragraph uses `$\Delta P$`; the other pages write
   such things in plain text.

### On `thermal --view`

The diff was copied to a scratch worktree and run there. It builds with
`-Werror`, the suite passes (2,454 checks), the generated viewer script is
valid JavaScript, and the heat sink example writes its three files. The page
was not opened in a browser. Most serious first:

1. **It breaks the public API, and the release check fails on it.** It adds
   the fields `lrFaceList` to `LineReport` and `rpCorners` to
   `ThermalReport`, both exported by `Coscad.Thermal.Part` in 2.1.
   `sol scripts/release-check.sol check` reports "breaking API changes since
   2.1.0.0". CONTRIBUTING section 2 holds breaks until 3.0. Carry the faces
   and the corner map in a new record beside the report, as `Thermal` sits
   beside `Analysis`.
2. **The picture usually hides the hottest point.** The camera picks its
   side from the hot spot's x and y and always looks from above. A part
   heated from below, which is the usual case and the shipped example, shows
   no hot face: the heat sink picture is blue and green with a legend that
   runs to red. Look from below when the hottest point is in the lower half.
3. **A transient run can contradict itself.** The verdict covers every step;
   the field, "Hottest" and the colours are the final step. A part that
   overshot and then cooled reads "over limit" beside a maximum under the
   limit. Show the hottest step, or state the peak and its time beside the
   final field.
4. **Convection faces are exported and never marked**, and a surface corner
   missing from the corner map is drawn at the coldest temperature without
   a word. The second should be an error.
5. **The reference pages were not updated**: `docs/REFERENCE.md`,
   `man/coscad.1`, `site/language.html` and `CHANGELOG.md` list `thermal`
   without `--view`. The change also needs a minor version (the check flags
   `--view`, `thermal-view` and four new exports as additions) and an issue.
6. **Small.** An unstressed `stress --view` picture now draws mid-scale green
   where it drew blue (the span test is `<= 1e-9` and the floor is `1e-9`).
   `Coscad.Stress.Field` now imports `Coscad.Thermal.Part`; a neutral field
   module would sit better outside `Stress`, though moving it is a rename
   and so a 3.0 matter.
