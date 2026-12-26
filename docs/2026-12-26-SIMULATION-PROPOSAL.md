# Simulation: temperature, mechanism motion and flow

Proposal for coscad at `50892c5` (2.0.2.0), 26 December 2026. Temperature is
built, released in 2.1.0.0 and described in
[THERMAL-COMMAND](2026-12-26-THERMAL-COMMAND.md); the rest is proposed.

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

Keep each analysis useful on its own. Let a model name a result and connect
it to another analysis explicitly. The first example to build is a piston
pump. With prescribed crank speed, the chain looks like this (illustrative
wiring, no new syntax agreed yet):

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
reproduced. A field also needs its geometry and sampling locations. Reject
a mismatched mesh unless a transfer rule is provided.

Start with one-way evaluation. At prescribed speed the pressure changes the
**required torque**, while the crank trajectory stays fixed. Prescribing
motor torque instead makes speed an unknown. Then advance the mechanical
and fluid states together, checking the pressure and speed residuals at
each time step. Reject undeclared cycles and report the last converged
step if feedback fails. Check the pump against the work balance between
shaft torque integrated over angle and pressure difference integrated over
swept volume, allowing for declared losses and changes in stored energy.

## What exists to build on

| Piece | Where | Reused by |
|---|---|---|
| Voxel grid from the rendered mesh, with partial cells | `Coscad.Stress.Voxel` | temperature, flow |
| Sparse matrices, conjugate gradients, multigrid | `Coscad.Stress.Sparse`, `.Multigrid` | temperature |
| Faces chosen by an anchor or a datum | `Coscad.Stress.Region` (new, lifted out of the stress driver) | temperature, flow |
| Analysis lines beside the geometry | `Coscad.Directive` | temperature |
| Surface field viewer and pictures | `Coscad.Stress.Field`, `.View` | temperature, flow |
| Mates, frames, `joint` lines, loop closure | `Coscad.Assemble`, `Coscad.Constraint` | motion |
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
2. **Thermal stress.** Feed the temperature field into `stress` as an
   expansion strain (`stress thermal=REPORT`, or a `heat` line read by both).
   This needs expansion coefficients in the material table and a
   body-strain term in the Hex20 load vector. Require an explicit
   stress-free reference temperature. Test a uniformly heated free bar
   for expansion with zero stress and an axially restrained bar for the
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

Illustrative `.assemble` syntax. Prefer `hinge` and `slide` so the existing
`joint` instructions for putting parts together keep their meaning:

```
hinge crank frame @axle
hinge rod crank @pin
hinge rod piston @wrist
slide piston barrel @bore
drive crank 0 360 steps=72
resist piston 0 0 -30        // optional: a load, for the torque
```

- **Solver.** One driven coordinate; at each step, Newton iteration on the
  loop-closure equations of the remaining joints. `Coscad.Constraint` already
  closes loops for fixed mates; this adds free coordinates to it. Loops of
  this size are tens of unknowns.
- **Outputs.** Position and velocity ratio of every part against the driven
  coordinate, the travel of each joint, collisions at each step from the
  existing mesh intersection, the smallest clearance, and an animation in the
  site viewer.
- **Quasi-static forces.** With a `resist` line, the driving torque at each
  step by virtual work (velocity ratio times load), and the peak. Friction
  comes in the next stage.
- **Verdict.** Exit 2 on a collision, a joint driven past a declared limit,
  or a sweep that cannot be completed. Distinguish numerical failure from
  a confirmed lock-up.
- **First-stage limits.** No inertia, impact, compliance or backlash. The gear and belt
  analyses stay as they are and can be linked in as ratio joints.
- **Check cases.** A four-bar linkage against its closed form, a slider-crank
  against `x = r cos a + sqrt(l^2 - r^2 sin^2 a)`, and the piston vacuum
  pump's hand-worked torque (0.16 N m at full vacuum).

Size of the first stage: medium. The syntax and the Newton solve are small; the work is in
making diagnostics as good as the fixed-mate ones and in the animation.

### From prescribed motion to dynamics

Add a spring with a rest length or angle, viscous damping and joint
friction before adding inertia. A speed-dependent force needs an explicit
time law for the drive. Report the assumed friction law and what happens
at zero speed. Then allow a torque-driven mechanism with masses, moments
of inertia and initial positions and velocities. Keep the first dynamic
solver to a single independent coordinate. Stop at contact or a hard
limit and report the event. Impact response remains out of scope.

Check static spring deflection, the period and decay of a damped oscillator,
and the angular acceleration of a flywheel under constant torque. For a
crank sweep, refine the step near small gaps and singular positions. Report
the smallest **sampled** clearance and the sample spacing. A failed Newton
iteration alone does not prove a mechanism has locked.

## Flow

Two tools at two prices.

**A network model first.** Volumes, pipes, orifices, check valves and a
source, written as lines in a small spec and solved as a system of ordinary
differential equations in time:

```json
{"schema": "coscad.flow-network/1", "fluid": "air",
 "nodes": [{"name": "tank", "volume_cm3": 500, "pressure_kpa": 101.3},
           {"name": "ambient", "pressure_kpa": 101.3}],
 "elements": [{"kind": "piston", "from": "tank", "to": "ambient",
               "swept_cm3": 3.14, "dead_cm3": 0.35, "rpm": 120},
              {"kind": "orifice", "from": "ambient", "to": "tank", "diameter_mm": 0.2}]}
```

It reports pressure against time, the limit pressure and the flow through
each element. Its accuracy is that of the loss coefficients it is given. It
answers the pump, tank and plumbing questions and is a few hundred lines.
Check cases: Hagen-Poiseuille in a pipe, the isothermal pump-down of a volume,
choked flow through an orifice.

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

1. Show temperature in the field viewer and PNG output.
2. Sweep mechanisms, check collisions and compute quasi-static torque.
3. Add springs, damping, friction and inertia in stages.
4. Build the flow network and couple it to the piston pump. Validate
   prescribed speed before closing the motor torque feedback loop.
5. Couple thermal expansion to structural stress, then use displacements
   to update clearances where the small-deformation assumption holds.
6. Add 3D flow only for questions the network cannot answer. Evaluate
   specialized models such as grease leakage against bench measurements
   before committing to a more general fluid solver.

## Rule for all of them

No simulation is released without a set of cases with known answers in the
test suite, and each report lists what it does not model. `stress` was wrong
in several ways until it was compared with beam theory
([STRESS-CORRECTIONS](2026-11-10-STRESS-CORRECTIONS.md)); the same will be
true of each of these.

## Open decisions

- Should an explicit thermal connection read a saved report or run the
  thermal solve in the same invocation? Coexisting directives alone should
  leave the analyses independent.
- How should a hinge or slide name the two frames, its limits and the
  pairs allowed to touch during a sweep?
- Should a flow network live in JSON like `gears` and `float`, or in the
  assembly? Either representation needs stable names for connections.
- Which time-step and convergence controls should a coupled run expose,
  and how should a user inspect a failed step?
