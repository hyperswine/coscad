# Simulation: temperature, mechanism motion and flow

Proposal for coscad at `50892c5` (2.0.2.0), 26 December 2026. Temperature is
built on the branch `thermal` and described in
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

Built on the branch:

- `hold`, `heat`, `convect` and `thermal` lines in a `.coscad` part.
- A steady solve, and a transient one (`thermal time=SECONDS`) by implicit
  Euler from a uniform start.
- A report of the hottest and coldest points, the temperature at every datum,
  the heat each line puts in or takes out, and a verdict against the
  material's softening temperature (exit 2 when it is exceeded).
- Thermal values for the eight materials of the stress table.
- Tests against four problems with known answers.

Not built, in the order I would add them:

1. **A picture and the viewer.** `thermal --view` writing the same page and
   PNG that `stress --view` does, coloured by temperature. `Coscad.Stress.Field`
   takes a stress report today and needs a neutral scalar-field input.
2. **Thermal stress.** Feed the temperature field into `stress` as an
   expansion strain (`stress thermal=REPORT`, or a `heat` line read by both).
   This needs expansion coefficients in the material table and a
   body-strain term in the Hex20 load vector.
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

Proposed, in an `.assemble` file:

```
joint revolute crank frame @axle
joint revolute rod crank @pin
joint revolute rod piston @wrist
joint slider piston barrel @bore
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
  step by virtual work (velocity ratio times load), and the peak. Friction as
  an optional coefficient per joint.
- **Verdict.** Exit 2 on a collision, a loop that cannot close through the
  whole range (a lock-up), or a joint driven past a declared limit.
- **Left out.** Inertia, impact, compliance and backlash. The gear and belt
  analyses stay as they are and can be linked in as ratio joints.
- **Check cases.** A four-bar linkage against its closed form, a slider-crank
  against `x = r cos a + sqrt(l^2 - r^2 sin^2 a)`, and the piston vacuum
  pump's hand-worked torque (0.16 N m at full vacuum).

Size: medium. The syntax and the Newton solve are small; the work is in
making diagnostics as good as the fixed-mate ones and in the animation.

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

## Order

1. Temperature (done on the branch), then its picture and thermal stress.
2. Mechanism motion with quasi-static forces: most recent models are
   mechanisms (pump, clutch gearbox, rack, launcher).
3. The flow network.
4. Lattice Boltzmann, if still wanted.

## Rule for all of them

No simulation is released without a set of cases with known answers in the
test suite, and each report lists what it does not model. `stress` was wrong
in several ways until it was compared with beam theory
([STRESS-CORRECTIONS](2026-11-10-STRESS-CORRECTIONS.md)); the same will be
true of each of these.

## Open decisions

- Whether thermal lines and stress lines in one file should couple
  automatically, or only when `stress` is told to read a thermal report.
- Whether motion joints extend the existing `joint` line (which today
  describes how a part goes on during assembly) or take a new word. They
  describe different things, and I lean to a new word such as `hinge` and
  `slide`.
- Where the flow network's spec lives: a JSON file like `gears` and `float`,
  or lines in the `.assemble`.
