# What the analysis commands cannot do yet

A report on the limits of coscad's analysis commands at 2.1.1.0, written 3 January 2027 after
the rail quick lock (`models/rail-quick-lock`) was run through `stress` and `motion`. It
collects what each command's own page says it leaves out, adds what that model showed in
practice, and ranks the gaps by what they cost. It proposes nothing new: the fixes already
written up are linked at the end.

## Summary

Nothing in the suite models contact between parts. Each command works on what the author
declares (a support, a load, a fit, a normal force), not on what the parts do to each other.
For a mechanism that works by one part squeezing another, that leaves the central question to
a hand calculation.

The three gaps that cost the most on the quick lock:

1. **No contact in `stress`.** The sleeve clamps a rail; the solver cannot press one on the
   other.
2. **Loads and supports only on whole flat faces.** A cam bears on two lines; the run put the
   load on the rim of a screw hole.
3. **No preload from interference.** How hard a squeezed fit pushes back is not computed, so
   friction and holding force rest on an assumed load.

## The case: what the runs could and could not say

The quick lock is a split sleeve on a 2020 rail, closed by an M5 screw and a cam lever.

| Question | Answered by | How well |
|---|---|---|
| Does the lever clear everything through its swing? | `motion` | Yes, directly. |
| Is the cam over centre when the lever is down? | `motion` gaps by angle | Yes: it showed the first drawing was not. |
| How far do the ears move to close the sleeve on the rail? | `stress`, free sleeve | Yes, within a linear model. |
| Is the cam's throw enough to lock? | that run plus arithmetic | Yes, but by hand from two runs. |
| Stress in the sleeve when locked | `stress` with a stand-in support, plus a beam sum | Roughly. The rail's reaction was assumed, not solved. |
| Hand force on the lever | by hand | Not from any command. |
| Holding force along the rail | by hand, friction assumed 0.3 | Not from any command. |

Both studies changed the drawing four times, so they earned their place. The point of this page
is the right-hand column's lower half.

## Stress (`coscad stress`)

- **No contact.** One part is solved alone. An assembly study bonds the faces the author names
  or joins them with a spring; nothing finds a contact, opens one, or lets a face slide.
- **Linear and isotropic.** Small strains, no yielding, no creep, no large deflection. Printed
  layers are not weaker in the model.
- **The across-layer figure assumes layers stacked along z.** It is reported in the frame the
  part is drawn in. A part printed in another orientation (the sleeve stands on an end) gets a
  figure that does not apply, with nothing to say so but a note.
- **A single part is solid.** Walls and infill are modelled only in the assembly study, and
  there the infill's stiffness law is an assumption until measured.
- **Cube cells.** Curved and thin features are stair-stepped, and the peak stress is the
  largest Gauss-point value, so it moves with the cell size. The report says to refine; the
  60,000-cell budget stopped a finer run on a 72 mm lever at 0.6 mm cells.
- **Supports and loads pick whole flat faces.** A face is one anchor of the bounding box, or
  every face on a plane through a datum. There is no way to load a cylinder's surface, a strip,
  a patch or a line, and a bare datum is a singular point load. A plane that falls between two
  cell levels is refused as ambiguous.
- **Supports hold in every load case.** Two cases with different supports need two files.
- **A study needs its own file.** The support and load lines sit beside `main`, so studying
  three parts of a one-source model means three copies of the source with `main` changed.
- **The assembly study has no strength verdict**, and its spring joints have no measured
  stiffness yet.

## Motion and studies (`coscad motion`, `coscad run`)

- **Rigid parts on prescribed joints.** No friction, backlash, compliance, inertia or impact.
  An intended squeeze (a cam over its tightest point, a snap) is reported as a collision.
- **Effort comes only from stated `resist` forces.** The command cannot derive the force on a
  lever from the clamp it makes.
- **Sampled poses.** A collision between two samples is missed, and the solver can change
  branch near a toggle.
- **Gaps are the smallest distance between two parts**, not between two named faces. On the
  quick lock the cam-to-ear gap was hidden above 0.8 mm by a cheek 0.8 mm from a wall.
- **Fit bands check what is declared.** They do not measure a feature from the mesh; a
  clearance declared larger than the real one is not caught.
- **Friction uses a declared normal load** and a coefficient range. It is Coulomb only: no
  dependence on speed, pressure, temperature, wear or lubricant.
- **`play` adds clearances along one line.** It does not turn a clearance into an angle or
  carry it through a ratio.

## Geometry and print checks (`coscad check`, `coscad analyze printcheck`)

- `check` tests the parts as drawn. A fit that clears by 0.1 mm passes whether or not the
  printer can hold it.
- `printcheck` gives no verdict: it ranks bodies by bed contact, height and a tip index whose
  limits are guesses. It raised no flag on the clamp bolt's nut (277 mm2 of contact), which
  came off the bed three times beside the bolt.
- Nothing predicts first-layer adhesion, warping, curl on overhangs, or a nozzle catching a
  part. Nothing knows that two parts on one bed affect each other.

## The numbers underneath

- **Friction coefficients and fit errors are estimated ranges.** None is measured on the
  owner's printers and filaments; the coupons to measure them are proposed, not printed.
- **One strength and one modulus per material**: not per printer, filament brand, colour,
  print orientation or moisture.
- **Printed fits are carried from model to model by hand** (a table in a README, a note), not
  by a table the commands read.

## The other commands, in a line each

These state their own limits on their pages; none came up on the quick lock.

| Command | Leaves out |
|---|---|
| `thermal` | infill and layer lines, radiation, contact between parts, moving air, properties that change with temperature |
| `gears` | printed size error, tooth and shaft deflection, dynamic loads; static and rigid |
| `float` | waves and motion; no verdict, and exit 0 even when the part sinks |
| `flight` | inviscid and linear; thickness and fuselage lift; airfoil coefficients are assumptions |
| `mass` | solid density only unless components are listed by hand |

## What would have changed the quick lock study

In the order it would have helped:

1. **Contact between two named faces in `stress`**, even frictionless and even for one pair.
   The locked sleeve would have been one run instead of a stand-in and a beam sum.
2. **Loads on a patch, a line or a cylinder.** The cam's two lines and the barrel in its bores
   could have been loaded where they bear.
3. **A report in print orientation**, or a stated layer axis, so the across-layer figure means
   something for a part drawn one way and printed another.
4. **A named-face gap in `motion`**, and a way to mark an intended squeeze with its depth, so
   an over-centre cam reads as a result and not a failure.
5. **Effort from a stiffness.** Given the ear's stiffness from `stress`, `motion` could turn
   the cam's travel into a screw force and a lever torque. Today that is arithmetic between
   two reports.
6. **Studies that name a part of a one-source model** (`lock.coscad:sleeve`) with their own
   support and load lines, as `.analysis` files already do for motion.

## Where the fixes are already proposed

- Contact, preload from interference, friction and stick, surface texture from orientation:
  [JOINT-AND-FRICTION-ANALYSIS](2026-12-30-JOINT-AND-FRICTION-ANALYSIS.md).
- A ratio joint in `motion`, a tolerance check on fits, preload and friction:
  [ANALYSIS-AND-DESIGN-SUGGESTIONS](2026-12-29-ANALYSIS-AND-DESIGN-SUGGESTIONS.md).
- What is built of those (fit bands, friction from declared loads, binding, play) and its
  limits: [MECHANICAL-STUDIES](MECHANICAL-STUDIES.md).
- Mesh, solver and material steps for `stress`:
  [FEA-ENHANCEMENT-PROPOSAL](2026-11-12-FEA-ENHANCEMENT-PROPOSAL.md) and
  [ASSEMBLY-FEA-STEPS](2026-11-30-ASSEMBLY-FEA-STEPS.md).

Items 2, 3, 4 and 6 of the list above are not in any of those pages.

## How this was checked

The command limits are taken from each command's page and from the messages the commands gave
on 2 and 3 January 2027 (the cell budget, the ambiguous face plane, supports before the first
`case`). The quick lock numbers are in `models/rail-quick-lock/README.md`. The assembly
study's limits are from its pages, not from a run made for this report.

## Mechanical analysis roadmap

The observations above describe the original study. The first step below is now
available in [mechanical studies](MECHANICAL-STUDIES.md#m7-preload-from-interference).
Keep the quick lock as a regression throughout, alongside seal and fastener cases
as those measurements become available.

| Order | Capability | Quick lock acceptance check |
|---|---|---|
| 1 | M7, preload from prescribed interference and elastic compliance | Separate take-up from loaded travel, compute force and feed a named preload into friction. |
| 2 | Named contact surfaces and distributed loads | Load both cheek strips, the barrel and the sleeve bearing patches. Check reactions under mesh refinement. |
| 3 | Pose-dependent preload and friction | Follow the moving contact. Derive rail reactions and the onset of slip independently of screw tension. |
| 4 | Cam torque and over-centre stability | Combine elastic work and directional friction. Report closing and release forces, energy barrier and whether a stop is needed. |
| 5 | Tolerance sweeps | Find the screw settings that allow sliding when open and sufficient grip when locked within stress limits. |
| 6 | Unilateral finite-element contact | Allow separation, solve compression-only reactions and compare them with the reduced model and measurements. |
| 7 | Print-oriented stiffness and strength | Rotate material axes with the actual print orientation and check the sleeve hinge and lever fork. |
| 8 | Creep and wear | Measure retained load after dwell and cycling for each material, temperature and print setup. |

The first step uses prescribed travel and stiffness from earlier stress runs or
measurements. The remaining steps are proposed. A predicted screw force alone
cannot establish the rail's holding capacity.
