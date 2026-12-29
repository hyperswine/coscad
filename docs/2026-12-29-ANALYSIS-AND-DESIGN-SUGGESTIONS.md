# Suggestions: analysis and design features the recent models wanted

Suggestions for coscad at 2.1.1.0 (unreleased), 29 December 2026. Nothing here is built and
nothing is decided. The list comes from writing four models in two days and noting each thing
that had to be done by hand: the [Pascal press](../models/pascal-press/README.md), the T-slot
rail splice (`models/rail-2020-200`), the [Galilean telescope](../models/galilean-telescope/README.md)
and the [compound microscope](../models/compound-microscope/README.md). Where a gap is already
written down on another page, this page points there and adds only the new evidence.

## What exists and was not used

`coscad motion` already samples a mechanism through its travel and reports collisions, limits
and the smallest gap ([MOTION-COMMAND](2026-12-26-MOTION-COMMAND.md)). The telescope's and the
microscope's focusers were not checked with it. They were checked by editing one number
(`s_now`) and intersecting parts at each position. The reasons are worth more than the fact:

- These models draw every part with coordinates and declare no frames, so there was nothing for
  a `slide` or a `hinge` to name. [MODEL-AUTHORING](2026-12-27-MODEL-AUTHORING.md) describes the
  same style in the models before them.
- A rack and pinion is a hinge and a slide tied by a ratio. `motion` has no such tie, so the
  pinion's teeth would collide with the rack's at every sample but the first.

So the first suggestion is small: a ratio joint (rack and pinion, gear pair, screw) in `motion`,
and a way to name a slide by a world axis for parts that carry no frames.

## Analysis

### A tolerance check on fits

Every fit in the four models was probed twice by hand: the nominal pose (expect no overlap),
then one part shifted by the tolerance (expect an overlap). The microscope needed eighteen such
probes. A command that offsets every part's surface outwards by a stated print error and runs
`check` again would answer the same question for all pairs at once: which fits still clear at
0.1 mm, and which close. The inward offset answers the opposite question, which press fits go
loose.

Evidence it would have helped: the telescope's pads were first drawn with 0.1 mm of clearance at
30 degrees, which would have closed the gear mesh once the tube seated. That was found by
reasoning about one number, not by a check.

### Contact, preload and friction

`coscad stress` is linear and has no contact. The questions that decided these designs were all
contact questions:

- How hard does the spring finger push on the tube when its bump stands 0.5 or 0.9 mm into the
  bore? (Hand beam formula: 1.4 N and 2.5 N.)
- Does the friction from that push hold the microscope's tube against its own weight? (Hand
  estimate: a margin under 2.)
- How hard does a TPU ring squeeze in a bore, and what drag does that give? The press was
  printed with a 0.25 mm squeeze and its plungers would not return. Only the print showed it.

A first stage need not be general contact. A prescribed interference between two named faces,
solved as a displacement load on each part with the stated materials, gives the normal force.
A stated friction coefficient then gives the drag. That covers snap fingers, press fits and
seals.

PETG and TPU relax under a steady load. A relaxation factor per material and duration, stated
as an assumption in the report, would stop a preload figure being read as permanent.

### Printed mass

`coscad mass` assumes a solid part. The microscope's holding margin needs the tube's weight as
printed, with walls and infill. That figure came from the slicer (61 g) and was typed into the
arithmetic. An option that takes wall count, wall width and infill fraction would keep the
estimate inside coscad.

### Where the overhangs are

`analyze printcheck` reports a total area of overhang flatter than 45 degrees. For the
telescope's barrel that was 286 mm², and the cause was guessed (thread flanks, bore roofs). A
list of the largest patches, each with a position and an area, would turn the guess into a
reading. The body-by-body flags the command already prints are the model for it.

### A paraxial ray trace

For lens models. The telescope and the microscope place their lenses by hand arithmetic with
thin-lens formulas and principal planes. A small command that takes surfaces along an axis
(radius, thickness, index) and apertures would report where the image falls, the magnification,
which aperture limits the beam and which limits the field, and whether a tube wall clips a ray.
It is narrow, and the two models are its check cases.

### Seals and flow

Already proposed in [SIMULATION-PROPOSAL](2026-12-26-SIMULATION-PROPOSAL.md) (the flow network
and the leakage model). The press adds one case: two bores joined by a channel, where the
interesting output is the force ratio less the seal drag.

## Design language

### Sharing between files

Recorded in [MODEL-AUTHORING](2026-12-27-MODEL-AUTHORING.md) ("A file cannot import another").
New evidence: the focuser's pinion and rack are two lines of computed points, about 3 kB, now
pasted into six files (each model's source and its two gear-study files). The rack, the shaft
and the pin are the same parts in the telescope and the microscope and are written twice.

### A built-in involute gear and rack

The tooth points were computed outside coscad. `analyze gears` then checked them. A gear and a
rack as built-in 2D profiles, with module, teeth, pressure angle, profile shift, tip relief and
backlash as arguments, would put the generator beside its checker. The stdlib's threads are the
precedent.

### Parts by name in an `.assemble`

Recorded in MODEL-AUTHORING ("Plans name part files that are not in the folder"). The spelling
suggested here is `sleeve ← microscope.coscad:sleeve_in`, which would remove the generated
one-line part files and the table in `scripts/manual-parts.sol` for models that need no frames.

### Pose parameters

One model evaluated at several values of a named number, without editing the source:
`coscad check F.assemble --set s_now=0.06`. It is what the hand probes did with `sed`. With a
ratio joint in `motion` most uses go away; the rest are design sweeps (the same part at three
wall thicknesses into `stress`).

### Thread mates

A male and a female thread line up only when both are left unrotated, or rotated together, and
the height matches the pitch's phase. The telescope's ring and cap each overlapped their thread
until that was found, and the ring carries a hand-set `rotz 300`. A `joint screw` that solved
the phase, or thread words that took a phase argument stated in turns, would remove the trap.

### Shapes as arguments

A `shape` takes numbers only. The splice bar needed its unions written out where one shape
applied to four positions would have done.

## Build planner

- **Subassemblies.** The planner moves one part at a time, so the rack is drawn as part of its
  tube in both plans. [SUBASSEMBLY-PATTERNS-INTENT](2026-12-25-SUBASSEMBLY-PATTERNS-INTENT.md)
  covers repeated patterns; this is the plainer case of two parts joined first and moved as one.
- **A screw joint over a dropped part.** In the telescope, the ring stated as `joint screw` from
  above, over the lens, was reported as the ring and the lens each blocking the other, with or
  without the thread's ridges. Stated as `joint drop` it planned. Not looked into; it may be a
  defect.
- **A base that cannot stand.** The microscope's plan failed with "would tip" until the long
  tube was made the base. The message was right. A hint naming a part that would stand would
  have saved a round.

## Order suggested

By hand work removed for its size:

1. Parts by name in an `.assemble`.
2. A ratio joint in `motion`, and slides without frames.
3. The tolerance check on fits.
4. Prescribed-interference preload with friction.
5. The rest as models ask for them.
