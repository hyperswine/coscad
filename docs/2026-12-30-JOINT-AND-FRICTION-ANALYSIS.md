# Proposal: joints, moving parts and friction on printed surfaces

A proposal for coscad at 2.1.1.0 (unreleased), 30 December 2026. M2 now covers [declared fit bands](MECHANICAL-STUDIES.md). Friction from declared loads, binding and play through a chain are built on estimated ranges (same page). Contact, preload, surface texture from orientation and wear remain proposed. It extends two sections of
[ANALYSIS-AND-DESIGN-SUGGESTIONS](2026-12-29-ANALYSIS-AND-DESIGN-SUGGESTIONS.md), "A tolerance
check on fits" and "Contact, preload and friction", with what is particular to printed parts:
layer ridges, seams, the first layers and supports.

## What the commands leave out today

- `coscad motion` reports the effort at each pose from the stated `resist` forces only. Its page
  says: "The analysis omits friction, backlash, compliance, inertia and impact."
- `coscad stress` is linear and has no contact between parts. An assembly study bonds faces or
  joins them with stated springs.
- `coscad check` tests the geometry as drawn. A fit that clears by 0.1 mm passes whether or not
  the printer holds 0.1 mm.

So no command can say that a sliding part will stick. The
[Pascal press](../models/pascal-press/README.md) was printed with a 0.25 mm squeeze on its TPU
rings and its plungers went down and stayed down. The telescope's first retaining pin was smooth
and loose enough to fall out. Both were found on the bench.

## Proposals

They are in the order suggested for building them. Each says what it needs from the others.

### 1. Surface texture from print orientation

An `.assemble` already states the face each part prints on (`▽bot`), and `next` picks one for
the parts that leave it out. Use the final selected pose and layer height to estimate ideal layer geometry.

- **Ridge height.** A face at angle θ to the bed is a staircase. Its steps are about one layer
  high measured along the build direction, so the ridge height normal to the face is about
  `layer × |cos θ|`: none on a vertical wall beyond the bead's own bulge, most on a shallow
  slope. Top and bottom faces carry the fill pattern instead.
- **Lay.** The ridges run along the intersection of the face with the layer plane. This is the
  direction that matters for sliding.
- **Marked zones.** The first layers (elephant's foot), faces that needed support, and the seam
  line require future toolpath mapping. The current G-code reader lacks face-level attribution.

The result is a per-face record, not a new mesh: nothing is displaced. A report and a colouring
of the picture ("this face is printed at 30 degrees, ridges 0.17 mm, running along x") would
already be useful when choosing an orientation.

### 2. Friction in `motion`

Each joint gets a friction coefficient, either stated on the joint or looked up from a table by
material pair and by how the slide direction meets the lay of the two faces: along the ridges,
across them, or on a smooth face. With a normal force (stated, from gravity, or from proposal 5),
the effort at each pose gains a friction term, reported apart from the `resist` term so the two
can be told from each other.

The report should name the cause in words, since that is what changes a design: "the carriage
slides across the layers of both parts".

Needs proposal 1 for the lay, and measured coefficients (see "Numbers" below).

### 3. Stick, jam and self-locking checks

The motion solver projects applied loads through virtual work. It does
not solve contact reactions. Use declared normal loads first. Static friction
is bounded by μs N. Sliding friction opposes relative motion. A torque needs
an effective radius, and effort at the driver needs the signed joint ratio.

- **Return.** Compare available restoring effort and opposing breakaway
  effort over their ranges. Require an explicit source of restoring force.
- **Jam.** Require guide contacts, clearance, guide span and load line.
  An ideal prismatic joint alone cannot establish binding.
- **Back-drive.** Require geometry and a stated thread/contact model.
  Distinguish a requirement to hold from a requirement to return.

PASS requires the entire range to satisfy the requirement. FAIL requires
the whole range to violate it. Otherwise report INDETERMINATE. Reserve a
physical failure verdict for explicit requirements. The printed press sticking
with two rings at 0.25 mm squeeze is qualitative evidence only.

### 4. Fits as bands

M2 takes a total pair error. To derive it from measured features, test the following
hypotheses separately for each printer and material combination.

- holes and bores print small, outer faces print near size;
- the first layers spread (elephant's foot), by more on a hot bed;
- faces over supports print rough and low.

`check` would then report each joint at its loose and tight ends, and say which joints change
from clear to touching or from pressed to loose. The table would hold the figures already proved
on this printer set, which today live in READMEs.

Detecting a loose telescope pin needs a retention threshold and measured error bounds.

### 5. Preload from interference

[M7](MECHANICAL-STUDIES.md#m7-preload-from-interference) now implements
prescribed travel with supplied stiffness. Named faces and automatic
stiffness extraction from a stress solve remain proposed.

For a rigid counterface, a prescribed interference between two named faces, solved as a
displacement load on the flexing part with the existing solver, gives the normal force of a snap
finger, crush rib, spring bump or seal. That force is the input proposal 2 needs. A relaxation
factor per material and duration, stated in the report as an assumption, keeps a PETG or TPU
preload from being read as permanent.

For two compliant linear members use F = δ / (1/k₁ + 1/k₂). Applying
the full interference to each would double count displacement. Validate
large TPU deformation experimentally before trusting a linear estimate.

### 6. Layer-direction strength at joints

`stress` already reports across-layer tension for a part. A joint study should report it at the
root of each joint feature (a snap arm, a pin, a hinge knuckle, a thread) with its own safety
factor, because those roots are where printed joints break and they are often printed with the
layers across the load. Proposal 1 supplies the layer direction for a part that is not printed
on its z axis.

### 7. Play through a chain

`gears` reports backlash for one mesh. The same idea for a mechanism: each joint's clearance
band (proposal 4) becomes lost motion and tilt at that joint, and `motion` carries them through
the velocity ratios it already computes to give the play at the output. For the telescope this
is the question "how far does the image move when the thumbwheel reverses".

### 8. Wear-in

Ridges flatten in use, which loosens a sliding fit and lowers its friction. A run-in allowance
per sliding face, taken from the ridge height of proposal 1, lets a fit be judged twice: as
printed and after running in. It is an allowance, not a wear model.

## Numbers

Proposals 2, 4 and 8 need figures that have to be measured on the printers, not assumed:

- **Friction.** A sled on a tilting ramp, for each material pair, printed three ways: ridges
  along the slide, ridges across it, and smooth face on smooth face. The angle at which the sled
  starts gives static friction; the angle at which it keeps moving after a tap gives kinetic.
- **Fit error.** A coupon of pins and bores in steps of 0.05 mm, printed flat and standing,
  which several models have already done one at a time.

A command in the manner of `coscad calibrate`, which fits plan timings to measured builds, could
fit the friction and fit-error tables to the measured coupons and write them where `motion` and
`check` read them.

Until a table is measured, a stated coefficient on the joint is the honest input, and a report
that used one should say so.

## Limits to state in the reports

- Friction on printed plastic varies with load, speed, temperature and humidity. A table gives a
  band, and verdicts should be given at both ends of it.
- The texture of proposal 1 is geometric. It does not know about stringing, blobs, warping or a
  worn nozzle.
- Proposal 5 is not general contact: the contacting faces are named by the author, and nothing
  finds a contact that was not expected.

## Order and evidence

Start with M2 fit bands, then M5 printed coupons, M6 supplied-load friction,
M7 preload and finally M9 binding, play and wear. Record printer, material
pair, temperature, build pose, layer settings, lubrication and load. Measure
breakaway and steady sliding separately. Continued motion after a tap alone
does not establish kinetic friction. Use constant speed or measure acceleration.

Project layer geometry in the actual build pose and transform the lay back
into part coordinates. A stair-step projection is a geometric estimate only.
Seams and support scars remain unknown without face-to-toolpath mapping.
