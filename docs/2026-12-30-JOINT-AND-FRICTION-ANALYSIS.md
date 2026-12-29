# Proposal: joints, moving parts and friction on printed surfaces

A proposal for coscad at 2.1.1.0 (unreleased), 30 December 2026. Nothing here is built and
nothing is decided. It extends two sections of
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
the parts that leave it out. With the layer height, that is enough to describe every face of a
part as it will be printed:

- **Ridge height.** A face at angle θ to the bed is a staircase. Its steps are about one layer
  high measured along the build direction, so the ridge height normal to the face is about
  `layer × |cos θ|`: none on a vertical wall beyond the bead's own bulge, most on a shallow
  slope. Top and bottom faces carry the fill pattern instead.
- **Lay.** The ridges run along the intersection of the face with the layer plane. This is the
  direction that matters for sliding.
- **Marked zones.** The first layers (elephant's foot), faces that needed support, and the seam
  line when the slicer's choice is known from the G-code that `printcheck --gcode` already reads.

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

Once friction and normal force are known, three questions have yes or no answers that `motion`
can give at every pose:

- **Return.** Does a spring, or the part's own weight, overcome static friction? This is the
  press's failure and the microscope tube's design question.
- **Jam.** A slide pushed off its axis tilts and binds when the guide is short for its
  clearance. The condition depends on the guide length, the offset of the push and the friction
  coefficient, all of which the model has.
- **Back-drive.** Does a screw, wedge or worm hold its load when released? For a screw this is
  the lead angle against the friction angle.

Each would be a verdict with exit 2, like the collision and limit verdicts now.

### 4. Fits as bands

The earlier page proposes offsetting every surface by a stated print error and running `check`
again. Printed parts do not err evenly, so the offset should be a small table per printer and
material, not one number:

- holes and bores print small, outer faces print near size;
- the first layers spread (elephant's foot), by more on a hot bed;
- faces over supports print rough and low.

`check` would then report each joint at its loose and tight ends, and say which joints change
from clear to touching or from pressed to loose. The table would hold the figures already proved
on this printer set, which today live in READMEs.

Independent of the other proposals. It would have caught the telescope's pin.

### 5. Preload from interference

As in the earlier page: a prescribed interference between two named faces, solved as a
displacement load on the flexing part with the existing solver, gives the normal force of a snap
finger, crush rib, spring bump or seal. That force is the input proposal 2 needs. A relaxation
factor per material and duration, stated in the report as an assumption, keeps a PETG or TPU
preload from being read as permanent.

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

## Order suggested

1. Proposal 1, the texture record. It is cheap, and proposals 2, 6 and 8 read it.
2. Proposal 4, fit bands. It is independent and answers the most common question.
3. Proposals 5 and 2, then 3: preload, friction, and the verdicts that use them.
4. The coupons and the fitting command, once 2 and 4 have somewhere to put the numbers.
5. Proposals 6, 7 and 8.
