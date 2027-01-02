# Mechanical studies (M1–M4, M6, M7, binding and play)

Run from the project root with a current build. Each study uses selected
components of the original model. Paths are relative to the file naming them.

```sh
cabal run coscad -- run models/compound-microscope/travel.analysis --view -o /tmp/focus.json
cabal run coscad -- run models/piston-vacuum-pump/travel.analysis --view -o /tmp/pump.json
cabal run coscad -- run models/pascal-press/travel.analysis --view -o /tmp/press.json
```

Open the adjacent HTML file to play the sweep. Use JSON for the numerical
results. No printer, slicer or physical test is involved.

## M1. Reuse evaluated shapes and numbers

In a static assembly, select an evaluated solid by its top-level name.
Omit the suffix for the usual main shape. The source still needs a valid
main. All its local helpers and parameters are evaluated in its own scope.
An unevaluated function, number or 2D profile cannot serve as a part.

```
rack ← microscope.coscad:rack_in
shaft ← microscope.coscad:shaft_in
fixed rack
fixed shaft
```

Within a study or mechanism, a numeric token can reference a top-level
number from a direct part, e.g. `shaft.pitch_r`. This shares model values
without adding global imports or arbitrary expressions. Use separate
whitespace-delimited tokens, one directive per line and paths without spaces.

## M2. Declare what constitutes a fit

A standalone file such as `skirt.analysis` next to the pump assembly can say

```
model travel.assemble
fit piston barrel sliding radial piston.slide 0.10 0.15 0.45
```

A fit line names two parts, intent, dimensional basis, nominal dimension,
total symmetric pair error and acceptable minimum and maximum, all in mm.
Use positive clearance for `sliding` and positive interference for
`retention` or `compression`. Choose `radial`, `diametral` or `linear`
and use the same basis throughout the row. For concentric cylinders the
diametral difference is twice the radial gap. Combine independent worst-case
size allowances before supplying the pair error. Model eccentricity separately.

Here 0.30 ± 0.10 lies inside [0.15, 0.45]. PASS means full containment,
FAIL means disjoint intervals and INDETERMINATE means partial overlap.
Only PASS satisfies the requirement. Exit 2 flags an unmet or uncertain
requirement, collision or limit violation. Invalid inputs and unresolved
numerical failures exit 1. A standalone fit study writes `coscad.fits/1`.
Fit lines may also accompany a sweep. They check declared dimensions once.
They do not infer feature dimensions, seal forces or tolerances from meshes.

The meshes are measured all the same, and the report gives each fit the
smallest gap and largest overlap of its two parts (`measured_gap_mm`,
`measured_overlap_mm3`): in the static pose for a fit study, over every sample
for a sweep. They cannot confirm a fit, because nothing says which faces it is
between, but they can contradict one. Status `CONTRADICTED`, exit 2, when

- a `sliding` fit's parts overlap;
- a `sliding` fit's parts are never as close as the declared clearance (half
  of it on a `diametral` row), so that clearance is not between these parts;
- a `retention` or `compression` fit's parts do not touch.

A clearance declared larger than the real one is not caught, since another
feature of the same two parts may be the closer one. Compare the measured gap
with the declared one by eye when the fit is the closest feature.

A part taken by name is written to the `next` and `design` manifests as its
file under `source` and its name under `shape`.

## M3. Separate model, mechanism and drive

Keep the assembly static. In a sibling `.kinematics` file start with
`model travel.assemble`. A framed hinge or slide replaces a mate with the
same ordered parts and frames. A hinge preserves gap and a slide preserves
roll. For closed loops, `initial=` seeds passive joints independently of
the static assembly and the driven start value. Use `allow-contact A B`
only for expected initial overlap. Growth remains checked.

The `.analysis` file names that mechanism and supplies exactly one drive
and optional world-space resist forces. The header can also use `model`
with a .kinematics path. Inline `coscad motion` remains supported. The
motion regression compares all 73 pump samples in both forms.

```
mechanism travel.kinematics
drive focus -90 89 steps=36
fit rack shaft sliding linear rack.mesh_gap 0.05 0.08 0.22
```

## M4. Couple coordinates

The microscope's mechanism uses two fixed placements as zero poses.

```
model travel.assemble
world-hinge focus shaft 1 0 0 0 shaft.y_p shaft.z_p
world-slide travel rack 0 0 -1 min=-7.6 max=7.5
couple focus travel shaft.pitch_r 0
```

Give an axis vector in world coordinates, then for hinges a world pivot
in mm. Axes are normalized. Positive angles use the right-hand rule.
Each world joint replaces one fixed placement. A part can have only one
such joint. Use framed joints for articulated chains.

`couple input output ratio phase` adds a closure equation. The signed ratio
uses radians for rotations and mm for translations. Phase is an output
offset expressed in degrees or mm, like drive endpoints and joint limits.
The output equals ratio times input plus phase after unit conversion.
A rack uses signed pitch radius, a screw uses signed lead divided by 2π
and external gears use the negative input/output tooth count ratio.
The solver differentiates these constraints for velocities and effort.
A single drive must determine the remaining coordinates.

## M6. Friction from declared loads

A study says how hard two faces press together, and the compiler multiplies
that by a friction coefficient. It does not work out the load: contact is not
solved. These lines go in the `.analysis` file of a sweep.

```text
mechanism travel.kinematics
drive input 0 40 steps=10
friction input petg-tpu any normal=4
friction output petg-tpu any normal=8
available 12
return output 6
```

`friction JOINT PAIR LAY normal=N [radius=MM]` puts a drag on a joint. `PAIR`
is two materials in either order. `LAY` is how the rubbing runs against the
layer lines of the rougher face: `along`, `across` or `any`. A slide's drag is
the coefficient times the load, in newtons. A hinge needs `radius=`, where the
load bears, and its drag is a torque.

The drag of every joint is carried to the drive through the joint ratios of
each sampled pose, and added to the effort the `resist` loads already ask for.
A load that helps the motion is credited; drag never is. The report gives
`drive_effort` as two ranges, `sliding` and `breakaway`, in N for a slide
drive and N m for a hinge.

- `available EFFORT` is what the drive can supply. It is compared with the
  largest demand over the sweep. At each end of the range, use the higher
  of the sliding and breakaway peaks.
- `return JOINT FORCE` is a spring or weight at a joint that must bring the
  mechanism back. It is compared with the static friction of the whole chain
  as that joint feels it. Declared loads are left out of this one.

### Ranges and their source

Every coefficient is a range, so every answer is a range and every check has
three outcomes, as fits have:

| status | meaning |
|---|---|
| `PASS` | holds at both ends of the range |
| `FAIL` | holds at neither |
| `INDETERMINATE` | the range straddles the limit; a narrower range would settle it |

Anything but `PASS` exits 2. The built-in ranges are estimates: published
figures for moulded and printed plastics, widened. None was measured on a
printer here, and each row of the report says so under `basis`.

| pair | lay | static | sliding |
|---|---|---|---|
| pla-pla, petg-pla | along | 0.20 to 0.45 | 0.15 to 0.40 |
| pla-pla, petg-pla | across | 0.30 to 0.65 | 0.25 to 0.55 |
| petg-petg | along | 0.25 to 0.50 | 0.20 to 0.40 |
| petg-petg | across | 0.35 to 0.70 | 0.25 to 0.60 |
| pla-steel, petg-steel | along | 0.20 to 0.40 | 0.15 to 0.35 |
| pla-steel, petg-steel | across | 0.25 to 0.50 | 0.20 to 0.45 |
| pla-tpu, petg-tpu, steel-tpu | any | 0.60 to 1.50 | 0.50 to 1.20 |

Measurements replace them without changing the study. Name a file with
`friction-table FILE.json`; its rows are `measured` and win over an estimate
for the same pair and lay. A measured `any` row also answers a direction that
has only an estimate. When `any` combines directions, each direction
uses its measured row if available and its estimate otherwise, and measured
directions answer `any` before an estimated `any` row does.

```json
{"schema": "coscad.friction/1", "entries": [
  {"pair": "petg-petg", "lay": "across", "static": [0.42, 0.48], "kinetic": [0.35, 0.40],
   "source": "coupon, X2D, 0.2 mm layers"}]}
```

## Binding and play

These two need no motion, and may sit beside fits in a static study.

`guide NAME PAIR LAY length=MM arm=MM [gap=MM]` asks whether a slide binds
when pushed off its axis. Pushed at a distance `arm` from the axis, the slide
tilts until two opposite edges of a guide `length` long bear, and it stays
stuck whatever the push once `arm` reaches `length / (2 mu)`. With `gap=`,
the diametral clearance, the report adds the tilt in degrees.

`play NAME limit=MM PART PART ...` adds up the lost motion through a chain of
parts. Each neighbouring pair must have exactly one `fit`, in either order.
Multiple fits for the same pair make the chain ambiguous. A sliding fit gives its
clearance band, doubled when the fit is `radial`; other fits give none. The
report has the worst case as a range and the root sum of squares of the upper
ends.

## M7. Preload from interference

Use named preloads in a static or motion study. Lengths are mm, stiffnesses
N/mm and forces N. For example, these are two independent loads.

~~~
preload seal interference=0.3 stiffness=100 mate=200 retained=0.5
preload clamp closure=1.452 takeup=0.941 free=25 stiffness=306
~~~

Positive interference compresses the spring. Zero or negative displacement
gives zero force. The counterface defaults to rigid. `mate=` is a compliant
member in the actuator's load path: the same force acts on both members and
their displacements add. In this one-stage form that is the counterface. The seal
gives 0.3 / (1/100 + 1/200) = 20 N. The optional retained fraction (0 to 1,
default 1) scales this to 10 N. Choose it from a dwell test.

For two stages, the first member moves through `takeup` at stiffness `free`
before engaging the support. Use zero free stiffness for a gap. At engagement
the load is `free * takeup`. Here `mate=` is loaded from the start, so it must
be a member the actuator pulls through, such as a clamp screw, and not the
support met at seating; fold a soft support into `stiffness`. A flexible mate
adds the engagement load divided by its stiffness to the required actuator travel. Apply the loaded stiffness in
series with the mate to the remaining travel. Force is continuous at seating.

Each JSON `preloads` row records the inputs, seating threshold, contributions
`takeup_n` and `additional_n`, their sum `initial_n`, the retained
`force_n` at the actuator and `contact_n`, the retained part after seating. A null mate stiffness means rigid. A preload alone reports a
prediction. `friction rise pla-pla along preload=seal` takes `contact_n` as
the normal load: the take-up load only bends the member and presses on
nothing, so a preload that has not seated gives no drag. For a one-stage
preload the two forces are equal. Supply exactly one of `normal=N`
and `preload=NAME`. Preload names must be unique.

## Limits of preload, friction, binding and play

- Supply stiffness from a stress case or measurement. Force is constant
  throughout a sweep. The model does not infer pressure or contact from
  mesh overlap. Relaxation is a supplied fraction, independent of time.
- Friction is Coulomb only: no dependence on speed, pressure, temperature,
  wear or lubricant. The TPU range is wide for that reason.
- `guide` assumes edge contact at both ends of the guide and a rigid slide.
- `play` adds clearances along one line. It does not turn a clearance into an
  angle or carry it through a gear ratio.
- No shipped model has friction lines yet (the rail quick lock has preload
  lines only). The Pascal press is the case they were made for, but the squeeze of its TPU rings is not a known load.

## Trial results

| Selected components | Samples | Observed result |
|---|---:|---|
| Microscope rack and shaft | 37 | −7.540 to +7.456 mm relative to mid travel, minimum tooth gap 0.0983 mm |
| Pump piston and barrel | 11 | 10 mm stroke, minimum mesh gap 0.2994 mm |
| Press body and both plungers | 11 | 40 mm input produces 10 mm opposite travel, zero gap at the end stops with no detected overlap |

All four dimensional bands passed under the example assumptions. The rack
offset is a design parameter, distinct from the measured tooth gap.
The press uses an imposed ideal volume ratio. These studies omit seals,
leaks, friction, compliance and external loads. Zero reported effort follows
from the absence of loads. Discrete samples cannot exclude collisions
between poses. The microscope study covers the gear pair only, and the
pump study excludes the crank and valves.
