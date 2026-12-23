# Support pockets in automatic print orientation

23 December 2026. This extends [issue #53](https://github.com/hyperswine/coscad/issues/53)
from warning about a placed rail to choosing a face for it. The geometry
is available before slicing. A pocket might print without support, and
a plug might break up or slide out, so this is a cost in the face ranking.
It does not veto a face, override a declared orientation or add a strict
printability warning.

## Reading a manufacturing manifest

Each selected variant in `coscad.next/1` adds two fields.

| Field | Meaning |
|---|---|
| `support_pocket_mm2` | Sum of the surface areas of the flagged roof patches in the selected orientation, rounded to 0.001 mm² |
| `support_pocket_penalty` | Positive amount subtracted from the face score, or zero if no pocket was found |

The penalty is twice the unrounded roof area divided by the total mesh
surface area. The factor of two is a heuristic. The existing `fff_score`
already includes the deduction and is rounded to three decimals. A reader
can add the penalty back to estimate the score before the deduction.
Older manifests omit both fields. Treat missing values as unknown.

A 20 × 40 × 10 mm test piece has a through T-slot with a 6 mm mouth,
an 11 mm roof and a straight 6 mm recess on the opposite face. Both faces
start at the same score. With the T-slot down, the planner deducts
2 × 440 / 3704 ≈ 0.238. With the straight recess down, it deducts zero.
Automatic placement chooses the latter. Declaring `▽bot` keeps the T-slot
down and records the deduction.

## Geometry and cost

The detector considers connected downward faces within 45 degrees of
horizontal whose triangle centroids are more than 0.8 mm above the bed.
It checks up to 64 of the largest roof patches per body in `printcheck`
and per variant in `next`. The minimum area is 4 mm². A roof can span
several inclinations. Count its area once even if several probes find it.

Take up to eight large triangles on each roof. Try the centroids and
then points just inside the high edges. Prefer a measured bed opening
over an inferred closed floor. The latter can be a lip beside the mouth.
Intersect shared edges in the same direction on both faces to avoid
rounding gaps. A horizontal sample needs walls on both sides and an
even number of crossings on each side, so the sample lies in air.
The [original section and exit tests](2026-12-22-SUPPORT-REMOVAL-INTENT.md)
still govern minimum width, throat loss and straight removal directions.

A shared bounding volume tree excludes triangles away from a section
plane. For automatic placement, the unpenalised score is an upper bound.
Skip the section search when that bound cannot beat the incumbent by
more than 0.000001. Preserve face order so equivalent scores keep the
first face. Declared faces still get a complete score.

A zero penalty cannot establish removability. The finite samples can
miss a thin lip, an offset opening or a curved passage. Inspect
`coscad analyze printcheck` on the placed mesh for individual locations
and candidate exits, and check the actual sliced supports.

## End-to-end benchmark

Local Mac mini M4, GHC 9.8.2, `-O1`, 23 December 2026.
[All 54 measurements](evidence/2026-12-23-pocket-orientation.csv) include
process startup, meshing, orientation, packing and writing the output.
Each row below gives the median of six wall times for each implementation.
The comparison rotates the order and then reverses it, covering all six
permutations per size. All three variants used the same compiled
dependencies. Only the orientation and pocket implementations differed.

| Spheres | Before, a38ef67 | Reviewed, 0fd7e3d | Updated | Time saved vs reviewed |
|---:|---:|---:|---:|---:|
| 4 | 458 ms | 492 ms | 463 ms | 6.0% |
| 12 | 1,526 ms | 1,879 ms | 1,571 ms | 16.4% |
| 24 | 4,286 ms | 5,294 ms | 4,050 ms | 23.5% |

Every run selected `bot`. At each size the reported score agreed across
all runs. The updated medians recovered 87% of the extra time on both
smaller cases. At 24 spheres the updated median was lower than the
original median, but the timings varied with machine load. Comparing
updated and original within each round gives a median ratio of 1.008
for the largest case. Treat this as recovery to roughly the original
speed. These sphere rows exercise pruning and do not predict the cost
of many enclosed cavities.

To reproduce the workload, save the following as `probe.coscad`, varying
the count between 4, 12 and 24.

```coscad
main = repeat i 24 (● 2 |> x (i * 4.4))
```

Use this `probe.assemble` with `processNext silent defaultNextOptions`
in a fresh process for each run. The equivalent CLI is
`coscad next probe.assemble`. Use the same build settings for each
revision and compare `down` and `fff_score` in the manifest.

```text
rail ← probe.coscad ×1
fixed rail 0 0 0 0 0 0
```
