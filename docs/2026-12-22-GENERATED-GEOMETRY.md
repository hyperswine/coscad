# Replaying generated geometry tests

[Issue #63](https://github.com/hyperswine/coscad/issues/63). The default test runs 64 valid/invalid pairs. To reproduce a longer run or compare a previous executable:

```sh
cabal build test:generated-geometry
runner="$(cabal list-bin test:generated-geometry)"
"$runner" 4096 20261222
"$runner" 128 20261222 /path/to/previous/coscad
```

The generator uses a fixed-width seed. To replay a failure use count 1 and the
printed case seed. The reducer removes transforms and simplifies dimensions
while retaining the failing property. Save the original and reduced programs
when filing a regression. The optional executable must support the same input
language and STL export command.

Eight families cover boxes, unions, intersections, differences, through holes,
extrusions, arrays and lofts with rotations, translations and scaling. Expected
extrema come from transformed corners and volumes from the defining dimensions.
The tester separately checks triangle edge pairing, signed volume and bounds,
compares word and glyph variants and rejects a malformed or ill-typed mutation.
This samples specific geometries. It cannot prove arbitrary meshes free of
self-intersection. The baseline comparison covers the valid word version.

On 22 December 2026 the local build passed 4,096 pairs and the first 128
also agreed with the 2.0.0.0 executable using the seed above.

## Replaying across releases from 23 December 2026

Select the corpus explicitly when comparing revisions. An unchanged seed
can choose a different program when the number of families changes.

```sh
runner="$(cabal list-bin test:generated-geometry)"
"$runner" --corpus v1 128 20261222 /path/to/coscad-2.0.0.0
"$runner" --corpus v2 128 20261222 "$(cabal list-bin exe:coscad)"
"$runner" --corpus v2 1 4016420901595998901
```

| Corpus | Valid families | Invalid mutations | Compatible baseline |
|---|---|---|---|
| `v1` | Original eight listed above | Original five | CoScad 2.0.0.0 |
| `v2` (default) | Original eight plus tapered, hollow, closed and twisted sweeps and chamfered boxes | Original five plus a two-point loop, zero taper and incomplete edge selection | CoScad 2.0.1.0 with sweep controls |

The default invocation still runs 64 pairs at seed 20261222. Each failure
prints the version and single-case seed. Append the same baseline path
to replay a revision failure. An unsupported baseline syntax is an error.
The runner never drops cases to make a comparison pass.

The half-turn check allows 2% volume error for tessellation. Both signs
must place all four corners correctly at an intermediate section, where
the directions can be distinguished even for a square. End caps and
absolute volume alone cannot distinguish a reversed twist.

Keep published family order, mutation order and random draws stable.
Add a new corpus when changing them. Seed 13204002949060911780 exercises
a box in v1 and a tapered sweep in v2 and is checked on every invocation.

Local verification on 23 December used seed 20261222. Across 4,096
successive cases, v1 reproduced the programs from `a38ef67` and v2
reproduced those from `0fd7e3d`. The comparison checked both spellings,
the invalid input and the next seed. The first 128 valid v1 cases also
matched the 2.0.0.0 executable. The corresponding v2 cases matched the
current CLI's STL export. Forcing negative twists to use the positive
angle in a test copy failed at case 31, seed 4016420901595998901.
