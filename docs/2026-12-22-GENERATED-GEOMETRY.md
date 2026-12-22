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
