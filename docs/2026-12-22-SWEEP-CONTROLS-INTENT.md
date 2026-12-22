# Closing and varying a sweep

22 December 2026. [Issue #64](https://github.com/hyperswine/coscad/issues/64)
covers loops, hollow rails, tapers and twists. The same section placement
must drive bounds, datum placement, mesh generation and export.

```coscad
rail = (⭘ 2 ⊖ ⭘ 1) |> sweep { closed } 0 0 0 60 0 0 60 40 0 0 40 0
flute = sweep (poly -2 -1 2 -1 2 1 -2 1) { taper 0.6 twist 180 } 0 0 0 0 0 40
main = rail |> add (flute |> move 30 20 0)
```

The optional braces precede the points. Include any of `closed`, `taper k`
and `twist degrees` in that order. Existing numeric names still work outside
the braces. Scale starts at 1. Both scale and rotation interpolate by distance
along the centreline. Positive rotation follows the right-hand rule around
the forward tangent. A closed path needs at least three points. Repeating
the start at the end is optional. The end scale must be 1 on a loop and the
twist must be a whole number of revolutions. The limit is ten turns.

The transport frame may roll around a nonplanar loop. Measure that roll at
the seam, distribute its inverse over the path, then reuse the exact first
mitred ring and omit caps. Subdivide until each applied roll step is at most
10 degrees. Split nonplanar side faces around their bilinear midpoint to
avoid a volume bias from choosing the same diagonal on every face. Even
then a tessellated twist is approximate. A 2 mm square twisted half a turn
over 30 mm gives about 119.4 mm³ in either direction (ideal 120 mm³).
A section that folds at a tight corner can still need a larger
bend radius. Distant parts of a path can intersect without a local fold.

For a section with holes, the native section kernel extracts one outer
contour and any bores. Each follows the same stations, then the solid bores
are subtracted. Use native STL for composite sections. As with lofts the
OpenSCAD export emits an assertion in that case. Section connectivity is
checked when meshing. A simple outline also exports as a polyhedron.

For Haskell callers, `sweepWith` accepts `SweepOptions closed scale degrees`.
Plain sweeps retain the 2.x constructor. The options travel as a reserved
metadata tag on the immediate profile. Use `sweepProfile` to recover the
settings and original shape. Reconsider a dedicated constructor at the next
breaking API revision.
