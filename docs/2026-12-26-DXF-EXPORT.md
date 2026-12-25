# DXF export for routed plates

Status: proposal and first implementation, 2026-12-26. Checked by the tests in
`test/Tier/Dxf.hs`; no file from it has been cut on a machine yet.

## What it is for

Flat plates in aluminium, acrylic and similar sheet, cut on a CNC router. Most
are one pass: an outline and some holes cut through the sheet. Some have
pockets or steps cut to a part depth.

```sh
coscad export --dxf plate.coscad                 # writes plate.dxf beside the part
coscad export --dxf plate.coscad -o out.dxf --tool 3.175 --stock 6
```

The DXF holds the plate seen from above, in millimetres, with one layer per
cutting depth. A CAM program turns it into toolpaths. Tool offsets, tabs, feeds
and G-code stay there: the DXF carries the nominal geometry.

This is not STEP. A STEP file needs exact surfaces and so a second kernel
([backend review](2026-11-09-BACKEND-REVIEW.md)); a plate needs only its
outlines, which the native kernel already gives.

## The part stays a solid

The plate is an ordinary `.coscad` part at its real thickness. `stress`,
`mass`, `check` and assemblies keep working on the same file, and nothing new
is added to the language.

```coscad
plate = box 120 80 6
main = plate
  |> cutat lft+fwd 10 10 0 (zcyl 2.75 20)
  |> cutat rt+bak -10 -10 0 (zcyl 2.75 20)
  |> cutat top 0 0 -1.5 (box 40 20 3)      // a pocket 3 mm deep
```

## What counts as a plate

Every face of the mesh must be horizontal or vertical. A chamfer, a sphere or a
sloped wall is refused with the number of such faces and where the first is
(exit 2). So is an undercut: a face that looks down from above the bottom of
the part, which a router working from the top cannot reach. If turning the part
over would fix it, the message says so.

The part is read as it stands: z is the tool axis, the highest face is the top
of the sheet, the lowest is the bottom.

## Layers

The outlines come from the flat faces themselves, so no slicing and no 2D
booleans are needed, and every vertex is a mesh vertex.

| layer | holds | from |
|---|---|---|
| `THROUGH` | the plate's outline and every hole that goes through | the edge of the bottom face |
| `POCKET_<depth>` | each region whose floor is that far below the top | the edge of the upward faces at that height |

A plate of constant section has only `THROUGH`. A hole inside a pocket shows on
both layers: as a through cut, and as a part of the pocket region that needs no
clearing. Depths are written with two decimals, `POCKET_3.00`.

On `THROUGH` the material is on the left of each loop (outline counter-clockwise,
holes clockwise). On a pocket layer the region to clear is on the left.

## Curves

The kernel works on triangles, so a circle arrives as an inscribed polygon: 50
sides from a cylinder, 100 from a 2D circle. Cut as it is, a router would make
50 short moves and CAM would not offer to drill the hole.

The export turns these back into curves. A run of vertices is an arc when four
or more in a row lie on one circle (within 1e-6 mm) and each step turns by at
most 7.5 degrees, which is what the kernel's own facets do. Then:

- a loop that lies wholly on one circle is written as a DXF `CIRCLE`;
- any other run becomes an arc inside a closed polyline (a bulge);
- where a boolean cut a circle part way along a facet, the arc is carried on to
  the place the neighbouring straight edge meets the true circle.

The radius is that of the circle the vertices lie on, which is the radius
written in the source.

Two limits follow from working on the mesh and are stated rather than hidden:

- A regular polygon of 48 or more sides is indistinguishable from a circle and
  is written as one. `--no-arcs` writes every loop as straight segments.
- Bezier outlines are not circles, so they stay polylines at the density the
  kernel sampled them. Fitting arcs to them within a tolerance is a later step.

## Router notes

With `--tool DIAMETER` the export lists, per layer, what that bit cannot cut as
drawn: inside corners sharper than the bit, inside arcs of a smaller radius,
and holes narrower than the bit. With `--stock THICKNESS` it says when the part
is not that thick. These are notes, as `printcheck` gives: no verdict, exit 0.

## The file

ASCII DXF, release 12 (`AC1009`), which nearly every CAM program reads: a
header with the units and extents, a layer table, then `CIRCLE` entities and
closed `POLYLINE`s with bulges. The output is deterministic.

## Tests

`Coscad.Dxf` can read back the entities it writes. The tests export parts and
compare the area of each layer with the area worked out by hand, count circles
and arcs, and check the refusals and the notes.

## Later

- Dogbone or T-bone reliefs at inside corners, on request.
- Slots narrower than the bit (needs the width of a region, not only its corners).
- Arcs fitted to bezier and lofted outlines within a tolerance.
- `.assemble` input: every plate of an assembly nested on one sheet, reusing the
  bed packer, with one block per part.
- SVG for laser cutters: the same loops in another format.
- Milling from both faces (two files with a shared datum).
