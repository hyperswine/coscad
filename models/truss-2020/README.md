# 2020 truss triangle (2027-01-01)

A right-angled triangle of printed 2020 rails: the unit a truss is built from. Two plain legs, a
diagonal with mitred ends, a corner cube at the right angle and 45 degree plates at the two sharp
corners. All rails use the canonical diagonal profile of [../rail-2020](../rail-2020/README.md).

![the triangle](truss_asm.png)

**Nothing here has been printed.** It is checked in CAD only.

## Parts

| part | file | what it is |
|---|---|---|
| leg, 2 | [../rail-2020/rail200.coscad](../rail-2020/rail200.coscad) | plain 200 mm rail |
| diagonal | [diagonal.coscad](diagonal.coscad) | the same profile, both ends cut at 45 degrees; 282.8 mm along its long face, 242.8 along its short one |
| corner cube | [corner-cube.coscad](corner-cube.coscad) | 20 mm cube; tabs on three faces go into the rail ends' slots, an M5 screw through each face goes into the rail's centre bore |
| 45 degree plate, 4 | [plate-45.coscad](plate-45.coscad) | 5 mm plate, two M5 holes and a slot key for each rail; one on the front and one on the back of each sharp corner |

Bought: 16 M5 x 10 screws and 16 slot-6 M5 drop-in T-nuts for the plates, 2 M5 screws for the
cube (tap the legs' 4.2 mm centre bores M5 at that end).

[truss.assemble](truss.assemble) places everything. `coscad check` on it: 0 overlaps; the cube's
tabs, the plates' keys and the diagonal's mitred ends all meet the rails in contact.

## The two redrawn fittings

`plate-45.coscad` and `corner-cube.coscad` are coscad drawings of two STL files the owner had
(`45-plate.stl`, `corner-cube.stl`; where they came from is not recorded, and the STLs are not in
this repository). Each was measured from its mesh and drawn again from the measurements.

| | STL | coscad |
|---|---|---|
| plate: size | 54.32 x 55.35 x 6.4 | 54.31 x 55.30 x 6.4 |
| plate: volume | 9708.5 mm3 | 9718.1 mm3 (+0.1 %) |
| cube: size | 21.5 x 21.5 x 21.5 | the same |
| cube: volume | 5530.7 mm3 | 5526.9 mm3 (-0.07 %) |

The outlines, holes, keys, tabs and chamfers were taken off the mesh's flat faces (lines and
fitted arcs). Not carried over: a 0.05 mm break on the tabs' top edges and whatever small edge
breaks the key has. Round edges are 50-sided here.

What was measured:

- **Plate.** Rails meet at 45 degrees where their centre lines cross (the plate's origin). On each
  centre line: 5.5 mm holes 27 and 47 mm out, and between them a 7 x 5.8 x 1.4 mm key with 1 mm
  corners. 0.8 mm chamfer round the top edge.
- **Cube.** 3.8 mm walls under the three rail faces, each with a 5.3 mm hole and, from the opposite
  face, a 9.6 mm bore for the screw's head. Four tabs a face, 7.2 mm out from the middle, 1.5 mm
  tall, 5.8 x 3.5 at the foot and 4.7 x 2.5 at the top. The three edges between the bare faces
  are chamfered 2 mm and their corner is cut off.

## Geometry of the triangle

The legs start on the cube's faces (10 mm from its centre) and are `leg` = 200 mm long. Each leg's
centre line crosses the diagonal's 205.858 mm from the cube's centre, 4.142 mm before the leg's
end, so the diagonal's sharp tip is flush with the leg's end. The diagonal's long face is
`leg` x sqrt 2. Change `leg` in `diagonal.coscad` for another size; the positions in
`truss.assemble` are then `leg` + 5.858.

For a longer truss, repeat the triangle: a chord of rails joined end to end (the splice bar in
[../rail-2020-200](../rail-2020-200/README.md)), posts on it, and a diagonal in each bay with
plates where its ends land. The plate's holes sit 27 and 47 mm from the crossing point, so a
chord has to run at least that far past each joint.

## Print jobs (sliced and queued 2027-01-01, none sent)

| job | bed | printer, filament | time | filament |
|---|---|---|---|---|
| `rails-a1/` | `plate_rails` in `diagonal.coscad`: the diagonal and both legs, lying, turned 45 degrees | A1, PETG | 4.06 h | 115.7 g |
| `rails-a1-tree/` | the same bed with tree supports from the bed only | A1, PETG | 6.2 h | 138.5 g |
| `plates-x2d/` | `plate_print` in `plate-45.coscad`: four plates, top face down, keys up | X2D, PETG | 1.15 h | 35.2 g |
| `cube-x2d/` | `standing` in `corner-cube.coscad`: the cube on a bare face | X2D, PETG | 0.53 h | 5.8 g |

- No supports anywhere. Rails: 3 walls, 25 % infill. Fittings: 4 walls, 50 %.
- The rails lie down, so the lips of each rail's upper slot are 2.4 mm flat overhangs and the
  slicer warns of a floating cantilever. The bending test's rail has the same profile and
  printed lying in PETG.
- `rails-a1/` was sent on 2027-01-01 without supports. `rails-a1-tree/` was sliced after it, on
  the owner's request for supports under the lips. Read from its G-code: the upper lip of each
  side slot, which otherwise starts in mid-air 2.4 mm below the corner it hangs from, has
  support interface under its whole length (99 to 100 % on all three rails, top layer at
  z = 13.0 under a lip at 13.1). The bottom slot has a column under its flat, at most 5 mm wide,
  which comes out through the 6.2 mm mouth. The top slot's lips get nothing: supports from the
  bed cannot reach under them, and they are 2.4 mm ledges that start from solid corners.
- The cube's bores have unsupported roofs (a 9.6 mm round over the standing bore, and the
  upper halves of the two lying ones).
- The beds are drawn by hand in the part files. A packed bed (`coscad next` with the plates
  `▽top`) was tried first and refused by cofab: the bed mesh had the plates flipped but the
  per-part mesh that cofab slices did not.

## Stress (2027-01-01)

`stress/truss-fused.coscad` is the whole triangle as one welded solid, used as a wall bracket:
leg_y's outer face is held, and the load comes in at the free end of leg_x. Run it with
`coscad stress stress/truss-fused.coscad` (about 4 minutes; add `--view` for the pictures).
PETG, 2.5 mm cells, loads of 100 N in the plane, 20 N out of it and a 0.28 N m twist.

| case | load at the free corner | moves | peak von Mises | safety, in plane / across layers |
|---|---|---|---|---|
| squeeze | 100 N along leg_x, towards the wall | 0.09 mm | 2.4 MPa | 19 / 42 |
| lift | 100 N in the plane, diagonal in compression | 0.32 mm | 5.6 MPa | 8.1 / 21 |
| hang | 100 N in the plane, diagonal in tension | 0.32 mm | 5.6 MPa | 8.1 / 12 |
| bend | 20 N out of the plane | 3.5 mm | 7.6 MPa | 6.0 / 5.9 |
| twist | 0.28 N m about leg_x | 0.135 mm at the lug's edge (about 0.55 degrees) | 1.8 MPa | 26 / 28 |

- In its plane the triangle is about 300 N/mm stiff; out of its plane about 6 N/mm, fifty times
  softer. Out-of-plane load is carried by the two rails bending as cantilevers, and the peak is
  where the diagonal leaves the plate at the wall end.
- With the mitres opened 4 mm (`gap = 4`), so the diagonal hangs on the four plates alone, lift
  and hang move 0.35 mm and peak at 8.0 MPa in the plate at the free corner (safety 5.6 / 6.2);
  the other three cases do not change.
- Between 3 mm and 2.5 mm cells the movements change by 1 % (in plane), 3 % (twist) and 11 %
  (bend). The peaks have not settled (lift 4.4 to 5.6 MPa), and the rail's 1.8 mm walls are
  thinner than a cell, so read the stresses as rough. 2 mm cells are refused: the command counts
  the cells of the part's box, and the triangle's box is mostly air.
- Not modelled: the M5 screws, T-nuts and slot lips (every joint is welded, so the real frame
  is softer and a joint may give first), buckling, infill (solid material is assumed), creep.

![bend](stress/bend.png)

## Limits

- The 283 mm diagonal is longer than any bed here is wide or tall (256 mm): it has to lie
  corner to corner on the bed, as the bending test's 299 mm rail did. With 150 mm legs it is
  212 mm and can stand.
- The plates hold on the rails' 1.8 mm printed lips through T-nuts. Not loaded, not sized.
- The key is 5.8 mm in a 6.2 mm slot mouth and the tabs 4.7 to 5.8 mm in the same mouth: fits
  from the STLs, untried on these printers.

## Build plan (2027-01-01)

[truss.assemble](truss.assemble) carries the `fastener` lines for `coscad plan`, and the manual
has the page (builds, "truss"): 6 steps, 2 flips. Three things the plan does not say as the
hardware is:

- The diagonal is planned as a plain bar, because the planner's 2020 slot model needs a rail
  square to the world. Its eight screws read "threads into the part" and its eight T-nuts are not
  in the bill of materials: the build takes 16 M5x10 screws and **16** T-nuts, not 8.
- The T-nuts are drop-in. With slide-in nuts the planner wants both legs down before the cube,
  and the cube's tabs cannot enter two legs at once.
- The cube's two M5x16 screws go into the legs' centre bores, which have to be tapped M5.
