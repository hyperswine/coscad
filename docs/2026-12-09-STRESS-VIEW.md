# Looking at a stress result: `coscad stress --view` (2026-12-09)

`coscad stress part.coscad` has always solved for a displacement at every node and a stress in every
cell, and then written only the summary. `--view` also writes what it solved, in three forms, beside
the report:

```sh
coscad stress bracket.coscad -o bracket-stress.json --view
```

| file | what it is |
|---|---|
| `bracket-stress.html` | a page to open in a browser; the field is inside it, so it needs no server and no network |
| `bracket-stress-CASE.png` | one picture per load case (`bracket-stress.png` for a part without `case` lines) |
| `bracket-stress-field.json` | the surface field, `coscad.stress-field/1`, for other tools |

They are written after the report and before the safety verdict, so a part that misses its safety
factor (exit 2) still gets them. That is when they are most wanted.

In this repository the pages and field files are git-ignored (`models/**/view/*.html`, `*-stress.html`,
`*-stress-field.json`): they are megabytes each and regenerate from the source. Pictures are committed.

## The page

- **Colour by** von Mises stress, tension across layers (z), or displacement. The legend is in MPa or mm.
- **Colour scale** from 0 to the case's largest value, or from 0 to the allowable stress (the
  material's strength divided by the requested safety factor; across-layer strength for the z
  tension). On the allowable scale, red means "at or over the limit".
- **Show each cell** switches from smoothed colours to each face's own cell value, the raw result.
- **Deformation** moves every point by its displacement times the slider's factor. The factor is
  always shown beside the real largest movement. It starts at a round number that makes the largest
  movement about 6 % of the part's size. **Animate** swings between unloaded and loaded.
- **Mark supports and loads** tints supported faces blue and loaded faces magenta, draws an arrow
  along each load's force, and puts a black cross at the report's peak for the chosen quantity.
- Drag to turn, wheel or pinch to zoom. A load-case menu when the part has cases.
- The side panel repeats the report's numbers and verdict. Those are the authority, not the colours.

The page is plain JavaScript and WebGL in one file, with no library. Its text lives in
`src/Coscad/Stress/View.hs`, one Haskell string per line of the page; the page holds no double
quote or backslash so that the lines need no escaping.

## The picture

1200 x 900, drawn by the compiler's own renderer (no display, no browser). The surface is coloured
by von Mises stress, drawn in its deformed shape, and seen from the side the report's peak is on.
A legend gives the top of the colour scale in MPa, the exaggeration ("deformed x5") and the real
largest movement. The command prints the same two numbers for each picture.

## The field file

`vertices_mm` (x y z per corner), `quads` (four corner indices per exterior cell face),
`quad_normal` (axis x 2 + 1 for the positive side), `supports` (quad indices), and per case:
`displacement_mm` (per corner), `von_mises_vertex_mpa` and `tension_z_vertex_mpa` (per corner),
`von_mises_quad_mpa` and `tension_z_quad_mpa` (per quad), `loads` (force and quad indices) and a
`summary` with the report's peaks, their positions, the safety factors and the verdict.

## What the colours are, exactly

- A **quad** value is its own cell's largest Gauss-point value: the same quantity the report takes
  its peak and safety factor from. "Show each cell" shows these.
- A **corner** value is the mean of the solid cells that meet at that corner. Smoothed colours use
  these. A mean is lower than a peak: on the lift bracket the largest corner mean is 12.8 MPa where
  the report's cell peak is 16.1 MPa. The page's side panel and the black cross give the peak.
- The surface is the voxel mesh's, so it is stair-stepped at the cell size; peaks sit on the steps.
- Only the surface is exported. A peak inside the part is still in the report and marked by the
  cross, but there is no cut-away view.

## Checked

- `test/Tier/Stress.hs`, on a 20 x 4 x 4 bar with two cases, one overloaded: the three kinds of file
  are written although the command exits 2; the surface has 354 corners and 352 quads; the clamped
  and loaded ends are 16 faces each; the largest corner movement equals the report's within 2 %;
  cell values do not exceed the report's peak and corner means do not exceed cell values.
- The page was opened in a browser on the lift bracket (5990 faces, four cases): no console errors;
  case, quantity, scale, cell and deformation controls and turning all change the picture.
- Size: the bracket's page is 1.6 MB.

## Not known / not done

- The page was tried in one browser (Chromium). Not tried on a phone.
- No cut-away or section view, no principal-stress directions, no assembly results
  (`stress --bonded` is not covered).
- A 60,000-cell part's page has not been measured; the surface grows with area, not volume, so it
  should stay in the low megabytes.
- The picture's colours always run to the case's own largest corner mean; there is no option for
  the allowable scale or another view direction.
