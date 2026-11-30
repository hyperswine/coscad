# Assembly FEA: larger problems, water and self-weight (2026-11-30)

The owner asked for seven things after multigrid went under the bonded
assembly path (see the last section of `2026-11-29-FEA-SOLVER-PROPOSAL.md`).
This page records them as they are done.

| # | Item | State |
|---|---|---|
| 1 | Raise the assembly size caps | done |
| 2 | Water pressure that grows with depth, and self-weight | done, part and assembly |
| 3 | Spring joints calibrated from printed test joints | mechanism done (below); the stiffness values still need measurements |
| 4 | Check a result against a measurement | needs measurements |
| 5 | Printed material (walls and infill) stiffness | mechanism done (below); the infill law is an assumption until measured |
| 6 | Contact through an external solver | not started |
| 7 | Per-part cell sizes | done (below) |

## 1. Size caps

The caps were set for the slow solver: 8,000 cells and 160,000 unknowns
(1,000 cells for the exact schema). They are now 100,000 cells and
1,500,000 unknowns for both schemas, and they follow memory:

| `wing-saddle` at | Cells | Unknowns | Iterations | Time | Peak memory |
|---|---:|---:|---:|---:|---:|
| 4 mm | about 8,400 | 122,583 | 66 | 17 s | not measured |
| 2 mm | 54,251 | 774,705 | 96 | 121 s | 5.0 GB |

That is about 6.4 KB an unknown, so the cap is about 10 GB. Nothing has
been run at the cap itself. The refusal messages now say to use a larger
`cell_mm`. The strain energy moved from 0.857 to 1.054 N mm between the two
cell sizes, so this model is not mesh-converged at 2 mm.

## 2. Water and self-weight

In a part's `.coscad`:

```
water lft 70          // still water against the left face, surface at z = 70 mm
water @d rt 40 0.8    // through a datum, density 0.8 g/cm3
gravity               // the part's own weight, down (0 0 -1 g)
gravity 0 1 0         // or any acceleration, in g
```

`water` puts rho g (level - z) on each selected face, taken at the face
centre, pushing against the face. `gravity` uses the material's density as
solid (infill is not modelled) and the element's consistent weights. Both
are loads like any other: they can sit in `case` blocks and combine.

In an assembly analysis file (`coscad.assembly-sampled/1`): a load may give
`"water_level_mm"` (and `"liquid_density_g_cm3"`) instead of `force_n` or
`pressure_mpa`, and the file may give `"gravity_g": [0,0,-1]`, in which case
every body states `"density_g_cm3"`.

Checked against hand calculations:

| Case | Computed | Expected |
|---|---:|---:|
| 70 x 70 x 5 mm PLA wall, water to the top: force | 1.68184 N | 1.68184 N |
| same: moment at the base | 39.249 N mm | 39.243 N mm |
| same: tip deflection | 0.0138 mm | 0.0131 (plate) to 0.0151 (beam) mm |
| water to half height: force | 0.42046 N | 0.42046 N |
| wall's own weight | 0.29793 N | 0.29793 N |
| glider assembly weight (two bodies, 1.24 g/cm3) | 4.801175 N | 4.801175 N |
| assembly: 16 mm2 face under 1000 mm of water | 0.156906 N | 0.156906 N |

Tests: 1,657 passed, 0 failed (geometry tier skipped). New tests cover the
directive syntax, a wall under water, a surface below the face (refused)
and self-weight. The assembly loads are checked by the runs above, not by
an automated test.

## 3 to 7: what is needed

- **3 and 4** need numbers only a bench can give: the deflection of the
  printed PLA and PETG bars under a known load, and the stiffness of one
  printed slot-and-panel joint and one bolted bracket.
- **5** follows from the bar measurement.
- **6** needs a decision on the external solver and its installation.

## Later the same day: 3, 5 and 7 without the bench

The owner asked for 3, 5 and 7 to be built now and left 6 (an external
contact solver) aside. What a bench would supply is numbers; the mechanisms
that take those numbers are below. All three are in the sampled schema
(`coscad.assembly-sampled/1`) and the bonded solver under it.

### 7. A cell size per body

A body may give its own `"cell_mm"`. Every size is a whole multiple of the
smallest in the file, and each grid sits on the lattice of the smallest.

```json
"cell_mm": 4,
"bodies": [{"instance": "wing", "cell_mm": 2, "young_mpa": 3500, "poisson": 0.36},
           {"instance": "body", "young_mpa": 3500, "poisson": 0.36}]
```

A joint between two sizes needs each finer face to lie inside one coarser
face, and the two sides to cover the same area. Each finer node is then tied
to the coarser face's displacement at its own position, through that face's
eight quadratic shape functions. For a rigid bond the finer nodes carry no
unknowns of their own: an element that touches them is condensed onto the
coarser face's nodes (K' = T^t K T). A spring joint across two sizes joins
each finer node to the same interpolated point. A region's bounds align with
its own body's grid. Overlap between bodies of different sizes is checked
cell by cell in each other's grid.

The fine-level smoother bound that multigrid uses holds element by element
for plain elements only, so a problem with condensed elements lets multigrid
estimate the spectrum instead.

### 5. Walls and infill

```json
{"instance": "wing", "young_mpa": 3500, "poisson": 0.36,
 "printed": {"shell_mm": 1.2, "infill_density": 0.15, "source": "assumed: density squared"}}
```

A printed body is solid within `shell_mm` of its surface and infill inside.
Along each axis the wall covers the share of a cell that lies within the
shell of the nearest surface on either side; the three axes combine as
1 - (1-x)(1-y)(1-z). A cell's stiffness is then wall + (1 - wall) x the
infill's stiffness fraction, and its mass (for `gravity_g`) wall +
(1 - wall) x the infill density. The infill's stiffness fraction is the
density squared unless `infill_stiffness_fraction` states it. That square
law is the usual one for a bending-dominated cellular solid; it is an
assumption here, and a rectilinear or grid infill loaded along its lines
is stiffer than it says.

Limits: one shell thickness for walls, top and bottom; infill is isotropic;
mixing inside a cell is by volume, which puts a thin wall's material nearer
the middle of the cell than it is, so a coarse cell understates a skin's
bending stiffness; a cell's reported stress is that of solid material at the
cell's strain.

### 3. Spring joints, probes and calibration

Spring joints existed (`"stiffness_n_mm"`, a total per world axis). Added:

- `"stiffness_n_mm3": {"normal": 50, "shear": 20}`: stiffness per area
  across the joint and along it, so one calibration carries to a joint of
  another size. `"stiffness_source"` labels where the number came from.
- Each joint in the result reports `b_relative_to_a_mean_mm` and
  `largest_relative_mm`: how far the joint moved.
- `"probes": [{"name", "region"}]`: the mean displacement of a region, the
  number a dial gauge on that face would read.
- `"calibrate": {"bond", "probe", "axis", "target_mm"}`: scales the named
  spring joint (all three axes together) until the probe reads the measured
  value. The reading is close to linear in the joint's compliance, so the
  search is a secant iteration on it. A measurement stiffer than a rigid
  joint would give is refused, with the rigid value. The report gains a
  `"calibration"` object with the fitted stiffness, total and per area.

A spring joint is linear: it never opens, closes or slips. Calibrating
fixes only the direction the test loaded.

### Checks

Solver tests (`test/Tier/Bonded.hs`), on bars built from cells:

| Case | Result |
|---|---|
| 2 mm root tied to a 1 mm tip, uniform pull, no Poisson effect | end moves F L / (E A) to 1e-7; forces balance at the tie |
| same bars in bending against an all-1 mm model | within 2 %, not softer; fewer unknowns; multigrid solves it |
| spring across the two sizes | mean stretch equals F / k to 1e-7 |
| cell size not a multiple; sides of different area; finer side shifted; overlap across sizes | refused |
| wall fractions for a shell of 0.5, 1, 1.5 and 10 cells | by hand |
| printed bar: all wall, or infill as stiff as solid | equals the solid bar to 1e-9 |
| printed bar, 2 x 2 core of a 4 x 4 section at 4 % stiffness | sags more than the bending ratio 1.0638 and less than twice solid |
| printed bar's weight | walls + 0.2 x core, to 1e-8 |
| calibration against a deflection made with 900 N/mm, starting from 300 | recovers 900 to 1e-4 |
| calibration target stiffer than rigid; not a spring; unknown probe | refused |

Whole suite: 1,693 passed, 1 failed (geometry tier skipped). The failure is
"a 1200-definition chain resolves in under 0.5 s", a timing test that also
failed once under load earlier today and passed when run again; it was not
run again here.

The glider `wing-saddle` assembly (4 mm cells, wing bonded to body at two
4 x 4 mm saddles, 1 N up near the tip), probe on the loaded face:

| Run | Unknowns | Solve | Peak memory | Tip rise |
|---|---:|---:|---:|---:|
| as before, both bodies 4 mm | 122,583 | 30 s | 0.7 GB | 1.714 mm |
| wing at 2 mm, body at 4 mm | 356,298 | 76 s | 1.8 GB | 1.788 mm |
| both at 2 mm (measured earlier, no probe) | 774,705 | 121 s | 5.0 GB | energy 1.054 against 0.894 and 0.857 |
| wing printed: 1.2 mm shell, 15 % infill | 122,583 | 17 s | 0.8 GB | 2.562 mm |
| saddles as springs, 50 and 20 N/mm3 (assumed) | 122,631 | 14 s | 0.8 GB | 8.187 mm |
| the same, front saddle calibrated to a 5.0 mm reading | 7 solves | 163 s | not measured | 5.000 mm; fitted 151.6 N/mm3 across, 60.6 along |

The timings were taken with other work running on the machine. Refining the
wing alone moved the strain energy from 0.857 to 0.894 N mm; refining both
gave 1.054, so on this model most of the change comes from the body, and
the wing-only run is not a substitute for refining both. The spring and
printed numbers show the mechanisms respond; their inputs are assumed, so
none of these tip rises is a prediction.

Not done: no automated test goes through the analysis file for these
fields (the runs above are the check); per-area stiffness and calibration
were exercised only on this one assembly; items 4 and 6 are unchanged.

