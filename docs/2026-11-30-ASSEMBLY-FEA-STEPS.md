# Assembly FEA: larger problems, water and self-weight (2026-11-30)

The owner asked for seven things after multigrid went under the bonded
assembly path (see the last section of `2026-11-29-FEA-SOLVER-PROPOSAL.md`).
This page records them as they are done.

| # | Item | State |
|---|---|---|
| 1 | Raise the assembly size caps | done |
| 2 | Water pressure that grows with depth, and self-weight | done, part and assembly |
| 3 | Spring joints calibrated from printed test joints | needs measurements |
| 4 | Check a result against a measurement | needs measurements |
| 5 | Printed material (walls and infill) stiffness | waits for 4 |
| 6 | Contact through an external solver | not started |
| 7 | Per-part cell sizes | not started; only if 1 proves too slow |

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
