# `coscad thermal`

Temperatures in one part from heat conduction, steady or stepped in time.
Added in 2.1.0.0, 26 December 2026. The wider plan is in
[SIMULATION-PROPOSAL](2026-12-26-SIMULATION-PROPOSAL.md).

## Lines

Thermal lines sit beside the geometry, like `support` and `load`:

```coscad
base = box 40 40 4
fin = box 2 40 16
fins = fin |> x -18 |> grid 7 1 6 0
pad = box 12 12 1 |> datum chip ctr 0 0 0
main = base |> at top fins |> at bot pad

heat bot 5
convect everywhere 10 25
thermal material=aluminium cell=1 limit=85
```

| Line | Meaning |
|---|---|
| `hold WHERE t` | the place is kept at `t` C |
| `heat WHERE w` | `w` W in total enters there; negative takes heat out |
| `convect WHERE film ambient` | the faces lose heat to surroundings at `ambient` C with a film coefficient in W/m2K |
| `thermal key=value ...` | settings, below |

`WHERE` is what `support` and `load` take: a face anchor (`top bot lft rt fwd
bak`), a face through a datum (`@d top`), or a datum alone (`@d`, the nearest
mesh corner). Two more forms:

- `heat everywhere w` is heat generated evenly through the solid.
- `convect everywhere film ambient` is every exterior face that no other
  line names. `convect` does not take a bare datum.

Typical film coefficients: about 10 W/m2K for still air around a small part,
30 to 100 with a fan, 500 and up in moving water. The command does not
compute them.

| Setting | Default | Meaning |
|---|---|---|
| `material=` | `pla` | a name from the stress table |
| `cell=` | as `stress` chooses | cell edge, mm |
| `limit=` | the material's softening temperature | the hottest allowed temperature in C, or `none` |
| `time=` | none (steady) | seconds to step through |
| `steps=` | 60 | equal time steps, 1 to 10000 |
| `start=` | 25 | uniform starting temperature of a transient run, C |

A steady solve needs something to carry the heat away: a `hold` or a
`convect`. A transient run does not.

## Running it

```sh
coscad thermal examples/thermal/heat-sink.coscad
```

```
material aluminium (k 167 W/mK), cell 1 mm, 15504 cells, 22350 unknowns, steady
hottest 64.638 C at [0 0 -3], coldest 62.574 C at [-17 -20 18]
@chip 64.638 C
heat bot 5: 5 W into the part
convect everywhere 10 25: 5 W out of the part
net heat into the part 0 W (zero when the solve has balanced)
limit 85 C: ok, 20.362 C to spare
```

The JSON report (`PART_thermal.json`, or `-o FILE`; schema `coscad.thermal/1`)
holds the same, the mesh, the material values used, and for a transient run
the history: the extremes, every datum's temperature and each line's heat at
every step, and the first time the limit was exceeded. `--full` adds the
temperature at every mesh corner.

`--view` also writes three files beside the report
([#79](https://github.com/hyperswine/coscad/issues/79)):

- `REPORT.html`: a page that draws the surface coloured by temperature. The
  scale runs from the coldest to the hottest point, or to the limit. Held
  faces are marked blue and heated faces magenta; convection faces can be
  marked too (off at first, since `convect everywhere` covers the part). It
  has a section clip on x, y or z, a probe (click a face), the datum
  temperatures and the verdict.
- `REPORT-field.json`: the exterior surface and its temperatures (schema
  `coscad.thermal-field/1`).
- `REPORT.png`: a 1200 x 900 picture from the side the hottest point is on,
  with a colour bar. When the hottest point is in the lower half of the part
  (a part heated from underneath), the part is drawn turned over and the
  legend says `from below`.

All three show the final instant. For a stepped run the verdict judges the
hottest instant of the whole run, so the page and the picture's legend state
that peak and its time beside the final field (`summary.peak_c`,
`peak_time_s` in the field file). A surface corner with no solved
temperature stops the command with an error.

Every datum of the part is a probe: its temperature is printed and reported.

Exit status: 0 when the hottest point (at any step, for a transient run) is
within the limit or there is no limit; 2 when it is over; 1 when the part
could not be solved. The report is written in both of the first two cases.

## Method

- The rendered mesh is voxelized as for `stress`, partial cells included.
- One temperature per cell corner, trilinear in each cell
  (`Coscad.Thermal.Solve`). A cell's conduction matrix is scaled by its
  solid fraction.
- Convection is lumped onto face corners. For cube cells every off-diagonal
  entry of the matrix is then non-positive, so a solved temperature cannot
  overshoot its boundary values.
- The system is solved by the conjugate gradient solver of the stress
  command with its symmetric Gauss-Seidel preconditioner, to a relative
  residual of 1e-9.
- A transient run uses implicit Euler with the heat capacity lumped at the
  corners. It is stable for any step and first-order in the step, so halve
  the step and compare before trusting a time.
- Up to 250000 solid cells. The heat sink above takes 0.6 s at 15504 cells
  and 6.4 s at 124032 on a Mac mini M4, and moves by 0.01 C between them.

## Material values

Conductivity and specific heat are typical figures for the solid material;
the density is the stress table's. `softens` is the glass transition of the
polymer, the temperature at which a loaded part starts to creep.

| Material | W/mK | J/kgK | softens, C |
|---|---|---|---|
| pla | 0.13 | 1800 | 60 |
| petg | 0.20 | 1200 | 80 |
| abs | 0.17 | 1400 | 105 |
| asa | 0.17 | 1300 | 100 |
| pa | 0.25 | 1700 | 70 |
| tpu | 0.20 | 1700 | none |
| aluminium | 167 | 896 | none |
| steel | 50 | 490 | none |

A printed part conducts less than these say: infill is mostly air, and heat
crosses layer lines less well than it runs along them. Until that is
measured, treat a printed part's temperature differences as a lower bound.

## Checks

In `test/Tier/Thermal.hs`, each against a hand-worked answer:

| Case | Expected | Got |
|---|---|---|
| PETG slab 10 x 10 x 20 between 100 C and 0 C | 0.1 W through it | 0.1 W |
| 1 W into a slab whose far face convects at 10 W/m2K to 25 C | 2025 C and 1025 C | 2025, 1025 |
| steel pin fin 4 x 4 x 40, root 100 C, 50 W/m2K to 25 C | tip 63.18 C, 1.633 W | 63.15 C, 1.633 W |
| 10 mm aluminium cube cooling from 100 C, one time constant (80.64 s) | 52.59 C | at its centre, 52.80 C in 80 steps and 52.67 C in 320 |
| a long transient | the steady field | within 0.001 C |

## Not modelled

Infill and layer lines, radiation, contact between parts, moving air, and
properties that change with temperature.

## Thermal expansion

Run the two commands from the repository root. The second command explicitly
selects the first report and the temperature at which the part is stress free.

```sh
coscad thermal examples/thermal/expansion.coscad --full -o /tmp/bar-heat.json
coscad stress examples/thermal/expansion.coscad --thermal /tmp/bar-heat.json --ref-temp 20 --full --view -o /tmp/bar-stress.json
```

A 20 mm steel bar heated from 20 to 70 °C grows by 0.012 mm along X.
With no supports or mechanical loads six displacement components remove
rigid translation and rotation. The largest displacement includes transverse
expansion too. Add `support lft` and `support rt` to clamp the end faces.
These clamps also inhibit transverse expansion at each end, so the stress
there is not uniform. The command offers these two cases only: no supports
(free) or clamped supports. A frictionless stop at each end, which would
give a uniform compression of 120 MPa here, is not a command option; the
library has it as `solveHex20Thermal AxialX`, and the element tests check
that relation at 0.001 strain (200 MPa).
Mechanical loads still require supports. Each named load case receives the
same thermal strain. Without both flags the two commands remain independent
and specifying only one flag is an error.

The full thermal report includes integer corner indices, origin, grid size
and a SHA-256 digest of occupied indices and their solid sample counts.
Use the same geometry, cell size and material for both runs. A summary,
old report without grid identity, or missing corner is rejected. The stress
report records the input digest, reference temperature and coefficient.

Only the final field is transferred, even for a transient run. At each
Hex20 integration point the interpolated Hex8 temperature gives a linear
strain of alpha times the temperature change in each normal direction.
Nominal coefficients in micrometres per metre per kelvin are PLA 68,
PETG 65, ABS 90, ASA 90, PA 90, TPU 150, aluminium 23.6 and steel 12.
These are approximate screening values. The model assumes small strains,
constant stiffness and isotropic expansion. Check softening separately.
There is no feedback to heat conduction or transfer between different grids.

A free expansion holds six single displacement components instead of whole
nodes. Multigrid is built on the stiffness matrix with those components cut
loose, so it costs about what a clamped solve does: the heat sink example at
1 mm (247,065 unknowns) takes 70 iterations either way. The report's
`thermal.thermal_limit_pass` repeats the thermal verdict and is `null` when
the thermal run judged no limit.
