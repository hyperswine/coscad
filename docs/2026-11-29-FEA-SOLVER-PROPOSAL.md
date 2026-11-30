# A faster solver for `coscad stress`

Status: proposal, 2026-11-29. Step 0 (timings) is implemented and measured;
see [Step 0 results](#step-0-results-2026-11-29). Of step 1, the two matrix
kernels, 32-bit column indices (1.3) and load cases in one run (1.5) are
implemented; see
[Step 1 results: the two kernels](#step-1-results-the-two-kernels-2026-11-29)
and
[Step 1 results: 32-bit indices and load cases](#step-1-results-32-bit-indices-and-load-cases-2026-11-29).
Free-only numbering (1.1) is implemented and step 2 is implemented and the
default since 2026-11-30 (`stress solver=ssor` selects the old one); see
[the 2026-11-30 results](#step-1-results-free-only-numbering-11-and-a-step-2-prototype-2026-11-30).
In-place vectors (1.2), node ordering (1.4) and the pattern build (1.6) are
not done. Step 3 is not started.

## Why now

The long tweezers (`models/long-tweezers`) are slender: 310 mm long, 12 mm
tall, with springs and truss members 2–5 mm wide. Every analysis was
superposed from unit-load cases solved on one mesh. Measured on this Mac
(M-series, 10 cores, 16 GB), with three or four solves running at once:

| Run | Cell | Cells | Unknowns | CG iterations | Wall time | Per iteration |
|---|---|---|---|---|---|---|
| v1 close (whole arm) | 1.2 mm | 16,970 | 259,662 | 4,620 | 1,224 s | 0.26 s |
| v1 tip | 1.2 mm | 16,970 | 259,662 | 4,807 | 1,268 s | 0.26 s |
| v1 side | 1.2 mm | 16,970 | 259,662 | 4,601 | 1,222 s | 0.27 s |
| v2 spring only, 3 mm slice | 0.5 mm | 18,096 | 280,635 | 15,761 | 7,532 s | 0.48 s |
| v2 close/tip/side (whole arm) | 1.2 mm | — | — | — | > 2 h, still running | — |

Two numbers matter:

1. **The iteration count.** It is 4,600 to 15,800 for about a quarter-million
   unknowns, and it grows with slenderness and refinement. The spring slice has
   about the same unknowns as the v1 arm but needed 3.4 times the iterations,
   because its legs are 4 cells wide and 76 cells long. CG with a single-level
   preconditioner needs iterations roughly proportional to the square root of
   the condition number. For bending-dominated slender parts that number grows
   like (length/cell)², so halving the cell roughly doubles the iterations, and
   each iteration then costs about 8 times more.
2. **The cost per iteration.** It is 0.26–0.48 s. One iteration reads the CSR
   matrix three times: one matrix-vector product, then a forward and a backward
   Gauss–Seidel sweep. At about 120–240 nonzeros per row, that is roughly
   0.5–1.5 GB of memory traffic, which an M-series core can stream in about
   10–30 ms. So the measured cost is probably 10 times or more above the
   memory-bandwidth bound. Contention from running several solves at once
   explains part of that. Step 0 measures the rest instead of guessing.

The iteration count is the bigger lever: a scalable preconditioner turns
thousands of iterations into tens. The per-iteration overhead is the cheaper
lever and multiplies with the first.

## What the solver does today

In `src/Coscad/Stress/Hex20.hs` and `Sparse.hs`:

- Voxel grid, 20-node serendipity hexahedra, 3×3×3 Gauss. Every cell is the
  same cube, so there is **one** 60×60 element matrix per problem, scaled per
  cell by its solid fraction.
- Assembly builds a full CSR matrix. Its sparsity pattern comes from an
  `IntMap IntSet` of node neighbours, and values are scattered with a binary
  search per entry. Clamped degrees of freedom stay in the matrix and are
  masked (`vecMask`) on every apply.
- `pcgSolve`: CG with symmetric Gauss–Seidel (SSOR, ω = 1) preconditioning,
  relative tolerance 1e-7, a 50,000-iteration cap, and the true residual
  recomputed before a result is accepted. Nonconvergence is an error.
- Every vector operation allocates a fresh `UArray`. The Gauss–Seidel sweeps
  are inherently sequential, so the solve uses one core even though the
  executable runs with `-N`.
- The bonded assembly path (`Bonded.hs`) reuses `assembleElements` and
  `pcgSolve` on a matrix with tied nodes.
- Each load case is a separate process: it re-voxelizes, re-assembles and
  re-solves the same matrix.

These stay unchanged: the accuracy contract (true residual ≤ 1e-7, refusal on
nonconvergence or loss of positive curvature), the Hex20 element, the report
schema, and the independent checks (`scripts/fea-reference.sol` against
scikit-fem, the Tet10 cross-check, and the cantilever formulas).

## Proposal

Four steps, each with its own gate. Steps 1 and 2 are the core of the
proposal. Step 3 is optional and needs an owner decision.

### Step 0. Measure (small)

Add a `--timings` flag to `coscad stress`, or an `FEA_TIMINGS` environment
variable. It prints the wall time of voxelization, node indexing, CSR pattern,
value scatter, solve setup, iterations and stress recovery, plus allocation
from `+RTS -s`. Run it single and alone (no concurrent solves) on:

- the v1 tweezers close case (260k unknowns, 1.2 mm),
- the v2 spring slice (280k unknowns, 0.5 mm),
- the 20×4×4 cantilever at 1 mm (small, refinement baseline).

The output is a table in this document. It records the per-iteration cost
against a streamed-bandwidth estimate (nonzeros × 12 bytes × 3 passes), and
the setup share. If assembly turns out to be a large share (the `IntSet`
pattern build and the binary-search scatter are suspects), it goes into step 1.

### Step 1. Cheaper iterations and shared load cases (small to medium)

Engineering that keeps the current method and its results bit-for-bit
comparable within the tolerance:

1. **Eliminate clamped degrees of freedom** when the matrix is built, by
   numbering free degrees of freedom only. This removes both `vecMask` passes
   per apply and the `free` test in every Gauss–Seidel inner loop. Reactions
   are still recovered from the full element forces at clamped nodes.
2. **In-place vectors.** Run CG with mutable unboxed arrays (`STUArray` or
   `Data.Vector.Unboxed.Mutable`) and fused axpy/dot loops. That is five or six
   allocations fewer per iteration.
3. **Narrower indices.** Use `Int32` column indices and row pointers when
   nonzeros < 2³¹. That is about a third less matrix traffic.
4. **Node ordering.** Number nodes along the part's longest axis first. This
   keeps the neighbours of a row close in memory, and for slender parts it is
   close to a bandwidth-reducing order.
5. **Several load cases in one run.** Let one `.coscad` file declare named
   cases (for example `case close` then its `load` lines). Voxelize and
   assemble once, set up the preconditioner once, and solve each right-hand
   side. The report gains a `cases` array, and each case keeps today's fields.
   The tweezers needed three processes per design; this makes it one, and
   avoids three copies of the matrix in memory.
6. **Pattern build.** Replace the `IntMap IntSet` neighbour union with the
   grid structure. The 20 nodes of a cell and their neighbours are known from
   integer keys, so row lengths can be counted and columns filled in two
   linear passes. Only do this if step 0 shows the build matters.

Gate: every existing fixture (`test/Tier/Stress.hs`, `test/Tier/Bonded.hs`,
the shelf comparison, `fea-reference.sol`) gives the same results within
1e-7 relative. The v1 close case, run alone, is at least 2 times faster per
iteration, with the same iteration count ±1%. A three-case run takes at most the time of one setup plus three solves, with no
repeated voxelization or assembly.

### Step 2. A scalable preconditioner: smoothed-aggregation AMG (medium to large)

Replace SSOR with an algebraic multigrid V-cycle used as the CG
preconditioner. The aim is iteration counts that stay roughly flat as the cell
shrinks or the part gets more slender: tens to low hundreds instead of
thousands.

**Why algebraic and not geometric multigrid.** The 2026-11-12 proposal and the
stress-command doc suggested geometric multigrid because the grid is regular.
The tweezers show why that is risky:

- Coarsening a voxel grid by 2 per level erases thin features. The v2 spring
  legs are 4 cells wide at 0.5 mm. After two coarsenings they are one cell
  wide, and after three the legs disconnect or merge across the 3.2 mm gaps.
  A coarse operator that has lost or fused the spring is a poor
  preconditioner, and slender parts are exactly where it is needed.
- Partly filled boundary cells (scaled by solid fraction) and the bonded
  path's tied nodes have no clean geometric coarse version.
- The Hex20-to-Hex8 transfer is exact on one grid, but it is only one level.

Smoothed-aggregation AMG (Vaněk, Mandel and Brezina 1996, the method behind
ML/MueLu and PETSc GAMG for elasticity) works on the assembled matrix alone,
so the single-part and bonded paths get it at once. It follows the actual
connectivity, so thin legs aggregate along their length rather than across
gaps. For elasticity it needs one extra input, the **near-null space**: the
six rigid-body modes (three translations, three rotations), which come
directly from node positions.

Design:

- **Strength of connection** on 3×3 nodal blocks: |a_ij| ≥ θ·sqrt(|a_ii||a_jj|)
  using block Frobenius norms, with θ = 0.02–0.08, to be tuned on the
  fixtures.
- **Aggregation**, the standard greedy three passes on the strength graph,
  grouping nodes.
- **Tentative prolongator.** Restrict the six rigid-body modes to each
  aggregate and orthonormalize them with a 6-column QR. The coarse level then
  has 6 unknowns per aggregate and exactly represents rigid motion.
- **Smoothed prolongator** P = (I − ω D⁻¹ A) P_tent, with ω = 4/(3 ρ(D⁻¹A))
  and ρ estimated by a few power or Lanczos steps.
- **Coarse operators** A_c = Pᵀ A P (sparse triple product). Recurse until the
  coarse system has about 3,000 unknowns or fewer, then solve it exactly with a
  dense Cholesky (≤ 3,000² doubles = 72 MB at worst; target smaller).
- **Smoother.** Chebyshev polynomial smoothing on D⁻¹A, degree 2–3, both pre-
  and post-smoothing. It is symmetric (so CG stays valid), needs only
  matrix-vector products, and unlike Gauss–Seidel it **parallelizes**. It also
  makes step 2b possible.
- **Fill fractions.** Partly filled cells scale stiffness by their solid
  fraction, so a cell sampled at 2% makes rows that are nearly singular.
  Measure the smallest fraction in practice and floor it if it hurts. Any floor
  is reported in the notes, never applied silently.
- **Checks are unchanged.** The outer CG keeps the true-residual acceptance,
  the curvature check and the iteration cap. The cap drops to a few thousand,
  since needing more than that means the preconditioner failed and should be
  reported.

Step 2b, **parallel kernels**: with a Chebyshev smoother the whole V-cycle is
matrix-vector products and vector operations. Split rows into blocks over the
`-N` capabilities with `forkIO`/`MVar`, or with the `parallel` package's
strategies over unboxed slices. The memory-bandwidth ceiling means about 3–4
times on this Mac, not 10.

Expected effect: SA-AMG for 3D linear elasticity with rigid-body modes
typically converges to 1e-7 in 20–80 iterations. A V-cycle costs about 3–5
fine-level matrix-vector products. Against today's 4,600–15,800 SSOR
iterations at about 3 products each, that is roughly 30–100 times fewer
products. Setup (aggregation and triple products) usually costs about as much
as 10–30 fine-level products. These are literature expectations, not
measurements; the gate below is what counts.

Gate:

- The same fixtures and results as step 1, within 1e-7 relative.
- **Iterations flat under refinement**: on the 20×4×4 cantilever at 4, 2 and
  1 mm, and on a 100:1 slender strip, iterations grow by at most 1.5 times
  per halving of the cell (SSOR grows by about 2 times per halving).
- **Targets, single run, this Mac**:
  - v1 tweezers close case under 60 s (today 1,224 s with three running at
    once).
  - v2 spring slice under 120 s (today 7,532 s).
  - Three tweezers cases sharing the mesh under 120 s together.
- Peak memory at most 2 times step 1's on those runs.
- Nonconvergence, singular supports (too few or collinear clamps) and
  disconnected bodies are still refused with today's messages.

### Step 3 (optional). A sparse direct solver

A sparse Cholesky factorization solves the tweezers-sized systems in seconds,
and once a mesh is factorized every extra load case is just two triangular
solves, which suits the superposition workflow exactly. It also gives the test
suite an in-process exact reference. The voxel meshes here are slender (close
to 1D or 2D in shape), and nested-dissection orderings keep the fill modest
for that shape.

The catch is dependency. The [stress-command doc](2026-10-27-STRESS-COMMAND.md)
promises "no external solver", and coscad has stayed Haskell-only. The options:

| Option | Dependency | Platforms | Effort |
|---|---|---|---|
| Apple Accelerate `SparseFactor` (Cholesky) via FFI | none new on macOS (system framework) | macOS only; Linux would fall back to AMG | small |
| SuiteSparse CHOLMOD via FFI | SuiteSparse (CHOLMOD core is LGPL) | macOS and Linux | small to medium; packaging cost |
| Supernodal Cholesky in Haskell, with nested dissection | none | everywhere | large; hard to make fast |

Recommendation: do steps 0–2 first. AMG keeps the Haskell-only promise and
covers every platform. Add Accelerate only if the owner accepts a macOS-only
opt-in (`stress solver=direct`), with AMG as the default and the fallback.
Revisit CHOLMOD only if Linux runs need direct solves.

### What becomes possible afterwards

These are listed so the gates can be judged against real uses; they are not
part of this proposal:

- Raise the single-part caps: today 60,000 solid cells and 200,000 candidate
  cells. Replace them with a bound derived from available memory.
- Raise the assembly path's 1,000-cell experimental budget (item C of that
  proposal) to whatever the single-part path handles.
- Mesh-convergence checks become routine: run the tweezers at 1.2 and 0.6 mm
  and compare.
- Design loops (sweep a spring parameter, re-solve) become interactive. One
  case at a time today takes about 20 minutes.

## Order and size

| Step | Work | Size | Depends on |
|---|---|---|---|
| 0 | Timings flag, measurements table | about half a day | nothing |
| 1 | Free-only numbering, in-place CG, Int32, ordering, multi-case runs | 2–3 days | 0 |
| 2 | SA-AMG + Chebyshev, rigid-body modes, gates | 1–2 weeks | 1 (free numbering, in-place vectors) |
| 2b | Parallel matrix-vector products and vector operations | 2–3 days | 2 (Chebyshev removes sequential Gauss–Seidel) |
| 3 | Accelerate direct solver, opt-in | 2–3 days | owner decision |

Multi-case runs (step 1.5) are independent of the solver method and help the
tweezers workflow immediately, so they can go first.

## Risks

- **Haskell sparse triple products.** The AMG setup (Pᵀ A P) is the part most
  likely to be slow if written with lists or maps. Use the same two-pass CSR
  discipline as the matrix-vector product: count, then fill.
- **Aggregation on stair-stepped one-cell features.** A one-cell-thick
  appendage aggregates poorly. The existing refusal of bodies disconnected at
  the cell size already rejects the worst cases; the rest shows up as more
  iterations, which the gate catches.
- **Tolerance semantics.** A stronger preconditioner changes which error CG
  minimizes on the way to 1e-7. The acceptance test is the true residual,
  which does not change, and step 2's gate compares displacements and strain
  energy, not just residuals.
- **Partly filled cells.** Very small fractions can stall any preconditioner.
  Any floor is made visible in the report.

## Open decisions

1. Is a macOS-only opt-in direct solver (Accelerate) acceptable, or must every
   solver path stay Haskell-only?
2. The multi-case syntax in `.coscad` stress blocks (`case NAME` lines, or one
   file per case with a shared mesh cache).
3. Whether step 2's targets should be set on the glider wing at 3 mm and 2 mm,
   as item C of the 2026-11-12 proposal asked, in addition to the tweezers.

## Step 0 results (2026-11-29)

`FEA_TIMINGS=1 coscad stress part.coscad` now prints the wall time of each
phase to stderr, the matrix size, and the cost of each kernel of one CG
iteration measured in isolation (best of five). The stamps are in
`src/Coscad/Stress/Timing.hs`; with the variable unset the report is
byte-identical to the previous build (checked on the cantilever with `--full`).

**The machine was not quiet.** The three v2 whole-arm solves from the table
above were still running, and swap was 9.65 GB used of 10.24 GB. So the large
case could not be measured alone, and the numbers below are upper bounds on
cost. All runs used `+RTS -N1`.

| Case | Unknowns | Nonzeros (matrix size) | Iterations | Voxelize | Node index | Assemble | Solve | Per iteration |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Cantilever 20×4×4, 1 mm | 5,595 | 750,393 (12 MB) | 198 | 0.003 s | 0.005 s | 0.12 s | 2.7 s | 13.8 ms |
| Beam 60×8×8, 1 mm | 55,755 | 8,525,673 (137 MB) | 524 | 0.11 s | 0.11 s | 1.6 s | 101 s | 193 ms wall, 98 ms CPU |
| v2 spring slice, 0.5 mm | 280,635 | 40,965,435 (658 MB) | stopped after the probe | 0.36 s | 0.57 s | 6.5 s | not run | 0.75 s (kernel sum) |

Kernels of one iteration, and a C reference loop (`cc -O2`, same row count,
row length and index width, banded columns) run at the same time on the same
machine:

| Case | Matrix-vector product | Gauss-Seidel sweeps | Masks, updates, dots | Product per nonzero | C reference per nonzero |
|---|---:|---:|---:|---:|---:|
| Cantilever | 3.5 ms | 5.6 ms | 0.1 ms | 4.7 ns | 0.6 ns |
| Beam | 54 ms | 68 ms | 3 ms | 6.4 ns | 1.1 ns |
| Spring slice | 460 ms | 279 ms | 10 ms | 11.2 ns | 7.8 to 17 ns |

What this shows:

1. **Setup is negligible.** Voxelization, node indexing and assembly together
   are under 2% of the beam run and about 7 s on the spring slice, against a
   solve of thousands of seconds. Step 1.6 (the pattern build) is not worth
   doing for speed.
2. **Allocation and garbage collection are negligible.** The beam run
   allocated 4.9 GB and spent 0.18 s of 51 s CPU in the collector. In-place
   vectors (step 1.2) will not move the total much; masks, updates and dot
   products together are about 2% of an iteration.
3. **The two matrix kernels are the whole iteration, and they are about six
   times slower than a plain C loop** when the matrix fits in memory
   comfortably (4.7 to 6.4 ns per nonzero against 0.6 to 1.1 ns). This is code
   generation in `csrApply` and `ssor`, not memory bandwidth. The "Why now"
   estimate of 10 times or more above the bound is about right; the step 1
   gate of 2 times per iteration is conservative.
4. **At tweezers size on this machine, memory pressure dominates.** With the
   658 MB matrix the C loop itself slowed to 7.8 to 17 ns per nonzero, the same
   as the Haskell kernel. Three or four concurrent solves, each holding a
   matrix of this size, do not fit in 16 GB alongside everything else, and the
   recorded 0.26 to 0.48 s per iteration includes that. The v2 spring log shows
   the same thing: 600 s of system time in a 7,532 s run.
5. Wall time was about twice CPU time on the beam run (105 s against 51 s),
   which is the load from the other solves.

Consequences for the steps:

- Step 1 should start with the two kernels (tight loops, no bounds checks, no
  per-row closure), then narrower indices. Matrix size is a first-order cost
  here, not a detail: 32-bit indices cut it by a quarter, and anything that
  avoids three processes each holding the matrix (step 1.5, multi-case runs)
  removes the memory pressure outright.
- A matrix-free fine-level operator (one 60×60 element matrix, no stored
  matrix) would remove the 658 MB altogether. That fits the Chebyshev smoother
  of step 2 and is worth deciding before step 2 is designed.
- The measurements owed are the v1 close case and the spring slice run to
  completion on a quiet machine, to give per-iteration cost without memory
  pressure and the iteration counts as a baseline for the step 2 gate.

## Step 1 results: the two kernels (2026-11-29)

`csrApply` and the symmetric Gauss-Seidel sweeps in
`src/Coscad/Stress/Sparse.hs` are rewritten. Nothing else of step 1 is done.

- The arrays are forced before the loops and the loops are plain recursion
  with unchecked reads and writes. Before, every inner-loop step reloaded the
  array headers.
- The sweeps use a diagonal index (the position of the diagonal in each row,
  built once per solve), so each sweep reads one contiguous part of the row
  and has no `j < i` or `j > i` test. This relies on ascending columns within
  a row; building the index checks that and stops with an internal error
  otherwise.
- The order of the arithmetic is unchanged, so results are bit-for-bit the
  same, not only within tolerance.

Measured with nothing else running, `+RTS -N1`, old binary against new:

| Case | Unknowns | Iterations | Solve before | Solve after | Per iteration before | Per iteration after | Faster |
|---|---:|---:|---:|---:|---:|---:|---:|
| Cantilever 20×4×4, 1 mm | 5,595 | 198 | 0.84 s | 0.34 s | 4.2 ms | 1.7 ms | 2.5× |
| Beam 60×8×8, 1 mm | 55,755 | 524 | 27.6 s | 12.9 s | 53 ms | 25 ms | 2.1× |
| v1 tweezers close, 1.2 mm | 259,662 | 4,620 | 1,183 s | 501 s | 0.256 s | 0.109 s | 2.4× |

Kernels on the v1 close case (38,309,940 nonzeros, 615 MB matrix):

| Kernel | Before | After | After, per nonzero |
|---|---:|---:|---:|
| Matrix-vector product | 127 ms | 31 ms | 0.81 ns |
| Gauss-Seidel sweeps | 96 ms | 70 ms | 1.84 ns |
| Masks, updates, dot products | 5 ms | 5 ms | |

Checks: the full report (`--full`, without `artifacts`) is identical between
the old and new binaries on all three cases, iteration counts included. The
experiments, mass, analysis, instances, stress and bonded test tiers pass
(508 passed, 0 failed, `COSCAD_RENDER=0`); the core and geometry tiers were
not run. The step 1 gate for the v1 close case (2 times faster per iteration,
same iteration count) is met.

What this changes in the step 0 conclusions:

1. **Conclusion 4 of step 0 was too strong for the v1 runs.** Run alone, the
   old binary takes 0.256 s per iteration on v1 close, the same as the 0.26 s
   recorded while three solves ran together. Memory pressure did not inflate
   the v1 numbers. It may still explain the v2 runs (0.48 s per iteration,
   600 s of system time); that is not re-measured.
2. **The product is now at the C reference** (0.8 ns per nonzero). Further
   gains there need less matrix traffic (32-bit indices) or no stored matrix.
3. **The sweeps are now two thirds of an iteration** and gained only 1.4
   times. Each sweep reads half of every row and skips the other half, and the
   backward sweep walks the rows in reverse, so the reads are not one
   sequential stream. A standalone test without the `free` test in the inner
   loop was only 10 to 25% faster, so step 1.1 alone will not fix it. Step 2's
   Chebyshev smoother replaces the sweeps with products, which run at the
   faster rate and can be threaded.
4. The quiet baseline for the step 2 gate is the table above: 4,620
   iterations and 501 s for v1 close.

Still owed: the v2 spring slice run to completion alone.

## Step 1 results: 32-bit indices and load cases (2026-11-29)

### 32-bit column indices (1.3)

`csrCol` is now `UArray Int Int32`; row pointers stay `Int` (there are only
as many as unknowns). A nonzero costs 12 bytes instead of 16.

| v1 tweezers close | Before | After |
|---|---:|---:|
| Matrix | 615 MB | 462 MB |
| Matrix-vector product | 31 ms | 30 ms |
| Gauss-Seidel sweeps | 70 ms | 61 ms |
| Solve (4,620 iterations) | 501 s | 462 s |

The memory saving is certain. The speed gain is not established: the 462 s
run overlapped with compiler runs, and the same solve later took 509 s inside
the three-case run below while other work loaded the machine (load average
above 20). Kernel times in isolation were the same in both runs (product 30
to 31 ms, sweeps 61 to 63 ms). Treat the gain as somewhere between nothing
and 8%.

Reports are identical to the previous commit (`--full`, without `artifacts`)
on the cantilever, the beam and v1 close.

### Load cases in one run (1.5)

A part file may now hold named load cases:

```
support lft
stress material=pla safety=2 cell=1.2
case close
load @pad0 0 -0.2 0
case tip
load @jaw0 0 0.333 0
```

- `case NAME` starts a case. The `load` lines after it, up to the next
  `case`, belong to it.
- Supports hold in every case and must come before the first `case`; a
  support after one is refused. Loads before the first `case` apply to every
  case. Names are unique, and a case without a load is an input error.
- The part is voxelized once, the matrix is assembled once, the diagonal and
  diagonal index are built once, and each case is one more right-hand side.
- A file without `case` lines produces exactly the report it did before
  (`coscad.stress/1`). With cases the schema is `coscad.stress-cases/1`: the
  source, backend, material, mesh and supports once, then a `cases` array
  whose entries have `name`, `loads`, `result`, `safety`, `notes` (and
  `nodes`, `cells` with `--full`) with the same fields as a single report.
  The top-level `safety.pass` holds only when every case passes, and exit
  status 2 names each failing case.
- `coscad words`, `coscad validate` and the VS Code extension (parser,
  completion, hover) know the new line.
- A `stress key=value` line no longer has to be the last line of the file;
  before, the settings parser read the next line's first word as a key.

Measured on the v1 tweezers with the three cases in one file (the arm plus
the pad and jaw datum markers of all three), `+RTS -N1`:

| | Three separate runs (recorded in "Why now") | One run, three cases |
|---|---:|---:|
| Voxelize, index, assemble | three times | once, 3.0 s |
| Matrices in memory | three, 615 MB each | one, 462 MB (602 MB peak residency) |
| Solves | 1,224 + 1,268 + 1,222 s | 509 + 493 + 491 s |
| Iterations (close, tip, side) | 4,620, 4,807, 4,601 | 4,620, 4,760, 4,592 |
| Wall time | 3,714 s of process time | 1,507 s |

The machine was loaded by other work during this run, so the solve times are
upper bounds. The gate (one setup plus three solves, no repeated
voxelization or assembly) is met.

Checks:

- Case `close` in the three-case report is identical (loads, result, safety,
  notes, every node and cell) to `fea-close.coscad` run alone with the
  previous commit.
- The tip and side cases took 4,760 and 4,592 iterations against the 4,807
  and 4,601 recorded for the separate files. They were not re-run alone, so
  that difference is unexplained; the recorded runs may predate a change to
  the model. A test asserts that a case equals the same loads run alone on a
  small bar.
- All test tiers except geometry pass (1,620 passed, 0 failed,
  `COSCAD_RENDER=0`), and the VS Code extension tests pass.

Also fixed: the timing lines of step 0 were printed from library code, which
broke the rule that only `Coscad.Report` and `app/Main.hs` write to stderr
(a core-tier test, not run before the step 0 commit). The CLI now installs
the printer when `FEA_TIMINGS` is set (`enableTimings`).

The long tweezers now use this: `models/long-tweezers/design.sol` writes one
`fea.coscad` with the three cases (the three `fea-*.coscad` files are gone),
and `analysis.sol` reads the cases from one report, `fea/cases.json`. Run for
real, the three cases took 4,620, 4,760 and 4,592 iterations and
`analysis.sol` printed the same operating points as before. The tip case
differs from the earlier separate tip run (4,807 iterations) by at most
2.4e-5 mm in a 14.2 mm displacement, which is within the solver tolerance;
why the iteration path differs is not explained. The scripts need Sol 0.15
(`~/.fpr/0.15.0/bin/sol`); Sol 0.17 rejects them, as it did before this change.

## Step 1 results: free-only numbering (1.1), and a step 2 prototype (2026-11-30)

### Free-only numbering (1.1)

The free nodes are numbered first and the clamped nodes after them, each in
key order, so the free-free block is the leading block of the assembled
matrix. The solver works on that block as a view (`Mat`, `csrLeading` in
`Coscad.Stress.Sparse`): no mask test in the product or the sweeps, and the
vectors hold the free unknowns only. The arithmetic order is unchanged, so
the reports are identical (cantilever, beam and a three-case bar compared
with the previous commit, every node and cell), and solves are 13 to 17%
faster (beam: 11.2 s to 9.7 s). The bonded assembly path still uses the
masked solver.

### Multigrid prototype (step 2)

`Coscad.Stress.Multigrid` is a first smoothed-aggregation hierarchy, used as
the preconditioner of the same conjugate gradient loop when a model says
`stress solver=amg`. The default is unchanged (symmetric Gauss-Seidel), and
a report solved with it carries a note. What it does: a strength graph on
the nodal blocks (Frobenius norms, threshold 0.02), greedy three-pass
aggregation, a tentative prolongator from the six rigid-body modes
orthonormalised per aggregate (dependent columns are dropped), one damped
Jacobi smoothing of the prolongator, Galerkin coarse operators, a degree-3
Chebyshev smoother, and a dense Cholesky factor once a level has at most
1,500 unknowns. It is plain Haskell, single-threaded, and nothing in it has
been tuned for speed yet.

Iterations and time against symmetric Gauss-Seidel (same tolerance 1e-7,
same true-residual acceptance, one thread):

| model | unknowns | SGS iterations | AMG iterations | SGS solve | AMG setup + solve |
|---|---:|---:|---:|---:|---:|
| cantilever 20x4x4, cell 1 | 5,595 | 198 | 25 | 0.25 s | 0.11 + 0.12 s |
| cantilever 20x4x4, cell 0.5 | 37,395 | 361 | 29 | 4.6 s | 1.0 + 1.1 s |
| beam 60x8x8, cell 1 | 55,755 | 524 | 33 | 9.7 s | 1.4 + 1.9 s |
| strip 200x2x2, cell 1 | 18,063 | 8,651 | 42 | 31.8 s | 0.2 + 0.6 s |
| long tweezers v1, case close | 259,662 | 4,620 | 43 | 501 s | 7.0 + 11.2 s |

The tweezers hierarchy is 259,215 / 9,702 / 768 unknowns. Its largest
displacement differs from the Gauss-Seidel answer by 6.5e-9 mm in 4.67 mm
(measured before the eigenvalue margin below was changed). Peak residency
was 950 MB against 602 MB.

The gate of step 2 (iterations grow by at most 1.5 times per halving of the
cell) holds where it could be measured: 25 to 29 on the cantilever, where
Gauss-Seidel goes 198 to 361. At cells 4 and 2 the cantilever is below the
coarse limit and is solved directly.

Two faults the refinement sweep found, both fixed:

1. **Eigenvalue estimate too low.** The Chebyshev smoother needs an upper
   bound on the spectrum of D^-1 A. Fifteen power iterations plus 10% gave
   5.0 on the 734,400-unknown strip, where the value is 5.37; the smoother
   then amplifies and the cycle is indefinite. The loop caught it (`solver
   lost positive curvature`), so nothing wrong was reported. It is now 40
   iterations plus 20% (40 iterations were at most 3% short in the cases
   measured). This is still an estimate, not a bound; a bound from the
   element matrices is the proper fix for the fine level.
2. **A tolerance double precision cannot reach.** On the 200x2x2 strip at
   cell 0.5 and 0.25 the recurrence residual reaches 1e-7 (after 36
   iterations at cell 0.5) but the true residual stops at 2.7e-7 and 7.1e-7:
   the condition number times machine epsilon is above the tolerance. This
   is independent of the preconditioner; Gauss-Seidel ran 1,739 s to the
   50,000-iteration limit on the same model and failed the same way, as did
   multigrid (4,911 s). `pcgRun` now stops after three restarts in a row
   that do not improve the true residual by a tenth, and says so (`solver
   reached the limit of double precision ... at relative residual ...`):
   9 s and 73 s instead. No result is accepted in that case, as before.

Open after this:

- **The acceptance test for slender parts**: decided 2026-11-30, see
  [below](#slender-parts-accepted-at-the-floor-2026-11-30). As it stood: A relative residual
  of 1e-7 is not reachable once the part is slender enough for its cell
  (somewhere past 100:1 at four cells through the thickness). The answer at
  that point is good to about six digits, which is far more than the model
  deserves, but it is refused. Options: keep refusing (now quickly); accept
  at the floor with a note stating the residual reached; or test convergence
  in the energy norm. Not changed here.
- Multigrid is not the default and has only been run on voxel boxes and the
  v1 tweezers. Before it can be: the v2 spring slice (7,532 s with
  Gauss-Seidel) and the three tweezers cases, a guaranteed eigenvalue bound,
  setup cost (it is as large as the solve), memory (1.6 times), and the
  bonded path.
- Tests added: multigrid against Gauss-Seidel on the cell-1 cantilever (same
  displacements to 1e-6, under a quarter of the iterations), and the
  `solver=` setting.


## Slender parts: accepted at the floor (2026-11-30)

Owner decision: a solve that stalls at the limit of double precision is
accepted if its true relative residual is at most 1e-5
(`stalledTolerance` in `Coscad.Stress.Hex20`), and refused above that as
before. The tolerance the solve aims for is still 1e-7. `pcgRun` takes the
second limit as an argument and returns the best iterate with the residual
it reached. Nothing is silent: `free_residual_relative` in the report is the
residual reached, and the report carries a note (`The solve stalled at
relative residual 2.7e-7, above the usual 1e-7 ...`). The bonded assembly
path passes the tolerance itself as the limit, so it accepts nothing above
it.

The 200x2x2 strip (a cantilever, 1 N at the tip; beam theory gives 571.4 mm)
with `solver=amg`:

| cell | unknowns | iterations | residual reached | max displacement |
|---|---:|---:|---:|---:|
| 1 | 18,063 | 42 | below 1e-7 | 570.575 mm |
| 0.5 | 108,195 | 93 | 2.7e-7 | 570.801 mm |
| 0.25 | 735,075 | 95 | 7.1e-7 | 570.875 mm |

The iteration counts at 0.5 and 0.25 include the three restarts that detect
the stall (the recurrence first reaches 1e-7 after 36 iterations at cell
0.5). Tests: a stalled Hex20 solve is accepted and reports its residual, and
`pcgRun` refuses or accepts a stall according to the limit. All tiers except
geometry pass (1,630 passed, 0 failed).

Not done: raising the floor itself (a compensated residual and refinement
from it), which would make the note rare.

## Multigrid on the real models, a proven bound and a fallback (2026-11-30)

Goal: reach the point where multigrid can replace symmetric Gauss-Seidel as
the default. It is still selected with `solver=amg`; the default has not
been changed.

### The two models that motivated the proposal

Copies of `models/long-tweezers/fea.coscad` (three cases) and
`models/long-tweezers/v2/fea-spring.coscad` with `solver=amg` added, against
the recorded Gauss-Seidel reports (`fea/cases.json`, `v2/fea/spring.json`).
One thread, whole command (wall clock).

| model | unknowns | SGS iterations | AMG iterations | SGS run | AMG run |
|---|---:|---:|---:|---:|---:|
| tweezers v1, three cases | 259,662 | 4,620 / 4,760 / 4,592 | 46 / 48 / 48 | 1,507 s | 55 s |
| v2 spring slice | 280,635 | 15,761 | 49 | 7,532 s (solve) | 23 s |

Of the 55 s, setup is 5.9 s (once) and the three solves 12.6 to 14.1 s
each. Every reported number agrees with the Gauss-Seidel report to a
relative 2e-7 or better (displacement 3e-9, peak stress 5e-9, safety factors
1e-8, strain energy 6e-9, reactions 2e-7), which is the solver tolerance.
One reported location differs: the position of the largest across-layer
tension in one tweezers case moves by one cell (1.2 mm), between two cells
whose values agree to 6e-9. A tied maximum can land on either cell.

Peak residency: 1.97 GB for the three cases and 1.73 GB for the spring. The
single case `close` was 950 MB against 602 MB with Gauss-Seidel; the
three-case and spring figures were not measured with Gauss-Seidel.

### A proven eigenvalue bound on the fine level

`elementSpectralBound` (`Coscad.Stress.Hex20`) gives an upper bound on the
spectrum of D^-1 A for any matrix assembled from the one voxel element: for
every x, x'Ax is the sum of the element energies, each at most mu times
xe'De xe, and those sum to mu x'Dx, where mu is the largest eigenvalue of
De^-1 Ke of the single element. Partial fill scales Ke and De alike, and
clamping only removes entries, so the bound survives both. mu is estimated
by power iteration on the 60x60 matrix and then proved: a candidate c is
accepted only if c I minus the scaled element matrix has a Cholesky factor.
It depends on Poisson's ratio alone (6.44 at 0.3, 7.79 for PLA at 0.36; the true
spectrum of the assembled matrices measured so far tops out near 5.4).

The fine level's Chebyshev smoother and prolongator damping use this bound
instead of the power-iteration estimate. It is looser than the estimate, so
the counts rise by about a tenth (cantilever 25 to 28 and 29 to 32, beam 33
to 37, strip 42 to 47, tweezers close 43 to 46; the spring went 52 to 49),
and setup is about a fifth cheaper because the fine-level power iteration is
gone. The coarse levels have no element structure and keep the estimate
(40 iterations plus a fifth).

### Fallback

If the hierarchy cannot be built, or the conjugate gradient loop finds the
cycle is not positive definite, that solve is done with symmetric
Gauss-Seidel instead, and the report says so (`Multigrid was given up (...);
solved with symmetric Gauss-Seidel instead`). Other failures (the iteration
limit, a stall above the accepted residual) belong to the system and are
reported as they are, not retried. The report's `result` object now has
`preconditioner` (`multigrid` or `gauss-seidel`), naming the one that
produced the answer.

The fallback was exercised once by hand (the fine bound cut to a fifth: the
cycle goes indefinite, the cantilever is solved in 198 Gauss-Seidel
iterations and carries the note). There is no automated test of it, because
nothing in the tests can make the hierarchy fail.

### What replacing the default would change

- Reports change within the solver tolerance (about 1e-8 relative), and a
  tied maximum can be reported at a different cell. Recorded reports and
  anything that compares them exactly would need regenerating.
- Memory roughly 1.6 times for one case.
- Small parts (under 1,500 unknowns) are solved directly by the coarse
  factor in one iteration.
- Not covered by this evidence: parts with disconnected or barely connected
  regions, partial-fill cells, and anything larger than 735,075 unknowns.
  The bonded assembly path is separate and stays on Gauss-Seidel.

Tests: all tiers except geometry pass (1,632 passed, 0 failed), including a
test of the element bound.

### Multigrid is the default (2026-11-30)

Owner decision: `coscad stress` on a part now uses the multigrid
preconditioner unless the model says `solver=ssor`. The note about an
experimental solver is gone; the report's `preconditioner` field names what
solved it, and the fallback note still appears when multigrid was given up.
The recorded reports under `models/` were made with Gauss-Seidel and have
not been regenerated.


## Multigrid under the bonded assembly path (2026-11-30)

`coscad stress model.assemble --bonded analysis.json` now solves with the
same multigrid preconditioner as a single part. Both analysis schemas
(`coscad.assembly-bonded/1`, `coscad.assembly-sampled/1`) and the scratch
`coscad.bonded-problem/1` format take an optional `"solver"`: `"amg"`
(the default) or `"ssor"` for the old symmetric Gauss-Seidel.

What changed in `Coscad.Stress.Bonded`:

- Free nodes are numbered before supported ones, so the solve runs on the
  leading free-free block with no masks, as the part solver does.
- The fine-level bound is the largest element bound over the materials
  present. It does not depend on modulus or cell fill, so bodies of
  different stiffness and partial cells are covered; a spring's two-node
  element has the bound 2.
- The same fallback: if the hierarchy cannot be built or the cycle is not
  positive definite, Gauss-Seidel solves it and the report says why.
- The report's `solver` object gains `preconditioner` (`multigrid` or
  `gauss-seidel`) and, after a fallback, `note`.
- The tolerance is still strict. The part solver's acceptance of a solve
  stalled at the double-precision floor (up to 1e-5) is not applied here.

Measured on `models/bolted-glider-balanced/structural/wing-saddle.json`
(wing on its saddle, 4 mm cells, 122,583 unknowns, tolerance 1e-6):

| Preconditioner | Iterations | Wall time | Strain energy (N mm) |
|---|---:|---:|---:|
| Gauss-Seidel | 3,622 | 175.4 s | 0.8571293541 |
| Multigrid | 66 | 17.3 s | 0.8571293532 |

The energies agree to 1e-9 relative. The wall times include meshing and the
report, which are the same in both runs.

Tests (1,648 passed, 0 failed, geometry tier skipped): a new tier solves two
beams of different moduli end to end, once tied and once joined by springs,
with both preconditioners and requires agreement, no fallback, and fewer
iterations. The iteration-limit test now asks for Gauss-Seidel, because its
fixture is small enough to be solved directly on the coarsest level.

Not done:

- The cell and unknown budgets (8,000 cells standard, 56,000 refinement) are
  unchanged. The 2 mm version of the same analysis is still refused by them.
- One assembly was timed. Soft springs between stiff bodies, many bodies,
  and bodies touching over small patches are untested for convergence.
- `pcgSolve` and the masked Gauss-Seidel sweep in `Coscad.Stress.Sparse` now
  have no caller and were left in place.
- No test forces the fallback.
