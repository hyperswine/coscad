# Intent: fea.sol is an independent small-strain linear-elastic finite element solver, in Sol.
#
# It is the reference that scripts/fea-reference.sol compares CoScad's native FEA
# results with. Nothing here comes from the Haskell solver: element shape functions,
# Gauss quadrature, element stiffness, surface traction, support selection, assembly,
# solve, reactions and stress recovery are all computed here from the case definition.
#
#   F = use "lib/fea".
#   problem = { kind = "hex8", origin = (0.0, 0.0, 0.0), cell = (5.0, 2.0, 2.0),
#               counts = (4, 2, 2), cells = F.boxCells 4 2 2, young = 2000.0, poisson = 0.0,
#               force = (1.0, 0.0, 0.0), support = F.region (0.0, 0.0, 0.0) (0.0, 4.0, 4.0) (0 - 1, 0, 0),
#               load = F.region (20.0, 0.0, 0.0) (20.0, 4.0, 4.0) (1, 0, 0), stresses = False };
#   solution = F.solve problem          # Result: Ok record | Err why
#
# Discretisation. A rectilinear grid of equal axis-aligned box cells, some of them
# active. "hex8" is the trilinear 8-node brick with 2x2x2 Gauss points (scikit-fem's
# ElementHex1, intorder 3); "hex20" is the 20-node serendipity brick with 3x3x3 points
# (ElementHexS2, intorder 5). Both rules are exact for these box elements, so the
# element matrices equal scikit-fem's to rounding. Every cell has the same size, so the
# element stiffness is integrated once per problem and used for every cell.
#
# Nodes live on a lattice in half-cell units: corner nodes at even lattice coordinates,
# hex20 mid-edge nodes with exactly one odd coordinate. A node is known by its lattice key.
#
# Boundary conditions follow the old scikit-fem drivers: a region is an axis-aligned
# planar box with an outward unit normal. The exterior cell faces whose nodes all lie in
# the box (within 1e-9 mm) are selected, and each must face along the region's normal.
# Support faces clamp every displacement component of their nodes. The load is the total
# force spread as a uniform traction over the selected load faces and integrated with the
# face shape functions (consistent nodal loads; hex20 corners carry negative shares).
#
# Solve. Clamped degrees of freedom are removed and the free system K u = f is solved by
# conjugate gradients with a Jacobi (diagonal) preconditioner until the recursive
# residual is 1e-12 of |f|. The true residual f - K u is then recomputed and, when it is
# larger, CG restarts once from it (this removes the recursive residual's drift). A true
# relative residual above 1e-10, a non-finite value or 4N + 10 iterations is a failed
# solve, reported as an error and never as a number. Typical true residuals are 1e-13 to
# 4e-12, against comparison tolerances of 1e-6 and 1e-7.
#
# K is held DENSE in one F64 vector, because Sol interprets scalar loops at about 1-4
# microseconds a step while Vector.Lin.mmul runs a dense matrix-vector product natively. Measured
# on an M-series Mac under load: a 4,950-unknown dense product takes 0.13-0.2 s, where an
# interpreted sparse product over a matrix of 350k nonzeros (the same size class) takes
# about 1 s. Vector.Lin.mmul also gives copies and dot products without consuming its operands.
# Memory is 8 N^2 bytes for N free unknowns: about 200 MB for the finest CAD case, about
# 230 MB for hex20 at 4 cells across; it grows as N^2, so very fine grids need a sparse
# solver with native gather/scatter, which Sol 0.18 does not have.
#
# Results: per-node displacements, strain energy u.Ku/2, the load-weighted average
# displacement over the loaded faces, support reaction (K u - f summed over clamped
# nodes, from the element forces) and its moment about the origin, and, on request, the
# stress tensor at every cell centre (xx yy zz xy yz zx, MPa).

L = use "std/list".
M = use "std/sortedmap".
O = use "std/order".

# ---- small helpers ------------------------------------------------------------

finite : F64 -> Bool .
finite x = x - x == 0.0.
sumF : List F64 -> F64 .
sumF xs = L.fold (fn acc x -> acc + x) 0.0 xs.
dotF : List F64 -> List F64 -> F64 .
dotF xs ys = L.fold (fn acc p -> (a, b) = p; acc + a * b) 0.0 (L.zip xs ys).
norm3 : (F64, F64, F64) -> F64 .
norm3 v = (a, b, c) = v; F64.sqrt (a * a + b * b + c * c).
sub3 : (F64, F64, F64) -> (F64, F64, F64) -> (F64, F64, F64) .
sub3 u v = (a, b, c) = u; (d, e, f) = v; (a - d, b - e, c - f).
add3 : (F64, F64, F64) -> (F64, F64, F64) -> (F64, F64, F64) .
add3 u v = (a, b, c) = u; (d, e, f) = v; (a + d, b + e, c + f).
scale3 : F64 -> (F64, F64, F64) -> (F64, F64, F64) .
scale3 k v = (a, b, c) = v; (k * a, k * b, k * c).
cross3 : (F64, F64, F64) -> (F64, F64, F64) -> (F64, F64, F64) .
cross3 u v = (a, b, c) = u; (d, e, f) = v; (b * f - c * e, c * d - a * f, a * e - b * d).
dot3 : (F64, F64, F64) -> (F64, F64, F64) -> F64 .
dot3 u v = (a, b, c) = u; (d, e, f) = v; a * d + b * e + c * f.
pick3 : Int -> (F64, F64, F64) -> F64 .
pick3 d t = (a, b, c) = t; if d == 0 then a else if d == 1 then b else c.
zero3 : (F64, F64, F64) .
zero3 = (0.0, 0.0, 0.0).
m1 : Int .
m1 = 0 - 1.

# 0 .. n-1
upto : Int -> List Int .
upto n = L.range 0 (n - 1).

# rows of n from a flat list
chunksGo : Int -> (rem : Int | measure rem) -> List F64 -> List (List F64) .
chunksGo n rem xs | rem <= 0 = [].
chunksGo n rem xs = case xs of
    [] -> []
  | _ -> L.take n xs :: chunksGo n (rem - 1) (L.drop n xs).
chunks : Int -> List F64 -> List (List F64) .
chunks n xs = if n <= 0 then [] else chunksGo n (L.length xs) xs.

zeros : Int -> Vector 1 F64 .
zeros n = Vector.Lin.fromList (L.repeat n 0.0).

# Vector.Lin.mmul answers its operands back, so it doubles as a non-consuming copy and dot.
copyV : Int -> Vector 1 F64 -> (Vector 1 F64, Vector 1 F64) .
copyV n v =
  (c, v2, one) = Vector.Lin.mmul n 1 1 v (Vector.Lin.fromList [1.0]);
  _ = Vector.Lin.free one;
  (c, v2).

dotV : Int -> Vector 1 F64 -> Vector 1 F64 -> (F64, Vector 1 F64, Vector 1 F64) .
dotV n a b =
  (d, a2, b2) = Vector.Lin.mmul 1 n 1 a b;
  (x, d2) = Vector.Lin.get 0 d;
  _ = Vector.Lin.free d2;
  (x, a2, b2).

# the values of a vector at the given indices (-1 reads as 0)
gatherV : (idx : List Int | measure idx) -> Vector 1 F64 -> (List F64, Vector 1 F64) .
gatherV idx v = case idx of
    [] -> ([], v)
  | i :: rest ->
      (x, v2) = (if i < 0 then (0.0, v) else Vector.Lin.get i v);
      (xs, v3) = gatherV rest v2;
      (x :: xs, v3).

# ---- elements -------------------------------------------------------------------

corners : List (Int, Int, Int) .
corners = [(m1, m1, m1), (1, m1, m1), (1, 1, m1), (m1, 1, m1), (m1, m1, 1), (1, m1, 1), (1, 1, 1), (m1, 1, 1)].
midEdges : List (Int, Int, Int) .
midEdges = [(0, m1, m1), (1, 0, m1), (0, 1, m1), (m1, 0, m1), (0, m1, 1), (1, 0, 1), (0, 1, 1), (m1, 0, 1),
            (m1, m1, 0), (1, m1, 0), (1, 1, 0), (m1, 1, 0)].

# reference coordinates of an element's nodes, in its local order
refNodes : String -> List (Int, Int, Int) .
refNodes kind = if kind == "hex20" then corners + midEdges else corners.

points : String -> Int .
points kind = if kind == "hex20" then 3 else 2.

# Gauss-Legendre points and weights on [-1, 1]
gauss : Int -> List (F64, F64) .
gauss n = if n == 3 then gauss3 else gauss2.
gauss2 : List (F64, F64) .
gauss2 = g = F64.sqrt (1.0 / 3.0); [(0.0 - g, 1.0), (g, 1.0)].
gauss3 : List (F64, F64) .
gauss3 = g = F64.sqrt 0.6; [(0.0 - g, 5.0 / 9.0), (0.0, 8.0 / 9.0), (g, 5.0 / 9.0)].

# tensor-product rule: (x, y, z, weight)
volumeRule : Int -> List (F64, F64, F64, F64) .
volumeRule n =
  g = gauss n;
  L.concatMap (fn a -> (x, wx) = a; L.concatMap (fn b -> (y, wy) = b; L.map (fn c -> (z, wz) = c; (x, y, z, wx * wy * wz)) g) g) g.

# Shape function value and reference derivatives (N, dN/dx, dN/dy, dN/dz) of one node.
nodeShape : String -> F64 -> F64 -> F64 -> (Int, Int, Int) -> (F64, F64, F64, F64) .
nodeShape kind x y z node =
  (a, b, c) = node;
  sa = F64.ofInt a;
  sb = F64.ofInt b;
  sc = F64.ofInt c;
  fx = 1.0 + x * sa;
  fy = 1.0 + y * sb;
  fz = 1.0 + z * sc;
  if kind != "hex20" then
    (0.125 * fx * fy * fz, 0.125 * sa * fy * fz, 0.125 * sb * fx * fz, 0.125 * sc * fx * fy)
  else if a != 0 and b != 0 and c != 0 then
    s = x * sa + y * sb + z * sc - 2.0;
    (0.125 * fx * fy * fz * s,
     0.125 * sa * fy * fz * (2.0 * x * sa + y * sb + z * sc - 1.0),
     0.125 * sb * fx * fz * (x * sa + 2.0 * y * sb + z * sc - 1.0),
     0.125 * sc * fx * fy * (x * sa + y * sb + 2.0 * z * sc - 1.0))
  else if a == 0 then
    g = 1.0 - x * x;
    (0.25 * g * fy * fz, 0.25 * (0.0 - 2.0 * x) * fy * fz, 0.25 * g * sb * fz, 0.25 * g * fy * sc)
  else if b == 0 then
    g = 1.0 - y * y;
    (0.25 * fx * g * fz, 0.25 * sa * g * fz, 0.25 * fx * (0.0 - 2.0 * y) * fz, 0.25 * fx * g * sc)
  else
    g = 1.0 - z * z;
    (0.25 * fx * fy * g, 0.25 * sa * fy * g, 0.25 * fx * sb * g, 0.25 * fx * fy * (0.0 - 2.0 * z)).

shapeAt : String -> F64 -> F64 -> F64 -> List (F64, F64, F64, F64) .
shapeAt kind x y z = L.map (fn n -> nodeShape kind x y z n) (refNodes kind).

# physical gradients of every node at a reference point of a box cell (hx, hy, hz)
gradients : String -> (F64, F64, F64) -> F64 -> F64 -> F64 -> List (F64, F64, F64) .
gradients kind cell x y z =
  (hx, hy, hz) = cell;
  L.map (fn s -> (n, dx, dy, dz) = s; (2.0 * dx / hx, 2.0 * dy / hy, 2.0 * dz / hz)) (shapeAt kind x y z).

# strain-displacement matrix, 6 x 3n row-major (rows xx yy zz xy yz zx, engineering shear)
bRows : List (F64, F64, F64) -> List F64 .
bRows gs =
  row f = L.concatMap f gs;
  row (fn g -> (a, b, c) = g; [a, 0.0, 0.0]) + row (fn g -> (a, b, c) = g; [0.0, b, 0.0])
    + row (fn g -> (a, b, c) = g; [0.0, 0.0, c]) + row (fn g -> (a, b, c) = g; [b, a, 0.0])
    + row (fn g -> (a, b, c) = g; [0.0, c, b]) + row (fn g -> (a, b, c) = g; [c, 0.0, a]).

# its transpose, 3n x 6 row-major
bCols : List (F64, F64, F64) -> List F64 .
bCols gs = L.concatMap (fn g -> (a, b, c) = g;
  [a, 0.0, 0.0, b, 0.0, c, 0.0, b, 0.0, a, c, 0.0, 0.0, 0.0, c, 0.0, b, a]) gs.

lame : F64 -> F64 -> (F64, F64) .
lame young poisson = (young * poisson / ((1.0 + poisson) * (1.0 - 2.0 * poisson)), young / (2.0 * (1.0 + poisson))).

# isotropic elasticity, 6 x 6 row-major
elasticity : F64 -> F64 -> List F64 .
elasticity lam mu =
  d = lam + 2.0 * mu;
  [d, lam, lam, 0.0, 0.0, 0.0, lam, d, lam, 0.0, 0.0, 0.0, lam, lam, d, 0.0, 0.0, 0.0,
   0.0, 0.0, 0.0, mu, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, mu, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, mu].

# one Gauss point's contribution w |J| B^T D B, added to the element matrix
addPoint : String -> (F64, F64, F64) -> List F64 -> Vector 1 F64 -> (F64, F64, F64, F64) -> Vector 1 F64 .
addPoint kind cell dm ke q =
  (x, y, z, w) = q;
  (hx, hy, hz) = cell;
  gs = gradients kind cell x y z;
  nd = 3 * L.length gs;
  (db, dv, bv) = Vector.Lin.mmul 6 6 nd (Vector.Lin.fromList dm) (Vector.Lin.fromList (bRows gs));
  (k, btv, db2) = Vector.Lin.mmul nd 6 nd (Vector.Lin.fromList (bCols gs)) db;
  _ = Vector.Lin.free dv; _ = Vector.Lin.free bv; _ = Vector.Lin.free btv; _ = Vector.Lin.free db2;
  Vector.Lin.Experimental.zipAdd ke (Vector.Lin.Experimental.scale (w * hx * hy * hz / 8.0) k).

# element stiffness of one box cell, as rows of 3n
stiffness : String -> (F64, F64, F64) -> F64 -> F64 -> List (List F64) .
stiffness kind cell lam mu =
  nd = 3 * L.length (refNodes kind);
  dm = elasticity lam mu;
  ke = L.fold (fn acc q -> addPoint kind cell dm acc q) (zeros (nd * nd)) (volumeRule (points kind));
  chunks nd (Vector.Lin.toList ke).

# stress at the cell centre per unit nodal displacement: D B(0), as 6 rows of 3n
centreStress : String -> (F64, F64, F64) -> F64 -> F64 -> List (List F64) .
centreStress kind cell lam mu =
  gs = gradients kind cell 0.0 0.0 0.0;
  nd = 3 * L.length gs;
  (s, dv, bv) = Vector.Lin.mmul 6 6 nd (Vector.Lin.fromList (elasticity lam mu)) (Vector.Lin.fromList (bRows gs));
  _ = Vector.Lin.free dv; _ = Vector.Lin.free bv;
  chunks nd (Vector.Lin.toList s).

# integrals of every node's shape function over one face (axis d, side s) of a box cell
faceWeights : String -> (F64, F64, F64) -> Int -> Int -> List F64 .
faceWeights kind cell d s =
  (hx, hy, hz) = cell;
  g = gauss (points kind);
  side = F64.ofInt s;
  jac = if d == 0 then hy * hz / 4.0 else if d == 1 then hx * hz / 4.0 else hx * hy / 4.0;
  pts = L.concatMap (fn a -> (p, wp) = a; L.map (fn b -> (q, wq) = b;
          (if d == 0 then (side, p, q) else if d == 1 then (p, side, q) else (p, q, side), wp * wq * jac)) g) g;
  per = L.map (fn pt -> (xyz, w) = pt; (x, y, z) = xyz; L.map (fn sh -> (n, dx, dy, dz) = sh; n * w) (shapeAt kind x y z)) pts;
  L.fold (fn acc row -> L.zipWith (fn a b -> a + b) acc row) (L.repeat (L.length (refNodes kind)) 0.0) per.

# ---- problems ---------------------------------------------------------------------

region : (F64, F64, F64) -> (F64, F64, F64) -> (Int, Int, Int) -> { lo : (F64, F64, F64), hi : (F64, F64, F64), normal : (Int, Int, Int) } .
region lo hi normal = { lo = lo, hi = hi, normal = normal }.

# every cell of an nx x ny x nz grid
boxCells : Int -> Int -> Int -> List (Int, Int, Int) .
boxCells nx ny nz = L.concatMap (fn i -> L.concatMap (fn j -> L.map (fn k -> (i, j, k)) (upto nz)) (upto ny)) (upto nx).

cellKey : (Int, Int, Int) -> (Int, Int, Int) -> Int .
cellKey counts c = (nx, ny, nz) = counts; (i, j, k) = c; (i * ny + j) * nz + k.

latticeKey : (Int, Int, Int) -> (Int, Int, Int) -> Int .
latticeKey counts p = (nx, ny, nz) = counts; (a, b, c) = p; (a * (2 * ny + 1) + b) * (2 * nz + 1) + c.

latticeOfKey : (Int, Int, Int) -> Int -> (Int, Int, Int) .
latticeOfKey counts key = (nx, ny, nz) = counts; c = key % (2 * nz + 1); ab = key / (2 * nz + 1); (ab / (2 * ny + 1), ab % (2 * ny + 1), c).

position : (F64, F64, F64) -> (F64, F64, F64) -> (Int, Int, Int) -> (F64, F64, F64) .
position origin cell p =
  (ox, oy, oz) = origin; (hx, hy, hz) = cell; (a, b, c) = p;
  (ox + F64.ofInt a * hx / 2.0, oy + F64.ofInt b * hy / 2.0, oz + F64.ofInt c * hz / 2.0).

# the lattice point of each node of the cell (i, j, k), in local order
cellLattice : String -> (Int, Int, Int) -> List (Int, Int, Int) .
cellLattice kind c = (i, j, k) = c; L.map (fn r -> (a, b, d) = r; (2 * i + 1 + a, 2 * j + 1 + b, 2 * k + 1 + d)) (refNodes kind).

pick : Int -> (Int, Int, Int) -> Int .
pick d t = (a, b, c) = t; if d == 0 then a else if d == 1 then b else c.

inBox : { lo : (F64, F64, F64), hi : (F64, F64, F64), normal : (Int, Int, Int) } -> (F64, F64, F64) -> Bool .
inBox r p =
  (x, y, z) = p; (ax, ay, az) = r.lo; (bx, by, bz) = r.hi; e = 0.000000001;
  x >= ax - e and x <= bx + e and y >= ay - e and y <= by + e and z >= az - e and z <= bz + e.

# exterior faces of the active cells: (cell, axis, side)
exteriorFaces : (Int, Int, Int) -> M.SortedMap Int Bool -> List (Int, Int, Int) -> List ((Int, Int, Int), Int, Int) .
exteriorFaces counts active cells =
  L.concatMap (fn c -> L.filter (fn f -> (cc, d, s) = f; openFace counts active cc d s)
    [(c, 0, m1), (c, 0, 1), (c, 1, m1), (c, 1, 1), (c, 2, m1), (c, 2, 1)]) cells.

# the faces of a region, or why it cannot be used
selectFaces : String -> String -> (F64, F64, F64) -> (F64, F64, F64) -> List ((Int, Int, Int), Int, Int) -> { lo : (F64, F64, F64), hi : (F64, F64, F64), normal : (Int, Int, Int) } -> Result (List ((Int, Int, Int), Int, Int)) String .
selectFaces what kind origin cell faces r =
  inside = L.filter (fn f -> L.all (fn p -> inBox r (position origin cell p)) (faceLattice kind f)) faces;
  wrong = L.filter (fn f -> (c, d, s) = f; pick d r.normal != s or L.length (L.filter (fn e -> e != 0) [pick 0 r.normal, pick 1 r.normal, pick 2 r.normal]) != 1) inside;
  if inside == [] then Err "the {what} region selects no exterior face"
  else if wrong != [] then Err "the {what} region selects a face whose outward normal is not {r.normal}"
  else Ok inside.

# a face is exterior when the cell across it is outside the grid or inactive
openFace : (Int, Int, Int) -> M.SortedMap Int Bool -> (Int, Int, Int) -> Int -> Int -> Bool .
openFace counts active c d s =
  (i, j, k) = c;
  n = if d == 0 then (i + s, j, k) else if d == 1 then (i, j + s, k) else (i, j, k + s);
  (a, b, e) = n;
  (nx, ny, nz) = counts;
  a < 0 or b < 0 or e < 0 or a >= nx or b >= ny or e >= nz or not (M.getOr False (cellKey counts n) active).

# the lattice points of the nodes on one face of a cell
faceLattice : String -> ((Int, Int, Int), Int, Int) -> List (Int, Int, Int) .
faceLattice kind f = (c, d, s) = f; L.filter (fn p -> pick d p == 2 * pick d c + 1 + s) (cellLattice kind c).

# ---- assembly and solve -------------------------------------------------------------

# add one element row into the dense matrix row starting at `base` (-1 columns are clamped)
addRow : Int -> (gs : List Int | measure gs) -> List F64 -> Vector 1 F64 -> Vector 1 F64 .
addRow base gs row kmat = case gs of
    [] -> kmat
  | g :: gr -> (case row of
        [] -> kmat
      | v :: vr ->
          if g < 0 then addRow base gr vr kmat
          else
            (old, k2) = Vector.Lin.get (base + g) kmat;
            addRow base gr vr (Vector.Lin.set (base + g) (old + v) k2)).

addElement : Int -> List (List F64) -> Vector 1 F64 -> List Int -> Vector 1 F64 .
addElement n ke kmat gs = L.fold (fn acc rg -> (row, g) = rg; if g < 0 then acc else addRow (g * n) gs row acc) kmat (L.zip ke gs).

# Jacobi-preconditioned conjugate gradients on the dense n x n matrix k.
# Answers the iterations and the matrix, preconditioner, solution, residual and direction.
pcg : Int -> Int -> (rem : Int | measure rem) -> F64 -> F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> (Int, Vector 1 F64, Vector 1 F64, Vector 1 F64, Vector 1 F64, Vector 1 F64) .
pcg n it rem stop rz k dinv u r p | rem <= 0 = (it, k, dinv, u, r, p).
pcg n it rem stop rz k dinv u r p =
  (q, k2, p2) = Vector.Lin.mmul n n 1 k p;
  (pq, p3, q2) = dotV n p2 q;
  alpha = rz / pq;
  (pc, p4) = copyV n p3;
  u2 = Vector.Lin.Experimental.zipAdd u (Vector.Lin.Experimental.scale alpha pc);
  r2 = Vector.Lin.Experimental.zipSub r (Vector.Lin.Experimental.scale alpha q2);
  (rc, r3) = copyV n r2;
  (rr, r4, rc2) = dotV n r3 rc;
  _ = Vector.Lin.free rc2;
  if rr <= stop or rem <= 1 or not (finite rr) then
    (it + 1, k2, dinv, u2, r4, p4)
  else
    (dc, dinv2) = copyV n dinv;
    (rc3, r5) = copyV n r4;
    z = Vector.Lin.Experimental.zipMul dc rc3;
    (rzNext, r6, z2) = dotV n r5 z;
    p5 = Vector.Lin.Experimental.zipAdd z2 (Vector.Lin.Experimental.scale (rzNext / rz) p4);
    pcg n (it + 1) (rem - 1) stop rzNext k2 dinv2 u2 r6 p5.

# CG stops at this relative residual; a true residual above `accepted` is a failed solve.
tolerance : F64 .
tolerance = 0.000000000001.
accepted : F64 .
accepted = 0.0000000001.

# one PCG run from u with residual r = f - K u
pcgRun : Int -> Int -> F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> (Int, Vector 1 F64, Vector 1 F64, Vector 1 F64) .
pcgRun n limit stop k dinv u r =
  (dc, dinv2) = copyV n dinv;
  (rc, r1) = copyV n r;
  z0 = Vector.Lin.Experimental.zipMul dc rc;
  (rz0, r2, z1) = dotV n r1 z0;
  (it, k2, dinv3, u2, r3, p3) = pcg n 0 limit stop rz0 k dinv2 u r2 z1;
  _ = Vector.Lin.free r3; _ = Vector.Lin.free p3;
  (it, k2, dinv3, u2).

# f - K u and its squared norm
residualOf : Int -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> (F64, Vector 1 F64, Vector 1 F64, Vector 1 F64, Vector 1 F64) .
residualOf n k u f =
  (ku, k2, u2) = Vector.Lin.mmul n n 1 k u;
  (fc, f2) = copyV n f;
  r = Vector.Lin.Experimental.zipSub fc ku;
  (rc, r2) = copyV n r;
  (rr, r3, rc2) = dotV n r2 rc;
  _ = Vector.Lin.free rc2;
  (rr, r3, k2, u2, f2).

# per-node displacement triples from the free solution (nf free nodes, then clamped ones)
triples : (xs : List F64 | measure xs) -> List (F64, F64, F64) .
triples xs = case xs of
    a :: b :: c :: rest -> (a, b, c) :: triples rest
  | _ -> [].

# the displacements of an element's nodes, flattened
elementDisp : M.SortedMap Int (F64, F64, F64) -> List Int -> List F64 .
elementDisp disp nodes = L.concatMap (fn i -> (a, b, c) = M.getOr zero3 i disp; [a, b, c]) nodes.

addForce : M.SortedMap Int (F64, F64, F64) -> (Int, (F64, F64, F64)) -> M.SortedMap Int (F64, F64, F64) .
addForce m e = (i, f) = e; M.insert i (add3 (M.getOr zero3 i m) f) m.

# Solve a problem. Answers a record of results, or why the case cannot be solved.
solve : { kind : String, origin : (F64, F64, F64), cell : (F64, F64, F64), counts : (Int, Int, Int), cells : List (Int, Int, Int), young : F64, poisson : F64, force : (F64, F64, F64), support : { lo : (F64, F64, F64), hi : (F64, F64, F64), normal : (Int, Int, Int) }, load : { lo : (F64, F64, F64), hi : (F64, F64, F64), normal : (Int, Int, Int) }, stresses : Bool } -> Result { nodes : Int, dofs : Int, free : Int, iterations : Int, residual : F64, energy : F64, area : F64, volume : F64, average : (F64, F64, F64), work : F64, reaction : (F64, F64, F64), moment : (F64, F64, F64), disp : M.SortedMap Int (F64, F64, F64), stress : M.SortedMap Int (List F64), assembleMs : Int, solveMs : Int } String .
solve p =
  active = L.fold (fn m c -> M.insert (cellKey p.counts c) True m) (M.empty O.int) p.cells;
  faces = exteriorFaces p.counts active p.cells;
  case selectFaces "support" p.kind p.origin p.cell faces p.support of
      Err why -> Err why
    | Ok supportFaces -> (case selectFaces "load" p.kind p.origin p.cell faces p.load of
          Err why -> Err why
        | Ok loadFaces -> solveFaces p supportFaces loadFaces).

solveFaces : { kind : String, origin : (F64, F64, F64), cell : (F64, F64, F64), counts : (Int, Int, Int), cells : List (Int, Int, Int), young : F64, poisson : F64, force : (F64, F64, F64), support : { lo : (F64, F64, F64), hi : (F64, F64, F64), normal : (Int, Int, Int) }, load : { lo : (F64, F64, F64), hi : (F64, F64, F64), normal : (Int, Int, Int) }, stresses : Bool } -> List ((Int, Int, Int), Int, Int) -> List ((Int, Int, Int), Int, Int) -> Result { nodes : Int, dofs : Int, free : Int, iterations : Int, residual : F64, energy : F64, area : F64, volume : F64, average : (F64, F64, F64), work : F64, reaction : (F64, F64, F64), moment : (F64, F64, F64), disp : M.SortedMap Int (F64, F64, F64), stress : M.SortedMap Int (List F64), assembleMs : Int, solveMs : Int } String .
solveFaces p supportFaces loadFaces =
  t0 = Sys.uptimeMs Unit;
  kind = p.kind;
  counts = p.counts;
  keyOf q = latticeKey counts q;
  allKeys = L.fold (fn m c -> L.fold (fn m2 q -> M.insert (keyOf q) True m2) m (cellLattice kind c)) (M.empty O.int) p.cells;
  clamped = L.fold (fn m f -> L.fold (fn m2 q -> M.insert (keyOf q) True m2) m (faceLattice kind f)) (M.empty O.int) supportFaces;
  keys = M.keys allKeys;
  freeKeys = L.filter (fn k -> not (M.member k clamped)) keys;
  fixedKeys = L.filter (fn k -> M.member k clamped) keys;
  order = L.append freeKeys fixedKeys;
  index = L.fold (fn m e -> (i, k) = e; M.insert k i m) (M.empty O.int) (L.indexed order);
  nf = L.length freeKeys;
  nn = L.length order;
  n = 3 * nf;
  elems = L.map (fn c -> L.map (fn q -> M.getOr m1 (keyOf q) index) (cellLattice kind c)) p.cells;
  dofs = L.map (fn nodes -> L.concatMap (fn i -> if i < nf then [3 * i, 3 * i + 1, 3 * i + 2] else [m1, m1, m1]) nodes) elems;
  (lam, mu) = lame p.young p.poisson;
  ke = stiffness kind p.cell lam mu;
  (blank, za, zb) = Vector.Lin.mmul n 1 n (zeros n) (zeros n);
  _ = Vector.Lin.free za; _ = Vector.Lin.free zb;
  kmat = L.fold (fn acc gs -> addElement n ke acc gs) blank dofs;
  (diag, kmat2) = gatherV (L.map (fn i -> i * n + i) (upto n)) kmat;
  # consistent nodal shares of the load faces
  weights = L.fold (fn m f -> (c, d, s) = f;
      onFace = L.filter (fn e -> (q, w) = e; pick d q == 2 * pick d c + 1 + s) (L.zip (cellLattice kind c) (faceWeights kind p.cell d s));
      L.fold (fn m2 e -> (q, w) = e; i = M.getOr m1 (keyOf q) index; M.insert i (M.getOr 0.0 i m2 + w) m2) m onFace)
    (M.empty O.int) loadFaces;
  area = sumF (M.values weights);
  traction = scale3 (1.0 / area) p.force;
  loads = L.map (fn i -> (i, scale3 (M.getOr 0.0 i weights) traction)) (upto nn);
  fList = L.concatMap (fn e -> (i, f) = e; (a, b, c) = f; [a, b, c]) (L.take nf loads);
  t1 = Sys.uptimeMs Unit;
  fv = Vector.Lin.fromList fList;
  (fc, fv1) = copyV n fv;
  (bb, fv2, fcopy) = dotV n fv1 fc;
  _ = Vector.Lin.free fcopy;
  stop = bb * tolerance * tolerance;
  limit = 4 * n + 10;
  dinv = Vector.Lin.fromList (L.map (fn d -> 1.0 / d) diag);
  (r0, fv3) = copyV n fv2;
  (it1, kmat3, dinv2, u1) = pcgRun n limit stop kmat2 dinv (zeros n) r0;
  (rr1, res1, kmat4, u2, fv4) = residualOf n kmat3 u1 fv3;
  # one restart from the true residual removes the recursive residual's drift
  (it2, kmat5, dinv3, u3) = if rr1 > stop then pcgRun n limit stop kmat4 dinv2 u2 res1 else (_ = Vector.Lin.free res1; (0, kmat4, dinv2, u2));
  _ = Vector.Lin.free dinv3;
  (rr, res2, kmat6, u4, fv5) = residualOf n kmat5 u3 fv4;
  _ = Vector.Lin.free res2; _ = Vector.Lin.free fv5;
  (ku, kmat7, u5) = Vector.Lin.mmul n n 1 kmat6 u4;
  _ = Vector.Lin.free kmat7;
  (uKu, u6, ku2) = dotV n u5 ku;
  _ = Vector.Lin.free ku2;
  iters = it1 + it2;
  uList = Vector.Lin.toList u6;
  t2 = Sys.uptimeMs Unit;
  disp = L.fold (fn m e -> (i, t) = e; M.insert i t m) (M.empty O.int) (L.indexed (triples uList));
  avg = L.fold (fn acc e -> (i, w) = e; add3 acc (scale3 (w / area) (M.getOr zero3 i disp))) zero3 (M.entries weights);
  # support reactions: K u - f at the clamped nodes, from the element forces
  touching = L.filter (fn nodes -> L.any (fn i -> i >= nf) nodes) elems;
  forces = L.fold (fn m nodes ->
      fe = triples (L.map (fn row -> dotF row (elementDisp disp nodes)) ke);
      L.fold (fn m2 e -> (i, f) = e; if i >= nf then addForce m2 (i, f) else m2) m (L.zip nodes fe))
    (M.empty O.int) touching;
  reactions = L.map (fn e -> (i, f) = e; (i, sub3 f (scale3 (M.getOr 0.0 i weights) traction))) (M.entries forces);
  reaction = L.fold (fn acc e -> (i, f) = e; add3 acc f) zero3 reactions;
  fixedPos = M.fromList O.int (L.map (fn e -> (k, key) = e; (nf + k, position p.origin p.cell (latticeOfKey counts key))) (L.indexed fixedKeys));
  moment = L.fold (fn acc e -> (i, f) = e; add3 acc (cross3 (M.getOr zero3 i fixedPos) f)) zero3 reactions;
  sc = if p.stresses then centreStress kind p.cell lam mu else [];
  stress = if p.stresses then
      L.fold (fn m e -> (c, nodes) = e; ue = elementDisp disp nodes; M.insert (cellKey counts c) (L.map (fn row -> dotF row ue) sc) m)
        (M.empty O.int) (L.zip p.cells elems)
    else M.empty O.int;
  (hx, hy, hz) = p.cell;
  cellVolume = sumF (L.map (fn q -> (x, y, z, w) = q; w * hx * hy * hz / 8.0) (volumeRule (points kind)));
  byKey = L.fold (fn m e -> (key, i) = e; M.insert key (M.getOr zero3 i disp) m) (M.empty O.int) (L.zip order (upto nn));
  if not (finite rr) or not (finite uKu) or rr > bb * accepted * accepted then
    Err "the reference solve did not converge: relative residual {F64.str (F64.sqrt (rr / bb))} after {iters} iterations"
  else
    Ok { nodes = nn, dofs = 3 * nn, free = n, iterations = iters, residual = F64.sqrt (rr / bb), energy = 0.5 * uKu,
         area = area, volume = F64.ofInt (L.length p.cells) * cellVolume, average = avg,
         work = L.fold (fn acc e -> (i, f) = e; (a, b, c) = f; (x, y, z) = M.getOr zero3 i disp; acc + a * x + b * y + c * z) 0.0 loads,
         reaction = reaction, moment = moment, disp = byKey, stress = stress, assembleMs = t1 - t0, solveMs = t2 - t1 }.
