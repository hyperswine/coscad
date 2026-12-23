# Intent: hex8 linear elasticity of sliced deposited volume; lengths mm, forces N.
#
#   GLIDER_FEA_DIR=/tmp "$SOL" compare.sol DESIGN CELL_MM
#
# Reads $GLIDER_FEA_DIR/glider-DESIGN-body.gcode and -offsets, voxelises the
# deposited volume into CELL_MM bricks, and prints one JSON line. The solve is
# a matrix-free Jacobi-preconditioned conjugate gradient: every brick shares
# one 24x24 stiffness matrix scaled by its volume fraction, so K*p is a gather,
# one dense (bricks x 24) * (24 x 24) product and a scatter. It stops at a
# relative residual of 1e-10, so the result agrees with a direct sparse solve.
N = use "../../../lib/num".
J = use "std/jsondoc".
T = use "../../../lib/tools".

# ---- deposition -------------------------------------------------------------

env key fallback = case unwrap (Env.get key) of EnvMissing -> fallback | EnvText s -> s.

isMove line = if not (String.startsWith "G" line) then False else
  or (or (String.startsWith "G0 " line) (String.startsWith "G1 " line)) (or (String.startsWith "G2 " line) (String.startsWith "G3 " line)).

# Sol's number parser wants digits on both sides of the point; G-code writes
# E.8 and -.5, which Python's float() accepts.
padPoint t = if String.endsWith "." t then t + "0" else t.
normalNum t | String.startsWith "-." t = "-0" + padPoint (N.drop 1 t).
normalNum t | String.startsWith "." t = "0" + padPoint t.
normalNum t = padPoint t.
noValue = -1.0e300.
# Python: {k: float(v) for k, v in re.findall(r'([XYZE])(-?[\d.]+)', code)};
# G-code words are space separated, so each axis is " X" up to the next space.
axis : String -> String -> F64 .
axis key code =
  i = String.indexOf key code;
  if i < 0 then noValue else
    rest = N.drop (i + 2) code;
    e = String.indexOf " " rest;
    word = if e < 0 then rest else N.take e rest;
    case Try.parseF64 word of
      Ok v -> v
    | Err err -> (case Try.parseF64 (normalNum word) of Ok v -> v | Err err2 -> noValue).
fields : String -> (F64, F64, F64, F64) .
fields line =
  c = String.indexOf ";" line;
  code = if c < 0 then line else N.take c line;
  (axis " X" code, axis " Y" code, axis " Z" code, axis " E" code).
pick : F64 -> F64 -> F64 .
pick v old = if v == noValue then old else v.
ceil : F64 -> Int .
ceil x = 0 - Num.floor (0.0 - x).
sqrt2 = 1.4142135623730951.
volumeScale = N.pi * 0.765625.

# one chord split into n samples; each sample appends its key (i, j, k) to
# keys and its volume to vols (a Vec column keeps one number kind)
samples : Int -> Int -> F64 -> F64 -> F64 -> F64 -> Int -> F64 -> F64 -> F64 -> F64 -> (Vector 1 Int, Vector 1 F64) -> (Vector 1 Int, Vector 1 F64).
samples i0 n x y dx dy kz vol h ox oy v0 =
  (_, res) = Sys.loop (i0, v0) (fn st ->
    (i, v) = st;
    if i >= n then (False, (i, v)) else
      t = (F64.ofInt i + 0.5) / F64.ofInt n;
      a = x + t * dx - 128.0 + ox;
      b = y + t * dy - 128.0 + oy;
      ka = Num.floor (((a + b) / sqrt2) / h);
      kb = Num.floor (((b - a) / sqrt2) / h);
      (keys, vols) = v;
      (True, (i + 1, (Vector.Lin.push kz (Vector.Lin.push kb (Vector.Lin.push ka keys)), Vector.Lin.push vol vols))));
  res.

# state: (active, x, y, z, samples)
step : F64 -> F64 -> F64 -> (Bool, F64, F64, F64, (Vector 1 Int, Vector 1 F64)) -> String -> (Bool, F64, F64, F64, (Vector 1 Int, Vector 1 F64)).
step h ox oy st line =
  (active0, x, y, z, v) = st;
  active1 = if String.startsWith "; OBJECT_ID:" line then True else active0;
  active = if String.startsWith "; FEATURE: Custom" line then False else active1;
  if not (isMove line) then (active, x, y, z, v) else
    (fx, fy, fz, fe) = fields line;
    xx = pick fx x; yy = pick fy y; zz = pick fz z;
    e = pick fe 0.0;
    if and (and active (e > 0.0)) (or (xx != x) (yy != y)) then
      n = Numeric.max 1 (ceil (N.hypot (xx - x) (yy - y) / (h * 0.33)));
      vol = (e * volumeScale) / F64.ofInt n;
      kz = Num.floor ((zz - 0.1) / h);
      (active, xx, yy, zz, samples 0 n x y (xx - x) (yy - y) kz vol h ox oy v)
    else (active, xx, yy, zz, v).

realOf : J.Json -> Result F64 String .
realOf j = T.realOf j.
deposition : String -> String -> F64 -> (Vector 1 Int, Vector 1 F64).
deposition folder name h =
  offsets = unwrap (J.items (unwrap (J.parse (readPath "{folder}/glider-{name}-offsets"))));
  ox = unwrap (realOf (offsets ! 0));
  oy = unwrap (realOf (offsets ! 1));
  lines = String.lines (readPath "{folder}/glider-{name}-body.gcode");
  (a, x, y, z, v) = List.fold (step h ox oy) (False, 0.0, 0.0, 0.0, (Vector.Lin.new Unit, Vector.Lin.new Unit)) lines;
  v.


# ---- mesh -------------------------------------------------------------------

# larger than any cell index
big = 1000000000000000.
# bounds of the sample keys, as (min a, max a, min b, max b, min c, max c)
bounds : Int -> Int -> (Int, Int, Int, Int, Int, Int) -> Vector 1 Int -> ((Int, Int, Int, Int, Int, Int), Vector 1 Int).
bounds i0 n acc0 v0 =
  (_, acc, v) = Sys.loop (i0, acc0, v0) (fn st ->
    (i, acc, v) = st;
    if i >= n then (False, (i, acc, v)) else
      (a, v1) = Vector.Lin.get i v; (b, v2) = Vector.Lin.get (i + 1) v1; (c, v3) = Vector.Lin.get (i + 2) v2;
      (a0, a1, b0, b1, c0, c1) = acc;
      (True, (i + 3, (Numeric.min a a0, Numeric.max a a1, Numeric.min b b0, Numeric.max b b1, Numeric.min c c0, Numeric.max c c1), v3)));
  (acc, v).

zeros : Int -> Vector 1 F64 .
zeros n = Vector.Lin.map (fn i -> 0.0) (Vector.Lin.range 1 n).

# accumulate sample volumes into the dense cell grid, in sample order
accumulate : Int -> Int -> Int -> Int -> Int -> Int -> Int -> Vector 1 Int -> Vector 1 F64 -> Vector 1 F64 -> (Vector 1 Int, Vector 1 F64, Vector 1 F64).
accumulate i0 n a0 b0 c0 nb nc v0 ws0 cells0 =
  (_, v, ws, cells) = Sys.loop (i0, v0, ws0, cells0) (fn st ->
    (i, v, ws, cells) = st;
    if i >= n then (False, (i, v, ws, cells)) else
      (a, v1) = Vector.Lin.get (3 * i) v; (b, v2) = Vector.Lin.get (3 * i + 1) v1; (c, v3) = Vector.Lin.get (3 * i + 2) v2; (w, ws2) = Vector.Lin.get i ws;
      k = ((a - a0) * nb + (b - b0)) * nc + (c - c0);
      (old, cells2) = Vector.Lin.get k cells;
      (True, (i + 1, v3, ws2, Vector.Lin.set k (old + w) cells2)));
  (v, ws, cells).

# occupied cells in ascending dense order, as (cell index, volume)
occupied : (k : Int | measure k) -> List (Int, F64) -> Vector 1 F64 -> (List (Int, F64), Vector 1 F64).
occupied k acc cells | k < 0 = (acc, cells).
occupied k acc cells =
  (w, c2) = Vector.Lin.get k cells;
  occupied (k - 1) (if w > 0.0 then (k, w) :: acc else acc) c2.

# Bricks on a dense node grid: node (i, j, k) of the bounding box is
# (i * nj + j) * nk + k, with three DOFs from 3 * node. Nodes no brick touches
# stay in the vectors with a zero mask, so a corner's DOF is base + offset.
fmin : F64 -> F64 -> F64 .
fmin a b = N.fminFirst a b.
fmax : F64 -> F64 -> F64 .
fmax a b = N.fmaxFirst a b.
mesh : String -> String -> F64 -> {a0 : Int, b0 : Int, c0 : Int, ni : Int, nj : Int, nk : Int, bricks : List {base : Int, frac : F64, ca : Int, cb : Int, cc : Int}}.
mesh folder name h =
  (v, ws) = deposition folder name h;
  (ns3, v1) = Vector.Lin.len v;
  ns = ns3 / 3;
  ((a0, a1, b0, b1, c0, c1), v2) = bounds 0 ns3 (big, 0 - big, big, 0 - big, big, 0 - big) v1;
  na = a1 - a0 + 1; nb = b1 - b0 + 1; nc = c1 - c0 + 1;
  (v3, ws2, cells) = accumulate 0 ns a0 b0 c0 nb nc v2 ws (zeros (na * nb * nc));
  u1 = Vector.Lin.free v3; u0 = Vector.Lin.free ws2;
  (occ, cells2) = occupied (na * nb * nc - 1) [] cells;
  u2 = Vector.Lin.free cells2;
  nj = nb + 1; nk = nc + 1;
  cube = h * h * h;
  bricks = List.map (fn kw -> (k, w) = kw;
    i = k / (nb * nc); j = (k / nc) % nb; l = k % nc;
    {base = (i * nj + j) * nk + l, frac = fmin 1.0 (w / cube),
     ca = a0 + i, cb = b0 + j, cc = c0 + l}) occ;
  {a0 = a0, b0 = b0, c0 = c0, ni = na + 1, nj = nj, nk = nk, bricks = bricks}.

# ---- element ----------------------------------------------------------------

youngs = 2500.0.
poisson = 0.35.
shear = youngs / (2.0 * (1.0 + poisson)).
lame = (2.0 * shear * poisson) / (1.0 - 2.0 * poisson).
dEntry : Int -> Int -> F64 .
dEntry r t | and (r < 3) (t < 3) = if r == t then lame + 2.0 * shear else lame.
dEntry r t = if r == t then shear else 0.0.
dRows = List.map (fn r -> List.map (fn t -> dEntry r t) (List.range 0 5)) (List.range 0 5).
sgn q d = 2 * ((q / d) % 2) - 1.
signs = List.map (fn q -> [sgn q 1, sgn q 2, sgn q 4]) (List.range 0 7).
pairs = [(0, 0), (1, 1), (2, 2), (0, 1), (1, 2), (0, 2)].

# shape-function gradients at x, grad i q, as in the NumPy original
gradAt : F64 -> List F64 -> Int -> Int -> F64 .
gradAt h x i q =
  s = signs ! q;
  others = List.filter (fn j -> j != i) [0, 1, 2];
  prod = List.fold (fn acc j -> acc * (1.0 + F64.ofInt (s ! j) * (x ! j))) 1.0 others;
  (F64.ofInt (s ! i) * prod) / (4.0 * h).
bEntry : F64 -> List F64 -> Int -> Int -> F64 .
bEntry h x row col =
  (i, j) = pairs ! row;
  q = col / 3; c = col % 3;
  if c == i then gradAt h x j q else if and (i != j) (c == j) then gradAt h x i q else 0.0.
strain : F64 -> List F64 -> List (List F64) .
strain h x = List.map (fn row -> List.map (fn col -> bEntry h x row col) (List.range 0 23)) (List.range 0 5).
dot : List F64 -> List F64 -> F64 .
dot xs ys = List.fold (fn acc p -> (a, b) = p; acc + a * b) 0.0 (List.zip xs ys).
column rows c = List.map (fn row -> row ! c) rows.
transpose rows = List.map (fn c -> column rows c) (List.range 0 (List.len (rows ! 0) - 1)).

# K = sum over the 2x2x2 Gauss points of B^T D B (h/2)^3, row-major 24x24
stiffness : F64 -> List (List F64) .
stiffness h =
  w = N.pow (h / 2.0) 3.0;
  r3 = Num.sqrt 3.0;
  per = List.map (fn s ->
    b = strain h (List.map (fn si -> F64.ofInt si / r3) s);
    bt = transpose b;
    db = List.map (fn drow -> List.map (fn col -> dot drow col) (transpose b)) dRows;
    dbt = transpose db;
    List.map (fn brow -> List.map (fn col -> dot brow col * w) dbt) bt) signs;
  List.map (fn r -> List.map (fn c -> List.fold (fn acc m -> acc + (m ! r) ! c) 0.0 per) (List.range 0 23)) (List.range 0 23).

# ---- matrix-free operator ---------------------------------------------------

# Vec arithmetic consumes its operands; Vector.Lin.mmul threads them back, so a
# 1-column product by [1.0] copies a vector and a 1xN by Nx1 product dots two.
copy : Int -> Vector 1 F64 -> (Vector 1 F64, Vector 1 F64) .
copy n v =
  (c, v2, one) = Vector.Lin.mmul n 1 1 v (Vector.Lin.fromList [1.0]);
  u = Vector.Lin.free one;
  (c, v2).
inner : Int -> Vector 1 F64 -> Vector 1 F64 -> (F64, Vector 1 F64, Vector 1 F64) .
inner n a b =
  (r, a2, b2) = Vector.Lin.mmul 1 n 1 a b;
  (d, r2) = Vector.Lin.get 0 r;
  u = Vector.Lin.free r2;
  (d, a2, b2).

# The brick column (24 values per brick, brick-major) and the node vectors are
# linked by incidence lists: k = 8 * brick + corner owns column entries
# 3k..3k+2. Each used node carries (its first DOF, [3k ...]); gathering reads a
# node once and writes it to every brick corner, scattering sums the corners
# of a node and writes it once.
setInc : (incs : List Int | measure incs) -> F64 -> F64 -> F64 -> Vector 1 F64 -> Vector 1 F64.
setInc incs x y z pe = case incs of
    [] -> pe
  | i :: rest -> setInc rest x y z (Vector.Lin.set (i + 2) z (Vector.Lin.set (i + 1) y (Vector.Lin.set i x pe))).
gatherNodes : (nodes : List (Int, List Int) | measure nodes) -> Vector 1 F64 -> Vector 1 F64 -> (Vector 1 F64, Vector 1 F64).
gatherNodes nodes p pe = case nodes of
    [] -> (p, pe)
  | (d, incs) :: rest ->
      (x, p1) = Vector.Lin.get d p; (y, p2) = Vector.Lin.get (d + 1) p1; (z, p3) = Vector.Lin.get (d + 2) p2;
      gatherNodes rest p3 (setInc incs x y z pe).
sumInc : (incs : List Int | measure incs) -> F64 -> F64 -> F64 -> Vector 1 F64 -> (F64, F64, F64, Vector 1 F64).
sumInc incs x y z qe = case incs of
    [] -> (x, y, z, qe)
  | i :: rest ->
      (a, q1) = Vector.Lin.get i qe; (b, q2) = Vector.Lin.get (i + 1) q1; (c, q3) = Vector.Lin.get (i + 2) q2;
      sumInc rest (x + a) (y + b) (z + c) q3.
scatterNodes : (nodes : List (Int, List Int) | measure nodes) -> Vector 1 F64 -> Vector 1 F64 -> (Vector 1 F64, Vector 1 F64).
scatterNodes nodes qe q = case nodes of
    [] -> (qe, q)
  | (d, incs) :: rest ->
      (x, y, z, qe2) = sumInc incs 0.0 0.0 0.0 qe;
      scatterNodes rest qe2 (Vector.Lin.set (d + 2) z (Vector.Lin.set (d + 1) y (Vector.Lin.set d x q))).

# incidence lists: k = 8 * brick + corner has brick-column base 3k; link each
# k into a per-node chain (head per node, next per k), then read the chains
# out as (first DOF of the node, [3k ...]) in ascending node order
linkBricks : (bases : List Int | measure bases) -> List Int -> Int -> Vector 1 Int -> Vector 1 Int -> (Vector 1 Int, Vector 1 Int).
linkBricks bases offs k head next = case bases of
    [] -> (head, next)
  | d :: rest ->
      (head2, next2) = linkCorners d offs k head next;
      linkBricks rest offs (k + 8) head2 next2.
linkCorners : Int -> (offs : List Int | measure offs) -> Int -> Vector 1 Int -> Vector 1 Int -> (Vector 1 Int, Vector 1 Int).
linkCorners d offs k head next = case offs of
    [] -> (head, next)
  | o :: rest ->
      nd = (d + o) / 3;
      (h, head2) = Vector.Lin.get nd head;
      linkCorners d rest (k + 1) (Vector.Lin.set nd k head2) (Vector.Lin.set k h next).
chain : Int -> List Int -> Vector 1 Int -> (List Int, Vector 1 Int).
chain k0 acc0 next0 =
  (_, acc, next) = Sys.loop (k0, acc0, next0) (fn st ->
    (k, acc, next) = st;
    if k < 0 then (False, (k, acc, next)) else
      (k2, next2) = Vector.Lin.get k next;
      (True, (k2, 3 * k :: acc, next2)));
  (acc, next).
freeBoth a b x = u1 = Vector.Lin.free a; u2 = Vector.Lin.free b; x.
readChains : (nd : Int | measure nd) -> List (Int, List Int) -> Vector 1 Int -> Vector 1 Int -> List (Int, List Int).
readChains nd acc head next | nd < 0 = freeBoth head next acc.
readChains nd acc head next =
  (k, head2) = Vector.Lin.get nd head;
  if k < 0 then readChains (nd - 1) acc head2 next else
    (incs, next2) = chain k [] next;
    readChains (nd - 1) ((3 * nd, incs) :: acc) head2 next2.
incidence : List Int -> List Int -> Int -> List (Int, List Int).
incidence bases offs nodes =
  nb = List.len bases;
  (head, next) = linkBricks bases offs 0 (Vector.Lin.map (fn i -> 0 - 1) (Vector.Lin.range 1 nodes)) (Vector.Lin.map (fn i -> 0 - 1) (Vector.Lin.range 1 (8 * nb)));
  readChains (nodes - 1) [] head next.

# q = K p over all bricks; p is consumed, the stiffness and the per-entry brick
# fractions thread back
applyK : {n : Int, bricks : Int, nodes : List (Int, List Int)} -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> (Vector 1 F64, Vector 1 F64, Vector 1 F64).
applyK op p k fr =
  (fz, fr2) = copy (24 * op.bricks) fr;
  (p2, pe) = gatherNodes op.nodes p (Vector.Lin.Experimental.scale 0.0 fz);
  q0 = Vector.Lin.Experimental.scale 0.0 p2;
  (qe, pe2, k2) = Vector.Lin.mmul op.bricks 24 24 pe k;
  u = Vector.Lin.free pe2;
  (fc, fr3) = copy (24 * op.bricks) fr2;
  (qe2, q) = scatterNodes op.nodes (Vector.Lin.Experimental.zipMul qe fc) q0;
  u2 = Vector.Lin.free qe2;
  (q, k2, fr3).

# Jacobi-preconditioned conjugate gradient on the masked (free) DOFs.
# Exact arithmetic converges within one step per free DOF, so running past
# that means the system is singular or badly conditioned: refuse it.
cgGo : (rem : Int | measure rem) -> {n : Int, bricks : Int, nodes : List (Int, List Int)} -> Int -> F64 -> Int -> F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> (Vector 1 F64, Int).
cgGo rem op lim tol it rz x r p rr k fr inv mask | rr <= tol =
  u1 = Vector.Lin.free r; u2 = Vector.Lin.free p; u3 = Vector.Lin.free k; u4 = Vector.Lin.free fr; u5 = Vector.Lin.free inv; u6 = Vector.Lin.free mask;
  (x, it).
cgGo rem op lim tol it rz x r p rr k fr inv mask | rem <= 0 =
  error "compare: conjugate gradient did not converge in {lim} iterations (relative residual {N.repr (Num.sqrt rr)})".
cgGo rem op lim tol it rz x r p rr k fr inv mask =
  n = op.n;
  (pc, p1) = copy n p;
  (q0, k2, fr2) = applyK op pc k fr;
  (mc, mask2) = copy n mask;
  q = Vector.Lin.Experimental.zipMul q0 mc;
  (pq, p2, q2) = inner n p1 q;
  alpha = rz / pq;
  (pc2, p3) = copy n p2;
  x2 = Vector.Lin.Experimental.zipAdd x (Vector.Lin.Experimental.scale alpha pc2);
  r2 = Vector.Lin.Experimental.zipSub r (Vector.Lin.Experimental.scale alpha q2);
  (rc, r3) = copy n r2;
  (rr2, r4, rc2) = inner n r3 rc;
  u = Vector.Lin.free rc2;
  (rc3, r5) = copy n r4;
  (ic, inv2) = copy n inv;
  z = Vector.Lin.Experimental.zipMul rc3 ic;
  (rz2, r6, z2) = inner n r5 z;
  p4 = Vector.Lin.Experimental.zipAdd z2 (Vector.Lin.Experimental.scale (rz2 / rz) p3);
  cgGo (rem - 1) op lim tol (it + 1) rz2 x2 r6 p4 rr2 k2 fr2 inv2 mask2.
cg : {n : Int, bricks : Int, nodes : List (Int, List Int)} -> Int -> F64 -> Int -> F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> (Vector 1 F64, Int).
cg op lim tol it rz x r p rr k fr inv mask = cgGo (lim - it + 1) op lim tol it rz x r p rr k fr inv mask.

# ---- fixture, solve, report -------------------------------------------------

stations = [26.4, 74.4].
inPatch : F64 -> F64 -> F64 -> F64 -> F64 -> Bool .
inPatch h x y z station = and (and (and (x >= 9.0) (x <= 21.0)) (N.abs (y - station) <= 5.0))
                              (N.abs (z - (44.0 + 0.105 * x - 0.0437 * y)) <= h * 0.75).

# the used nodes: (first DOFs of the free ones, the two load patches' nodes)
nodePass : {h : F64, a0 : Int, b0 : Int, c0 : Int, nj : Int, nk : Int} -> (nodes : List (Int, List Int) | measure nodes) -> (List Int, List Int, List Int) -> (List Int, List Int, List Int).
nodePass g nodes acc = case nodes of
    [] -> acc
  | (d, incs) :: rest ->
      (free, p1, p2) = acc;
      nd = d / 3;
      i = nd / (g.nj * g.nk); j = (nd / g.nk) % g.nj; l = nd % g.nk;
      x = F64.ofInt (g.a0 + i) * g.h; y = F64.ofInt (g.b0 + j) * g.h; z = F64.ofInt (g.c0 + l) * g.h;
      f2 = if and (y >= 165.0) (y <= 175.0) then free else d :: free;
      q1 = if inPatch g.h x y z 26.4 then nd :: p1 else p1;
      q2 = if inPatch g.h x y z 74.4 then nd :: p2 else p2;
      nodePass g rest (f2, q1, q2).

# mask (1 on free DOFs) and inverse diagonal (0 off them)
freeVectors : (free : List Int | measure free) -> Vector 1 F64 -> Vector 1 F64 -> Vector 1 F64 -> (Vector 1 F64, Vector 1 F64, Vector 1 F64).
freeVectors free diag mask inv = case free of
    [] -> (diag, mask, inv)
  | d :: rest ->
      (a, d1) = Vector.Lin.get d diag; (b, d2) = Vector.Lin.get (d + 1) d1; (c, d3) = Vector.Lin.get (d + 2) d2;
      m = Vector.Lin.set (d + 2) 1.0 (Vector.Lin.set (d + 1) 1.0 (Vector.Lin.set d 1.0 mask));
      freeVectors rest d3 m (Vector.Lin.set (d + 2) (1.0 / c) (Vector.Lin.set (d + 1) (1.0 / b) (Vector.Lin.set d (1.0 / a) inv))).

addLoad : (nodes : List Int | measure nodes) -> F64 -> Vector 1 F64 -> Vector 1 F64.
addLoad nodes f v = case nodes of
    [] -> v
  | nd :: rest -> (old, v2) = Vector.Lin.get (3 * nd + 2) v; addLoad rest f (Vector.Lin.set (3 * nd + 2) (old + f) v2).

sumZ : (nodes : List Int | measure nodes) -> F64 -> Vector 1 F64 -> (F64, Vector 1 F64).
sumZ nodes acc v = case nodes of
    [] -> (acc, v)
  | nd :: rest -> (w, v2) = Vector.Lin.get (3 * nd + 2) v; sumZ rest (acc + w) v2.

vonMises : (F64, F64, F64, F64, F64, F64) -> F64 .
vonMises s = (a, b, c, d, e, f) = s;
  Num.sqrt (((a - b) * (a - b) + (b - c) * (b - c) + (c - a) * (c - a)) / 2.0 + 3.0 * (d * d + e * e + f * f)).
chunks6 : (xs : List F64 | measure xs) -> List (F64, F64, F64, F64, F64, F64).
chunks6 xs = case xs of
    a :: b :: c :: d :: e :: f :: rest -> (a, b, c, d, e, f) :: chunks6 rest
  | _ -> [].
peak : String -> List F64 -> F64 .
peak name xs = if List.len xs == 0 then error "compare: no bricks in the {name} zone" else List.fold fmax (xs ! 0) xs.

solve : String -> String -> F64 -> String.
solve folder name h =
  m = mesh folder name h;
  bricks = m.bricks;
  nb = List.len bricks;
  n = 3 * m.ni * m.nj * m.nk;
  offs = List.map (fn s -> 3 * ((((s ! 0) + 1) / 2) * m.nj * m.nk + (((s ! 1) + 1) / 2) * m.nk + ((s ! 2) + 1) / 2)) signs;
  nodes = incidence (List.map (fn b -> 3 * b.base) bricks) offs (n / 3);
  ke = stiffness h;
  kdiag = List.map (fn l -> (ke ! l) ! l) (List.range 0 23);
  # one value per brick column entry, in brick order (List.concat is quadratic)
  per f = Vector.Lin.fromList (List.rev (List.fold (fn acc b -> List.fold (fn a x -> x :: a) acc (f b)) [] bricks));
  (dq, diag) = scatterNodes nodes (per (fn b -> List.map (fn kl -> b.frac * kl) kdiag)) (zeros n);
  u0 = Vector.Lin.free dq;
  g = {h = h, a0 = m.a0, b0 = m.b0, c0 = m.c0, nj = m.nj, nk = m.nk};
  (free, p1, p2) = nodePass g nodes ([], [], []);
  u1 = if or (p1 == []) (p2 == []) then error "compare: a load patch has no nodes" else Unit;
  (diag2, mask, inv) = freeVectors free diag (zeros n) (zeros n);
  u2 = Vector.Lin.free diag2;
  f = addLoad p2 (0.5 / F64.ofInt (List.len p2)) (addLoad p1 (0.5 / F64.ofInt (List.len p1)) (zeros n));
  (mc, mask2) = copy n mask;
  b = Vector.Lin.Experimental.zipMul f mc;
  (bc, b2) = copy n b;
  (bb, b3, bc2) = inner n b2 bc;
  u3 = Vector.Lin.free bc2;
  (ic, inv2) = copy n inv;
  (rc, r) = copy n b3;
  z = Vector.Lin.Experimental.zipMul rc ic;
  (rz, r2, z2) = inner n r z;
  op = {n = n, bricks = nb, nodes = nodes};
  (u, iters) = cg op (3 * List.len free) (1.0e-20 * bb) 0 rz (zeros n) r2 z2 bb (Vector.Lin.fromList (List.concat ke)) (per (fn b -> List.map (fn l -> b.frac) kdiag)) inv2 mask2;
  (t1, uA) = sumZ p1 0.0 u;
  (t2, uB) = sumZ p2 0.0 uA;
  (uC, ue) = gatherNodes nodes uB (zeros (24 * nb));
  u2 = Vector.Lin.free uC;
  b0t = Vector.Lin.fromList (List.concat (transpose (strain h [0.0, 0.0, 0.0])));
  (se, ue2, b0t2) = Vector.Lin.mmul nb 24 6 ue b0t;
  u3 = Vector.Lin.free ue2; u4 = Vector.Lin.free b0t2;
  (st, se2, dv) = Vector.Lin.mmul nb 6 6 se (Vector.Lin.fromList (List.concat dRows));
  u5 = Vector.Lin.free se2; u6 = Vector.Lin.free dv;
  vm = List.map vonMises (chunks6 (Vector.Lin.toList st));
  rows = List.map (fn pr -> (bk, s) = pr; {y = (F64.ofInt bk.cb + 0.5) * h, z = (F64.ofInt bk.cc + 0.5) * h, vm = s}) (List.zip bricks vm);
  zone k = List.map (fn r -> r.vm) (List.filter (fn r -> and (N.abs (r.y - k) < 11.0) (r.z > 20.0)) rows);
  body = List.map (fn r -> r.vm) (List.filter (fn r -> and (r.y > 0.0) (r.y < 160.0)) rows);
  travel = [t1 / F64.ofInt (List.len p1), t2 / F64.ofInt (List.len p2)];
  pads = [peak "front saddle" (zone (stations ! 0)), peak "rear saddle" (zone (stations ! 1))];
  list xs = "[" + String.join ", " (List.map N.repr xs) + "]";
  "\{\"mesh_mm\": {N.repr h}, \"n_elements\": {nb}, \"pad_travel_mm\": {list travel}, \"pad_peak_MPa\": {list pads}, \"body_peak_MPa\": {N.repr (peak "body" body)}\}".

usage = "usage: GLIDER_FEA_DIR=DIR compare.sol DESIGN CELL_MM".
run : List String -> Unit.
run argv = case argv of
    [name, cell] -> (case Try.parseF64 (normalNum cell) of
        Ok h -> if h > 0.0 then print (solve (env "GLIDER_FEA_DIR" "/tmp") name h) else error usage
      | Err e -> error usage)
  | _ -> error usage.
> run (args Unit).
