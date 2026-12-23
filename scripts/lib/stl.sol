# STL meshes for the repository scripts: read ASCII (as coscad writes it) or binary STL,
# measure, translate and write binary STL. A facet is a list of 12 numbers:
# normal, then the three corners, [nx, ny, nz, ax, ay, az, bx, by, bz, cx, cy, cz].
N = use "../../models/lib/num".
M = use "std/sortedmap".
O = use "std/order".

# List.concat is slow on long lists in Sol 0.18; this is linear.
flatten : List (List a) -> List a .
flatten xss = List.rev (List.fold (fn acc xs -> List.fold (fn r x -> x :: r) acc xs) [] xss).

fmin : F64 -> F64 -> F64 .
fmin a b = N.fmin a b.
fmax : F64 -> F64 -> F64 .
fmax a b = N.fmax a b.

# ---------------------------------------------------------------- reading
# The numbers after each "normal" and "vertex" keyword, in file order.
asciiNumbers : String -> List F64 .
asciiNumbers text =
  step = fn acc word -> (want, xs) = acc;
    if word == "normal" or word == "vertex" then (3, xs)
    else if want > 0 then (want - 1, unwrap (Try.parseF64 word) :: xs)
    else (0, xs);
  (left, rev) = List.fold step (0, []) (String.words text);
  List.rev rev.
# Twelve numbers to a facet, in order.
groups : List F64 -> List (List F64) .
groups xs =
  (current, done) = List.fold (fn acc x -> (cur, out) = acc;
    next = x :: cur;
    if List.len next == 12 then ([], List.rev next :: out) else (next, out)) ([], []) xs;
  if List.len current != 0 then error "STL: a facet is incomplete" else List.rev done.
ascii : String -> List (List F64) .
ascii text = groups (asciiNumbers text).

u32 : Bytes -> Int -> Int .
u32 b off = case Bytes.u32le off b of Some n -> n | None -> error "STL: truncated binary file".
f32At : Bytes -> Int -> F64 .
f32At b off = F64.ofF32 (f32frombits (u32 b off)).
binary : Bytes -> List (List F64) .
binary b =
  count = u32 b 80;
  if count == 0 then [] else
  List.map (fn i -> base = 84 + 50 * i;
    List.map (fn k -> f32At b (base + 4 * k)) (List.range 0 11)) (List.range 0 (count - 1)).

# Binary when the size matches the facet count in the header, as trimesh decides; otherwise text.
isBinary : Bytes -> Bool .
isBinary b = Bytes.len b >= 84 and (case Bytes.u32le 80 b of Some n -> Bytes.len b == 84 + 50 * n | None -> False).
parse : Bytes -> List (List F64) .
parse b = if isBinary b then binary b else ascii (unwrap (Utf8.decode b)).
load : String -> List (List F64) .
load path = parse (unwrap (readBytes path)).

# ---------------------------------------------------------------- geometry
corners : List F64 -> List (List F64) .
corners f = [List.take 3 (List.drop 3 f), List.take 3 (List.drop 6 f), List.drop 9 f].
normalOf : List F64 -> List F64 .
normalOf f = List.take 3 f.
cross : List F64 -> List F64 -> List F64 .
cross a b = [(a ! 1) * (b ! 2) - (a ! 2) * (b ! 1), (a ! 2) * (b ! 0) - (a ! 0) * (b ! 2), (a ! 0) * (b ! 1) - (a ! 1) * (b ! 0)].
sub : List F64 -> List F64 -> List F64 .
sub a b = [(a ! 0) - (b ! 0), (a ! 1) - (b ! 1), (a ! 2) - (b ! 2)].
dot : List F64 -> List F64 -> F64 .
dot a b = (a ! 0) * (b ! 0) + (a ! 1) * (b ! 1) + (a ! 2) * (b ! 2).
# The unit normal from the winding, or zero for a degenerate facet.
computedNormal : List F64 -> List F64 .
computedNormal f = cs = corners f;
  c = cross (sub (cs ! 1) (cs ! 0)) (sub (cs ! 2) (cs ! 0));
  n = Num.sqrt (dot c c);
  if n > 1.0e-12 then List.map (fn v -> v / n) c else [0.0, 0.0, 0.0].
close : F64 -> F64 -> Bool .
close a b = N.abs (a - b) <= 1.0e-8 + 1.0e-5 * N.abs b.
# trimesh keeps the file's normals when its first 20 agree with the winding, otherwise it
# computes them all; the same rule here.
normals : List (List F64) -> List (List F64) .
normals fs =
  given = List.map normalOf fs;
  first = List.take 20 fs;
  agree = List.all (fn f -> List.all (fn k -> close ((computedNormal f) ! k) ((normalOf f) ! k)) [0, 1, 2]) first;
  spread = List.fold (fn acc n -> (lo, hi) = acc; (List.fold fmin lo n, List.fold fmax hi n)) (0.0, 0.0) given;
  (lo, hi) = spread;
  if agree and hi - lo >= 1.0e-8 then given else List.map computedNormal fs.

# [x0, y0, z0, x1, y1, z1]
bounds : List (List F64) -> List F64 .
bounds fs =
  pts = flatten (List.map corners fs);
  p0 = pts ! 0;
  List.fold (fn acc p -> [fmin (acc ! 0) (p ! 0), fmin (acc ! 1) (p ! 1), fmin (acc ! 2) (p ! 2),
                          fmax (acc ! 3) (p ! 0), fmax (acc ! 4) (p ! 1), fmax (acc ! 5) (p ! 2)])
    [p0 ! 0, p0 ! 1, p0 ! 2, p0 ! 0, p0 ! 1, p0 ! 2] pts.
translate : List F64 -> List (List F64) -> List (List F64) .
translate d fs = List.map (fn f ->
  List.take 3 f + flatten (List.map (fn p -> [(p ! 0) + (d ! 0), (p ! 1) + (d ! 1), (p ! 2) + (d ! 2)]) (corners f))) fs.
# Signed volume by the divergence theorem (positive for an outward-wound closed mesh).
volume : List (List F64) -> F64 .
volume fs = List.fold (fn acc f -> cs = corners f; acc + dot (cs ! 0) (cross (cs ! 1) (cs ! 2)) / 6.0) 0.0 fs.

# ---------------------------------------------------------------- topology
# Corners merged as trimesh merges them: equal after rounding to 8 decimals.
vertexKey : List F64 -> String .
vertexKey p = String.join " " (List.map (fn v -> str (Num.round (v * 100000000.0))) p).
edgeKey : String -> String -> String .
edgeKey a b = if a < b then a + "|" + b else b + "|" + a.
facetEdges : List F64 -> List String .
facetEdges f = ks = List.map vertexKey (corners f);
  [edgeKey (ks ! 0) (ks ! 1), edgeKey (ks ! 1) (ks ! 2), edgeKey (ks ! 2) (ks ! 0)].
# Every edge is shared by exactly two facets.
watertight : List (List F64) -> Bool .
watertight fs =
  counts = List.fold (fn m e -> M.insertWith (fn a b -> a + b) e 1 m) (M.empty O.string) (flatten (List.map facetEdges fs));
  List.all (fn kv -> (k, n) = kv; n == 2) (M.entries counts).
# Union-find over facet indices, by size, so a root is a few steps away.
findRoot : M.SortedMap Int Int -> Int -> Int .
findRoot parent i0 =
  Sys.loop i0 (fn i -> p = M.getOr i i parent; if p == i then (False, i) else (True, p)).
joinSets : (M.SortedMap Int Int, M.SortedMap Int Int) -> (Int, Int) -> (M.SortedMap Int Int, M.SortedMap Int Int) .
joinSets state pair = (parent, size) = state; (a, b) = pair;
  ra = findRoot parent a; rb = findRoot parent b;
  sa = M.getOr 1 ra size; sb = M.getOr 1 rb size;
  if ra == rb then state
  else if sa < sb then (M.insert ra rb parent, M.insert rb (sa + sb) size)
  else (M.insert rb ra parent, M.insert ra (sa + sb) size).
# The number of connected pieces (facets sharing an edge belong together).
components : List (List F64) -> Int .
components fs =
  indexed = List.zip (List.range 0 (List.len fs - 1)) fs;
  firsts = List.fold (fn m pair -> (i, f) = pair;
    List.fold (fn m2 e -> M.insertWith (fn new old -> old) e i m2) m (facetEdges f)) (M.empty O.string) indexed;
  links = flatten (List.map (fn pair -> (i, f) = pair; List.map (fn e -> (M.getOr i e firsts, i)) (facetEdges f)) indexed);
  (parent, size) = List.fold joinSets (M.empty O.int, M.empty O.int) links;
  List.len (List.filter (fn i -> findRoot parent i == i) (List.range 0 (List.len fs - 1))).

# ---------------------------------------------------------------- writing
# The IEEE single-precision bits of x, rounded to nearest.
f32bits : F64 -> Int .
f32bits x =
  y = F64.ofF32 (F32.ofF64 x);
  bits = Num.bits y;
  sign = if bits < 0 then 2147483648 else 0;
  b = if bits < 0 then Num.bits (0.0 - y) else bits;
  e = b / 4503599627370496;
  m = b % 4503599627370496;
  e32 = e - 896;
  magnitude = if b == 0 then 0
    else if e32 >= 1 then e32 * 8388608 + m / 536870912
    else (m + 4503599627370496) / List.fold (fn acc i -> acc * 2) 1 (List.range 1 (30 - e32));
  sign + magnitude.
facetBytes : List F64 -> List F64 -> Bytes .
facetBytes n f = Bytes.concat (List.map (fn v -> Bytes.putU32le (f32bits v)) (n + List.drop 3 f) + [Bytes.putU16le 0]).
# Binary STL as trimesh writes it: a zero header, the facet count, then each facet's
# normal and corners in single precision.
encode : List (List F64) -> List (List F64) -> Bytes .
encode ns fs = Bytes.concat ([Bytes.concat (List.map (fn i -> Bytes.putU8 0) (List.range 1 80)), Bytes.putU32le (List.len fs)] +
  List.map (fn pair -> (n, f) = pair; facetBytes n f) (List.zip ns fs)).
