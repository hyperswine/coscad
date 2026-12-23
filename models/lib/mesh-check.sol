# Intent: mesh checks for model builds (2026-12-06): what the deleted Python verifiers asked of
# trimesh and of its mesh booleans, answered from the STL files and from the CoScad compiler.
#
#   Mesh = use "../lib/mesh-check".          (relative to the importing script)
#
# Meshes. `load` reads binary or ASCII STL into facets (scripts/lib/stl's shape: the normal,
# then three corners). `indexed` merges corners as trimesh does (equal after rounding to eight
# decimals, half to even) and numbers the vertices in the order of their first corner, at that
# corner, as trimesh's merge_vertices (unique rows, keep_order) does; a project 3MF written
# from it lists the vertices and triangles the Python exporters listed. `topology` answers watertight (every edge is shared
# by exactly two triangles), consistent winding (the two triangles run a shared edge in
# opposite directions) and the number of edge-connected pieces, as trimesh's is_watertight,
# is_winding_consistent and split. `volume` is trimesh's mass_properties volume: the cross
# product of the two edge differences times the summed x coordinates, added with numpy's
# pairwise sum, so a volume agrees with a recorded trimesh report to the last digit.
#
# Booleans. The repository has no mesh boolean library any more; the CoScad kernel answers
# instead. `volumes` writes one scratch .coscad per probe (a source without its main line, then
# `main = EXPR`), runs `coscad mass` on a few at once and reads volume_mm3. An empty result
# (exit 1 with `Error: native: empty mesh`) and a flat one (exit 1, `no finite volume centre`:
# triangles with zero signed volume, faces that only touch) are a volume of zero, each reported
# as such; any other failure stops the run. `renamed` prefixes every name a source defines, so
# two sources can share a probe file.
S = use "../../scripts/lib/stl".
J = use "std/jsondoc".
L = use "std/list".
M = use "std/sortedmap".
O = use "std/order".
P = use "sol/lib/proc".
N = use "num".

# ---------------------------------------------------------------- reading
# ASCII STL by lines: Str.words is slow on megabyte files in Sol 0.18, Str.split is not.
numbersAfter : Int -> String -> List F64 -> List F64 .
numbersAfter skip line acc =
  List.fold (fn r w -> unwrap (Try.parseF64 w) :: r) acc (List.drop skip (List.filter (fn w -> w != "") (String.split 32 line))).
asciiFacets : String -> List (List F64) .
asciiFacets text =
  step = fn acc line -> t = String.trim line;
    if String.startsWith "vertex " t then numbersAfter 1 t acc
    else if String.startsWith "facet normal " t then numbersAfter 2 t acc
    else acc;
  S.groups (List.rev (List.fold step [] (String.lines text))).
load : String -> List (List F64) .
load path = b = unwrap (readBytes path);
  if S.isBinary b then S.binary b else asciiFacets (unwrap (Utf8.decode b)).
# trimesh's face normal: the cross product of (b - a) and (c - b) times the reciprocal of its
# length; zero for a degenerate facet.
faceNormal : List F64 -> List F64 .
faceNormal f = cs = S.corners f; v0 = cs ! 0; v1 = cs ! 1; v2 = cs ! 2;
  c = S.cross (S.sub v1 v0) (S.sub v2 v1);
  n = Num.sqrt (((c ! 0) * (c ! 0) + (c ! 1) * (c ! 1)) + (c ! 2) * (c ! 2));
  if n > 1.0e-13 then List.map (fn x -> x * (1.0 / n)) c else [0.0, 0.0, 0.0].
# Binary STL as trimesh exported a mesh it had joined from others (scripts/lib/stl's encoding,
# normals computed afresh), written at once (not at commit) to a scratch file and moved over
# `path`.
save : String -> List (List F64) -> Unit .
save path fs = bytes = S.encode (List.map faceNormal fs) fs;
  scratch = tempDir "mesh-save";
  staged = "{scratch}/mesh.stl";
  writer = unwrap (Stream.openWrite staged (Bytes.len bytes));
  (result, next) = Stream.writeChunk bytes writer;
  _ = unwrap result;
  _ = unwrap (Stream.closeWrite next);
  case Proc.streamNow (P.spec ["mv", "-f", staged, path]) of Ok 0 -> Unit | other -> error "could not write {path}: {other}".

# ---------------------------------------------------------------- vertices as trimesh merges them
scaled : F64 -> Int .
scaled v = Num.round (v * 100000000.0).
mergeKey : List F64 -> String .
mergeKey p = "{scaled (p ! 0)} {scaled (p ! 1)} {scaled (p ! 2)}".
fstOf p = (a, b) = p; a.
sndOf p = (a, b) = p; b.
# Consecutive runs of equal keys, in order: [(key, [values in order])].
runs : List (String, Int) -> List (String, List Int) .
runs sorted =
  (current, done) = List.fold (fn acc kv -> (cur, out) = acc; (k, v) = kv;
    case cur of
      (ck, vs) :: [] -> if ck == k then ([(ck, v :: vs)], out) else ([(k, [v])], (ck, List.rev vs) :: out)
    | _ -> ([(k, [v])], out)) ([], []) sorted;
  List.rev (case current of (ck, vs) :: [] -> (ck, List.rev vs) :: done | _ -> done).
# vertices: one per merged group, in the order of the group's first corner, at that corner;
# ids: each corner's vertex, in facet order (three to a facet).
indexed : List (List F64) -> {vertices : List (List F64), ids : List Int} .
indexed fs =
  corners = S.flatten (List.map S.corners fs);
  count = List.len corners;
  groups = runs (L.sortBy O.string fstOf (List.zip (List.map mergeKey corners) (List.range 0 (count - 1))));
  # (first corner, members), whatever order the sort left equal keys in, by first corner
  ordered = L.sortBy O.int fstOf (List.map (fn g -> (k, members) = g;
    (List.fold (fn a b -> if b < a then b else a) (members ! 0) members, members)) groups);
  # Vector lookups: indexing a long list walks it.
  (verts, cv) = List.fold (fn acc g -> (out, v) = acc; (first, members) = g; (p, v1) = Vector.Lin.get first v; (p :: out, v1)) ([], Vector.Lin.fromList corners) ordered;
  _ = Vector.Lin.free cv;
  (slots, n) = List.fold (fn acc g -> (w, r) = acc; (first, members) = g;
    (List.fold (fn w2 c -> Vector.Lin.set c r w2) w members, r + 1)) (Vector.Lin.fromList (List.map (fn i -> 0) corners), 0) ordered;
  {vertices = List.rev verts, ids = Vector.Lin.toList slots}.

# ---------------------------------------------------------------- topology
find : Int -> Vector 1 Int -> (Int, Vector 1 Int) .
find i v = Sys.loop (i, v) (fn st -> (cur, vec) = st; (p, v1) = Vector.Lin.get cur vec; if p == cur then (False, (cur, v1)) else (True, (p, v1))).
# Union by size: parents in [0, n), sizes in [n, 2n).
union : Int -> Vector 1 Int -> (Int, Int) -> Vector 1 Int .
union n v pair = (a, b) = pair;
  (ra, v1) = find a v; (rb, v2) = find b v1;
  if ra == rb then v2 else
  (sa, v3) = Vector.Lin.get (n + ra) v2; (sb, v4) = Vector.Lin.get (n + rb) v3;
  if sa < sb then Vector.Lin.set (n + rb) (sa + sb) (Vector.Lin.set ra rb v4)
  else Vector.Lin.set (n + ra) (sa + sb) (Vector.Lin.set rb ra v4).
triples : List Int -> List (Int, Int, Int) .
triples ids = (cur, out) = List.fold (fn acc i -> (c, o) = acc;
    case c of [b, a] -> ([], (a, b, i) :: o) | _ -> (i :: c, o)) ([], []) ids;
  List.rev out.
# Each directed edge as one integer: the undirected edge, whether it runs up, the facet.
edgeCodes : Int -> Int -> List (Int, Int, Int) -> List Int .
edgeCodes vertices facets faces =
  code = fn f u w -> lo = if u < w then u else w; hi = if u < w then w else u;
    ((lo * vertices + hi) * 2 + (if u < w then 1 else 0)) * facets + f;
  S.flatten (List.map (fn fi -> (f, t) = fi; (a, b, c) = t; [code f a b, code f b c, code f c a])
    (List.zip (List.range 0 (facets - 1)) faces)).
# Groups of directed edges that share an undirected edge: [(count, ups, [facets])].
edgeGroups : Int -> List Int -> List (Int, Int, List Int) .
edgeGroups facets sorted =
  (current, done) = List.fold (fn acc e -> (cur, out) = acc;
    key = e / (2 * facets); up = (e / facets) % 2; f = e % facets;
    case cur of
      (k, n, ups, fs) :: [] -> if k == key then ([(k, n + 1, ups + up, f :: fs)], out) else ([(key, 1, up, [f])], (n, ups, fs) :: out)
    | _ -> ([(key, 1, up, [f])], out)) ([], []) sorted;
  case current of (k, n, ups, fs) :: [] -> (n, ups, fs) :: done | _ -> done.
topology : {vertices : List (List F64), ids : List Int} -> {watertight : Bool, winding : Bool, components : Int} .
topology mesh =
  faces = triples mesh.ids;
  facets = List.len faces;
  groups = edgeGroups facets (L.sortWith O.int (edgeCodes (List.len mesh.vertices) facets faces));
  pairs = List.filter (fn g -> (n, ups, fs) = g; n == 2) groups;
  parent0 = Vector.Lin.fromList (List.range 0 (facets - 1) + List.map (fn i -> 1) faces);
  parent = List.fold (fn v g -> (n, ups, fs) = g; union facets v (fs ! 0, fs ! 1)) parent0 pairs;
  (roots, rest) = List.fold (fn acc i -> (c, v) = acc; (p, v1) = Vector.Lin.get i v; (if p == i then c + 1 else c, v1)) (0, parent) (List.range 0 (facets - 1));
  _ = Vector.Lin.free rest;
  {watertight = 2 * List.len pairs == 3 * facets, winding = List.all (fn g -> (n, ups, fs) = g; ups == 1) pairs, components = roots}.

# ---------------------------------------------------------------- volume
# numpy's pairwise_sum_DOUBLE: under 8 terms in order; up to 128 with eight running sums;
# above that, two halves split at a multiple of eight.
eightSums : List F64 -> List F64 -> List F64 .
eightSums sums block = List.map (fn pair -> (s, x) = pair; s + x) (List.zip sums block).
chunks8 : List F64 -> List (List F64) .
chunks8 xs = (cur, out) = List.fold (fn acc x -> (c, o) = acc;
    next = x :: c; if List.len next == 8 then ([], List.rev next :: o) else (next, o)) ([], []) xs;
  List.rev out.
pairwiseGo : (rem : Int | measure rem) -> Int -> List F64 -> F64 .
pairwiseGo rem n xs | rem <= 0 = List.fold (fn r x -> r + x) 0.0 xs.
pairwiseGo rem n xs =
  if n < 8 then List.fold (fn r x -> r + x) 0.0 xs
  else if n <= 128 then
    whole = n - n % 8;
    blocks = chunks8 (List.take whole xs);
    r = List.fold eightSums (blocks ! 0) (List.drop 1 blocks);
    res = (((r ! 0) + (r ! 1)) + ((r ! 2) + (r ! 3))) + (((r ! 4) + (r ! 5)) + ((r ! 6) + (r ! 7)));
    List.fold (fn s x -> s + x) res (List.drop whole xs)
  else
    half = n / 2;
    n2 = half - half % 8;
    pairwiseGo (rem - 1) n2 (List.take n2 xs) + pairwiseGo (rem - 1) (n - n2) (List.drop n2 xs).
pairwise : Int -> List F64 -> F64 .
pairwise n xs = pairwiseGo 64 n xs.
# triangles.cross: np.cross of (v1 - v0) and (v2 - v1); f1 = v0 + v1 + v2.
volumeTerm : List F64 -> F64 .
volumeTerm f = cs = S.corners f; v0 = cs ! 0; v1 = cs ! 1; v2 = cs ! 2;
  a = S.sub v1 v0; b = S.sub v2 v1;
  ((a ! 1) * (b ! 2) - (a ! 2) * (b ! 1)) * (((v0 ! 0) + (v1 ! 0)) + (v2 ! 0)).
volume : List (List F64) -> F64 .
volume fs = pairwise (List.len fs) (List.map volumeTerm fs) / 6.0.
# Facets with each corner replaced by its merged vertex, as trimesh's triangles are.
merged : {vertices : List (List F64), ids : List Int} -> List (List F64) .
merged mesh =
  (out, rest) = List.fold (fn acc t -> (o, v) = acc; (a, b, c) = t;
    (pa, v1) = Vector.Lin.get a v; (pb, v2) = Vector.Lin.get b v1; (pc, v3) = Vector.Lin.get c v2;
    (([0.0, 0.0, 0.0] + pa + pb + pc) :: o, v3)) ([], Vector.Lin.fromList mesh.vertices) (triples mesh.ids);
  _ = Vector.Lin.free rest;
  List.rev out.

# ---------------------------------------------------------------- report
jreal : F64 -> J.Json .
jreal x = J.JReal (N.repr x).
# What the Python verifiers recorded of one mesh, in trimesh's terms, and its facets with the
# corners merged (trimesh's triangles, as its exporters wrote them).
measure : List (List F64) -> {watertight : Bool, winding : Bool, components : Int, triangles : Int, volume : F64, bounds : List F64, facets : List (List F64)} .
measure fs =
  mesh = indexed fs;
  t = topology mesh;
  together = merged mesh;
  {watertight = t.watertight, winding = t.winding, components = t.components, triangles = List.len fs,
   volume = volume together, bounds = S.bounds together, facets = together}.
boundsJson : List F64 -> J.Json .
boundsJson b = J.JArr [J.JArr (List.map jreal (List.take 3 b)), J.JArr (List.map jreal (List.drop 3 b))].

# ---------------------------------------------------------------- kernel probes
spaceOf = 32.
isNameStart : Int -> Bool .
isNameStart c = c >= 97 and c <= 122 or c >= 65 and c <= 90 or c == 95.
isNameChar : Int -> Bool .
isNameChar c = isNameStart c or c >= 48 and c <= 57.
# The names a source defines: the word before " = " at the start of a line.
definedNames : String -> List String .
definedNames source = List.filter (fn n -> n != "" and n != "main") (List.map (fn line ->
    at = String.indexOf " = " line;
    if at <= 0 or not (isNameStart (String.at line 0)) then "" else
    name = String.slice line 0 at;
    if List.all (fn i -> isNameChar (String.at name i)) (List.range 0 (String.len name - 1)) then name else "") (String.lines source)).
# The source with each defined name (whole words outside // comments) written as tag + name.
renamed : String -> String -> String .
renamed tag source =
  names = M.fromList O.string (List.map (fn n -> (n, True)) (definedNames source));
  word = fn w -> if M.getOr False w names then tag + w else w;
  line = fn text -> if String.startsWith "//" text then text else renameLine word text 0 0 [];
  String.join "\n" (List.map line (String.lines source)) + "\n".
renameLine : (String -> String) -> String -> Int -> Int -> List String -> String .
renameLine word text start0 i0 acc0 =
  (start, i, acc) = Sys.loop (start0, i0, acc0) (fn st ->
    (s, k, a) = st;
    if k >= String.len text then (False, (s, k, a))
    else if isNameStart (String.at text k) and (k == 0 or not (isNameChar (String.at text (k - 1)))) then
      stop = nameEnd text (k + 1);
      (True, (stop, stop, word (String.slice text k stop) :: String.slice text s k :: a))
    else if String.at text k >= 48 and String.at text k <= 57 then (True, (s, nameEnd text (k + 1), a))
    else (True, (s, k + 1, a)));
  String.join "" (List.rev (String.slice text start i :: acc)).
nameEnd : String -> Int -> Int .
nameEnd text i = Sys.loop i (fn cur -> if cur < String.len text and isNameChar (String.at text cur) then (True, cur + 1) else (False, cur)).

emptyMesh = "Error: native: empty mesh".
# `coscad mass` refuses a result whose signed volume is zero (it cannot place a centre): the
# kernel returned triangles that enclose nothing, faces that only touch.
flatMesh = "Error: mass: geometry has no finite volume centre".
startProbe compiler dir prefix probe =
  (name, expr) = probe;
  path = "{dir}/{name}.coscad";
  _ = writeNow path (prefix + "main = {expr}\n");
  spec = PipelineSpec [P.spec [compiler, "analyze", "mass", path]] (PipeBytes (Bytes.empty Unit)) (PipeCapture 65536) (PipeCapture 65536) 0 PipeFail;
  case Proc.start spec of Ok job -> (name, job) | Err why -> error "could not start coscad mass for {name}: {why}".
volumeOf : String -> String -> F64 .
volumeOf name out = case J.parse out |>? J.get "volume_mm3" of
    Ok (J.JReal t) -> unwrap (Try.parseF64 t)
  | Ok (J.JNum n) -> F64.ofInt n
  | _ -> error "coscad mass gave no volume for {name}: {out}".
finishProbe pair =
  (name, job) = pair;
  case Proc.wait job of
    Ok (PipelineResult code _ out errs) ->
      text = Utf8.decodeReplace (Bytes.concat errs);
      lines = List.map String.trim (String.lines text);
      if code == 0 then ("solid", volumeOf name (Utf8.decodeReplace out))
      else if code == 1 and List.has emptyMesh lines then ("empty", 0.0)
      else if code == 1 and List.has flatMesh lines then ("flat", 0.0)
      else error "probe {name}: coscad mass exited {code}: {String.trim text}"
  | Err why -> error "probe {name}: {why}".
groupsOf : Int -> List a -> List (List a) .
groupsOf size xs = (cur, out) = List.fold (fn acc x -> (c, o) = acc;
    next = x :: c; if List.len next == size then ([], List.rev next :: o) else (next, o)) ([], []) xs;
  List.rev (if List.len cur == 0 then out else List.rev cur :: out).
# Every probe (name, expression) over `prefix`, `jobs` compilers at a time, as (result, volume):
# "solid" with its volume, or "empty" or "flat" with zero. The probe files stay in `dir`.
volumes : String -> String -> String -> Int -> List (String, String) -> List (String, F64) .
volumes compiler dir prefix jobs probes =
  S.flatten (List.map (fn batch -> List.map (startProbe compiler dir prefix) batch |> List.map finishProbe) (groupsOf jobs probes)).
# A number as CoScad source text (shortest round trip; whole numbers without a point).
coscadNumber : F64 -> String .
coscadNumber x = N.ps x.
