# Fit, mesh and aerodynamic checks for the balanced glider. Writes validation.json and
# preview.png beside the meshes. Masses and the balance point come later, from the slicer.
# Ported from the retired verify.py (git show 926e93b^:models/bolted-glider-balanced/verify.py),
# which used trimesh, manifold3d and matplotlib; this uses CoScad and Sol only.
#
# Meshes: each part's published STL (read with scripts/lib/stl.sol) is watertight (every
#   edge on exactly two facets), consistently wound, one piece, with a positive volume.
# Fit, all parts in flight position (assembly.sol), on CoScad's own kernel: each check
#   writes a scratch .coscad whose `main` is the intersection of two placed solids, the
#   parts inlined from their sources, and `coscad mass` measures it. "native: empty mesh"
#   (exit 1) is a zero volume; any other failure stops the check.
#   - no part overlaps another (under 1 mm^3, all ten pairs);
#   - each wing panel and the stab are seated: lowered 0.05 mm along the seat normal they
#     overlap their mount (over 0.01 mm^3), and so does the fin on the stab;
#   - every screw path is clear: a nominal-diameter screw down each screw axis, from the
#     head seat to the nut, meets under 0.5 mm^3 of plastic;
#   - every full fastener envelope (shank and protruding thread, button head, nut) meets
#     under 0.5 mm^3 of plastic. Nominal steel button heads; supplier sizes unchecked.
# Aerodynamics (simple, standard estimates, as verify.py made them):
#   wing area S, span b, aspect ratio, mean aerodynamic chord and its quarter-chord point;
#   tail volumes Vh = St lt / (S c) and Vv = Sv lv / (S b); the neutral point is the
#   lift-slope-weighted wing/tail aerodynamic centre, with a swept Helmbold wing lift
#   slope and eta = 0.9. Preliminary linear estimates, not measured coefficients;
#   `coscad flight flight.json` is the vortex-lattice cross-check.
# preview.png is CoScad's render of the five parts placed by the same assembly table.
#
#   sol models/bolted-glider-balanced/verify.sol [--coscad PATH]
#
# re-verifies the published model directory in place. build.sol calls `verify` on its
# scratch build instead, before it publishes anything.
G = use "provenance".
A = use "assembly".
S = use "../../scripts/lib/stl".
J = use "std/jsondoc".
N = use "../lib/num".
P = use "sol/lib/proc".
M = use "std/sortedmap".
O = use "std/order".
C = use "sol/lib/cli".

# ---- small helpers ----------------------------------------------------------------
fmin : F64 -> F64 -> F64 .
fmin a b = N.fminFirst a b.
fmax : F64 -> F64 -> F64 .
fmax a b = N.fmaxFirst a b.
fsum : List F64 -> F64 .
fsum xs = List.fold (fn acc x -> acc + x) 0.0 xs.
real : F64 -> J.Json .
real x = J.JReal (N.repr x).
# numpy's round(2): to the nearest hundredth, ties to even.
round2 : F64 -> F64 .
round2 x = F64.ofInt (Num.round (x * 100.0)) / 100.0.
lookup : String -> List (String, a) -> a .
lookup key rows = case List.filter (fn r -> (k, v) = r; k == key) rows of
    (k, v) :: rest -> v
  | [] -> error "verify.sol: no entry {key}".
lastLine : String -> String .
lastLine text = List.fold (fn acc l -> if String.trim l == "" then acc else String.trim l) "" (String.lines text).

# ---- kernel volumes ---------------------------------------------------------------
# A CoScad expression and the placement that puts it in the use frame.
Solid = Type (Solid String (List A.Step)).
Kit = Type (Kit { compiler : String, scratch : String, design : A.Design, exprs : List (String, String) }).

partSolid : Kit -> String -> Solid .
partSolid kit part = case kit of Kit k -> Solid (lookup part k.exprs) (A.place k.design part).
# A prism (n sides, circumradius r, vertices from angle 0, as trimesh's cylinder) along
# z from z0 to z1 at (x, y), then placed.
prism : Int -> F64 -> F64 -> F64 -> F64 -> F64 -> List A.Step -> Solid .
prism n r z0 z1 x y steps =
  Solid "(prism {n} {A.num r} {A.num (z1 - z0)} |> move {A.num x} {A.num y} {A.num z0})" steps.

# Intersection volume of two placed solids, in mm^3.
overlap : Kit -> String -> Solid -> Solid -> F64 .
overlap kit name a b = case kit of Kit k -> case a of Solid ea sa -> case b of Solid eb sb ->
  path = "{k.scratch}/{name}.coscad";
  _ = writeNow path ("// verify.sol scratch check: {name}\np1 = {ea}\np2 = {eb}\nmain = " +
      A.placed sa "p1" + " ∩ " + A.placed sb "p2" + "\n");
  case Proc.query (P.spec [k.compiler, "analyze", "mass", path]) of
      Ok (ProcessResult 0 out err) -> A.real (unwrap (J.get "volume_mm3" (unwrap (J.parse out))))
    | Ok (ProcessResult 1 out err) ->
        if lastLine err == "Error: native: empty mesh" then 0.0
        else error "verify.sol: {name}: coscad mass failed: {err}"
    | Ok (ProcessResult code out err) -> error "verify.sol: {name}: coscad mass exited {code}: {err}"
    | Err why -> error "verify.sol: {name}: {why}".
# A solid's total intersection with several parts.
overlapParts : Kit -> String -> Solid -> List String -> F64 .
overlapParts kit name solid names =
  fsum (List.map (fn p -> overlap kit "{name}-x-{p}" solid (partSolid kit p)) names).

# ---- meshes -------------------------------------------------------------------------
# Every directed edge appears once (with watertightness: each edge meets its reverse).
consistent : List (List F64) -> Bool .
consistent fs =
  directed = List.fold (fn acc f -> ks = List.map S.vertexKey (S.corners f);
      [(ks ! 0) + ">" + (ks ! 1), (ks ! 1) + ">" + (ks ! 2), (ks ! 2) + ">" + (ks ! 0)] + acc) [] fs;
  counts = List.fold (fn m e -> M.insertWith (fn a b -> a + b) e 1 m) (M.empty O.string) directed;
  List.all (fn kv -> (k, n) = kv; n == 1) (M.entries counts).
edgeCount : List (List F64) -> Int .
edgeCount fs = M.size (List.fold (fn m e -> M.insert e 1 m) (M.empty O.string) (S.flatten (List.map S.facetEdges fs))).

# Volume, placed bounds (rounded as verify.py rounded them) and topology of a part's STL.
meshReport : A.Design -> String -> String -> (List (String, J.Json), List String) .
meshReport dd dir part =
  fs = S.load "{dir}/{part}.stl";
  m = A.matrix (A.place dd part);
  pts = List.map (A.apply m) (S.flatten (List.map S.corners fs));
  p0 = pts ! 0;
  lo = List.fold (fn acc p -> List.map (fn i -> fmin (acc ! i) (p ! i)) [0, 1, 2]) p0 pts;
  hi = List.fold (fn acc p -> List.map (fn i -> fmax (acc ! i) (p ! i)) [0, 1, 2]) p0 pts;
  volume = S.volume fs;
  tight = S.watertight fs;
  wound = consistent fs;
  pieces = S.components fs;
  rows = [("volume_mm3", real volume),
          ("bounds", J.JArr [J.JArr (List.map (fn v -> real (round2 v)) lo), J.JArr (List.map (fn v -> real (round2 v)) hi)]),
          ("facets", J.JNum (List.len fs)), ("edges", J.JNum (edgeCount fs)), ("watertight", J.JBool tight),
          ("consistent_winding", J.JBool wound), ("pieces", J.JNum pieces)];
  failures = (if tight then [] else ["{part}: not watertight"]) + (if wound then [] else ["{part}: inconsistent winding"]) +
    (if pieces == 1 then [] else ["{part}: {pieces} pieces"]) + (if volume > 0.0 then [] else ["{part}: volume {N.repr volume}"]);
  (rows, failures).

# ---- aerodynamics -----------------------------------------------------------------
trap : List F64 -> List F64 -> F64 .
trap xs ys = fsum (List.map (fn i -> (((xs ! (i + 1)) - (xs ! i)) * ((ys ! i) + (ys ! (i + 1)))) / 2.0) (List.range 0 (List.len xs - 2))).
# Python's sum() of floats (3.12 and later): Neumaier-compensated after the first term.
neumaier : List F64 -> F64 .
neumaier xs = case xs of
    [] -> 0.0
  | x0 :: rest ->
      (f, c) = List.fold (fn acc x -> (s, comp) = acc; t = s + x;
        (t, if N.abs s >= N.abs x then comp + ((s - t) + x) else comp + ((x - t) + s))) (x0, 0.0) rest;
      if c != 0.0 then f + c else f.
trapPy : List F64 -> List F64 -> F64 .
trapPy xs ys = neumaier (List.map (fn i -> (((xs ! (i + 1)) - (xs ! i)) * ((ys ! i) + (ys ! (i + 1)))) / 2.0) (List.range 0 (List.len xs - 2))).
# numpy.interp on increasing stations.
interp : List F64 -> List F64 -> F64 -> F64 .
interp xs ys x =
  last = List.len xs - 1;
  j = List.fold (fn acc i -> if (xs ! i) <= x then i else acc) 0 (List.range 0 last);
  if j >= last then ys ! last
  else if (xs ! j) == x then ys ! j
  else (((ys ! (j + 1)) - (ys ! j)) / ((xs ! (j + 1)) - (xs ! j))) * (x - (xs ! j)) + (ys ! j).
# numpy.linspace: i * step + start, the last sample exactly the end.
linspace : F64 -> F64 -> Int -> List F64 .
linspace a b count = step = (b - a) / F64.ofInt (count - 1);
  List.map (fn i -> if i == count - 1 then b else F64.ofInt i * step + a) (List.range 0 (count - 1)).
helmbold : F64 -> F64 .
helmbold ar = (2.0 * N.pi * ar) / (2.0 + Num.sqrt (4.0 + ar * ar)).
cStab : F64 -> F64 -> F64 -> F64 -> F64 .
cStab root tip hs z =
  r = N.abs z;
  lin = root + ((tip - root) * r) / hs;
  q = r - (hs - 16.0);
  qq = q / 16.0;
  lin * (if q > 0.0 then fmax 0.3 (Num.sqrt (fmax 0.0 (1.0 - qq * qq))) else 1.0).

aero : A.Design -> List (String, F64) .
aero dd = case dd of A.Design d ->
  lp = d.panelLength;
  c0 = d.rootChord;
  st = d.stations;
  cosd = Num.cos (A.radians d.dihedral);
  ss = linspace (st ! 0) (st ! (List.len st - 1)) 4001;
  sc = List.map (interp st d.chords) ss;
  sw = List.map (interp st d.sweepOffsets) ss;
  sPanel = trap ss sc;
  area = 2.0 * sPanel * cosd;
  span = 2.0 * (d.rootGap + lp * cosd);
  mac = trap ss (List.map (fn c -> c * c) sc) / sPanel;
  ar = (span * span) / area;
  acY = 0.25 * c0 + trap ss (List.map (fn p -> (c, s) = p; c * s) (List.zip sc sw)) / sPanel;
  sweep = Num.atan2 d.sweepTip ((lp - (st ! 1)) * cosd);
  arSweep = ar / Num.cos sweep;
  aW = (2.0 * N.pi * ar) / (2.0 + Num.sqrt (4.0 + arSweep * arSweep));
  hs = d.stabSpan / 2.0;
  stS = [0.0, hs - 16.0, hs - 10.0, hs - 4.0, hs];
  stabArea = 2.0 * trapPy stS (List.map (cStab d.stabRoot d.stabTip hs) stS);
  arT = (d.stabSpan * d.stabSpan) / stabArea;
  aT = helmbold arT;
  stabAc = (A.apply (A.matrix (A.tailToUse dd)) [0.0, d.stabLe + 0.25 * d.stabRoot, d.platformTop]) ! 1;
  lt = stabAc - acY;
  sv = ((d.finRoot + d.finTip) / 2.0) * d.finHeight;
  finAc = ((d.stabLe + 3.0) + d.finY0) + (d.finSweep + 0.25 * (d.finRoot + d.finTip)) / 2.0;
  lv = finAc - acY;
  vh = (stabArea * lt) / (area * mac);
  vv = (sv * lv) / (area * span);
  eta = 0.9;
  downwash = (2.0 * aW) / (N.pi * ar);
  rTail = ((eta * (stabArea / area)) * (aT / aW)) * (1.0 - downwash);
  npY = (acY + rTail * stabAc) / (1.0 + rTail);
  hN = 0.25 + (npY - acY) / mac;
  [("wing_area_mm2", area), ("span_mm", span), ("aspect_ratio", ar), ("mac_mm", mac), ("wing_ac_y", acY),
   ("stab_area_mm2", stabArea), ("stab_aspect_ratio", arT), ("tail_arm_mm", lt), ("Vh", vh),
   ("fin_area_mm2", sv), ("fin_arm_mm", lv), ("Vv", vv), ("lift_slope_wing_per_rad", aW), ("lift_slope_stab_per_rad", aT),
   ("quarter_chord_sweep_deg", sweep * (180.0 / N.pi)), ("tail_efficiency", eta), ("downwash_gradient", downwash),
   ("neutral_point_fraction_mac", hN), ("neutral_point_y", npY)].

# ---- preview ------------------------------------------------------------------------
# The five parts in flight position, rendered by CoScad's design stage in its own
# scratch directory (the stage writes .scad exports beside the assembly), then copied.
preview : Kit -> String -> Unit .
preview kit dir = case kit of Kit k ->
  out = tempDir "coscad-glider-preview";
  alias = fn part -> String.join "_" (String.split 45 part);
  lines = ["// Balanced bolted glider in flight position, for preview.png (written by verify.sol).",
    "// Use frame: x right, y aft, z up; placements from assembly.sol. The plate only bounds the render.",
    "plate 600 600 6"] +
    List.map (fn part -> "{alias part} ← {dir}/{part}.coscad ×1") A.parts +
    ["asm = " + String.join " ⊕ " (List.map (fn part -> A.placed (A.place k.design part) (alias part)) A.parts)];
  _ = writeNow "{out}/glider.assemble" (String.join "\n" lines + "\n");
  _ = case Proc.query (P.spec [k.compiler, "design", "{out}/glider.assemble"]) of
      Ok (ProcessResult 0 o e) -> Unit
    | Ok (ProcessResult code o e) -> error "verify.sol: preview render exited {code}: {e}{o}"
    | Err why -> error "verify.sol: preview render: {why}";
  G.copyFile "{out}/glider_asm.png" "{dir}/preview.png".

# ---- the stage ----------------------------------------------------------------------
pairs : List a -> List (a, a) .
pairs xs = S.flatten (List.map (fn i -> List.map (fn b -> (xs ! i, b)) (List.drop (i + 1) xs)) (List.range 0 (List.len xs - 1))).

verify : String -> String -> Unit .
verify dir compiler =
  # verify.py's require_geometry: meshes.json must still hash every source and mesh.
  geometry = G.entries "{dir}/meshes.json";
  _ = G.requireKeys (List.concat (List.map (fn p -> ["{p}.coscad", "{p}.stl"]) A.parts)) geometry;
  _ = G.requireFresh dir geometry;
  dd = A.load dir;
  d = case dd of A.Design r -> r;
  kit = Kit { compiler = compiler, scratch = tempDir "coscad-glider-verify", design = dd,
              exprs = List.map (fn p -> (p, A.mainExpr (readPath "{dir}/{p}.coscad"))) A.parts };
  meshes = List.map (fn p -> (p, meshReport dd dir p)) A.parts;

  # ---- fit
  overlaps = List.map (fn ab -> (a, b) = ab;
    ("{a}/{b}", overlap kit "overlap-{a}-{b}" (partSolid kit a) (partSolid kit b))) (pairs A.parts);
  seatList = [("wing-right on saddle", "wing-right", "fuselage"), ("wing-left on saddle", "wing-left", "fuselage"),
              ("stab on platform", "stab", "fuselage"), ("fin on stab", "fin", "stab")];
  seatVolumes = List.map (fn s -> (label, part, mount) = s;
    (label, overlap kit "seat-{part}" (Solid (lookup part (case kit of Kit k -> k.exprs)) (A.seated dd part (0.0 - 0.05)))
      (partSolid kit mount))) seatList;
  w = A.wingToUse dd;
  wm = A.matrix w;
  sides = [(1.0, "wing-right"), (0.0 - 1.0, "wing-left")];
  mirrored = fn side -> if side < 0.0 then [A.Flip 0] + w else w;
  screwX = d.rootGap + d.screwStation;
  wingScrews = S.flatten (List.map (fn sp -> (side, part) = sp; List.map (fn u ->
      y = u * d.rootChord;
      top = A.apply wm [screwX, y, d.cbFloor];
      nut = A.apply wm [screwX, y, 0.0 - 3.0];
      gap = List.map (fn i -> if i == 0 then side * (top ! 0) - side * (nut ! 0) else (top ! i) - (nut ! i)) [0, 1, 2];
      length = Num.sqrt (fsum (List.map (fn g -> g * g) gap));
      rod = prism 24 2.5 (0.0 - 3.0) (d.cbFloor - 0.02) screwX y (mirrored side);
      ("{part} u={N.repr u}", length, overlapParts kit "screw-{part}-{N.repr u}" rod [part, "fuselage"])) d.screwU) sides);
  zTop = (d.platformTop + d.blockTop) + (d.finFoot ! 2);
  zNut = (d.platformTop - d.platformThickness / 2.0) + 1.4;
  tail = A.tailToUse dd;
  tailScrews = List.map (fn xy -> (x, dy) = xy;
      rod = prism 24 1.5 zNut (zTop - 0.02) x (d.screwY + dy) tail;
      ("tail x={N.repr x}", zTop - zNut, overlapParts kit "screw-tail-{N.repr x}" rod ["fin", "stab", "fuselage"])) d.tailScrews;
  screws = wingScrews + tailScrews;

  # Full fastener envelopes, including head clearance and protruding thread ends.
  wingKinds = [("shank", 48, 2.5, 0.0 - 8.0, 4.0), ("head", 48, 4.75, 4.0, 6.75), ("nut", 6, 8.0 / Num.sqrt 3.0, 0.0 - 7.0, 0.0 - 3.0)];
  wingHardware = S.flatten (List.map (fn sp -> (side, part) = sp;
    S.flatten (List.map (fn iu -> (index, u) = iu; y = u * d.rootChord;
      List.map (fn kind -> (name, sections, r, z0, z1) = kind; key = "{part}-{index}-{name}";
        (key, overlapParts kit "envelope-{key}" (prism sections r z0 z1 screwX y (mirrored side)) A.parts)) wingKinds)
      (List.zip (List.range 0 (List.len d.screwU - 1)) d.screwU))) sides);
  zn = d.platformTop - d.platformThickness / 2.0;
  tailHardware = S.flatten (List.map (fn ixy -> (index, xy) = ixy; (x, dy) = xy; y = d.screwY + dy;
    List.map (fn kind -> (name, sections, r, z0, z1) = kind; key = "tail-{index}-{name}";
        (key, overlapParts kit "envelope-{key}" (prism sections r z0 z1 x y tail) A.parts))
      [("shank", 48, 1.5, zTop - 10.0, zTop), ("head", 48, 2.85, zTop, zTop + 1.65), ("nut", 6, 5.5 / Num.sqrt 3.0, zn - 1.2, zn + 1.2)])
    (List.zip (List.range 0 (List.len d.tailScrews - 1)) d.tailScrews));
  hardware = wingHardware + tailHardware;
  flight = aero dd;

  # ---- verdicts
  meshFailures = S.flatten (List.map (fn pm -> (p, rm) = pm; (rows, bad) = rm; bad) meshes);
  overlapFailures = S.flatten (List.map (fn kv -> (k, v) = kv; if v < 1.0 then [] else ["overlap {k}: {N.repr v} mm^3"]) overlaps);
  seatFailures = S.flatten (List.map (fn kv -> (k, v) = kv; if v > 0.01 then [] else ["not seated: {k} ({N.repr v} mm^3)"]) seatVolumes);
  screwFailures = S.flatten (List.map (fn s -> (where, len, v) = s; if v < 0.5 then [] else ["screw path {where}: {N.repr v} mm^3"]) screws);
  hardwareFailures = S.flatten (List.map (fn kv -> (k, v) = kv; if v < 0.5 then [] else ["fastener {k}: {N.repr v} mm^3"]) hardware);
  failures = meshFailures + overlapFailures + seatFailures + screwFailures + hardwareFailures;
  _ = if List.len failures == 0 then Unit else
    _ = List.map (fn f -> print "FAIL {f}") failures;
    error "verify.sol: {List.len failures} check(s) failed; nothing written";

  report = J.JObj [
    ("parts", J.JObj (List.map (fn pm -> (p, rm) = pm; (rows, bad) = rm; (p, J.JObj rows)) meshes)),
    ("hardware_interference_mm3", J.JObj (List.map (fn kv -> (k, v) = kv; (k, real v)) hardware)),
    ("fit", J.JObj [
      ("overlaps_mm3", J.JObj (List.map (fn kv -> (k, v) = kv; (k, real v)) overlaps)),
      ("seated", J.JObj (List.map (fn kv -> (k, v) = kv; (k, J.JBool (v > 0.01))) seatVolumes)),
      ("seat_overlap_after_0.05_mm_drop_mm3", J.JObj (List.map (fn kv -> (k, v) = kv; (k, real v)) seatVolumes)),
      ("screws", J.JArr (List.map (fn s -> (where, len, v) = s;
        J.JObj [("where", J.JStr where), ("length_head_to_nut_top_mm", real len), ("plastic_in_path_mm3", real v)]) screws)),
      ("screw_choice", J.JObj [("wing", J.JStr "M5 x 12: head seat to nut top plus a 4 mm nut, rounded up"),
                               ("tail", J.JStr "M3 x 10")])]),
    ("aero", J.JObj (List.map (fn kv -> (k, v) = kv; (k, real v)) flight)),
    ("method", J.JObj [
      ("meshes", J.JStr "published STLs read by scripts/lib/stl.sol; corners merged at 1e-8 mm"),
      ("booleans", J.JStr "coscad mass on scratch .coscad intersections of the placed part sources (native Manifold kernel, double precision); an empty mesh is 0"),
      ("compiler", J.JStr (lastLine (G.output [compiler, "--version"])))]),
    ("inputs", J.JObj (List.map (G.row dir) ["meshes.json", "assembly.sol", "verify.sol"]))];
  _ = writeNow "{dir}/validation.json" (J.pretty report + "\n");
  _ = preview kit dir;
  maxOf = fn xs -> List.fold fmax 0.0 xs;
  _ = print ("fit: worst overlap {N.fixed 4 (maxOf (List.map (fn kv -> (k, v) = kv; v) overlaps))} mm^3, " +
    "{List.len seatVolumes} seats, worst screw path {N.fixed 4 (maxOf (List.map (fn s -> (a, b, v) = s; v) screws))} mm^3, " +
    "worst of {List.len hardware} fastener envelopes {N.fixed 4 (maxOf (List.map (fn kv -> (k, v) = kv; v) hardware))} mm^3");
  print ("aero: S {N.fixed 0 (lookup "wing_area_mm2" flight)} mm^2, b {N.fixed 1 (lookup "span_mm" flight)} mm, " +
    "AR {N.fixed 2 (lookup "aspect_ratio" flight)}, Vh {N.fixed 3 (lookup "Vh" flight)}, Vv {N.fixed 3 (lookup "Vv" flight)}, " +
    "neutral point {N.fixed 1 (lookup "neutral_point_y" flight)} mm").

usage = "usage: verify.sol [--coscad PATH]".
run : List String -> Unit .
run argv =
  if List.has "--help" argv or List.has "-h" argv then print usage else
    options = unwrap (C.parse [C.Option "coscad" "" C.One] argv);
    if List.len (C.operands options) != 0 then error usage else
      verify (G.modelRoot Unit) (C.valueOr "coscad" "coscad" options).
>! run (args Unit).
