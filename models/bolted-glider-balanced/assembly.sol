# Place each printed part (its print-frame source) in flight position, as design.json
# describes. Ported from the retired assembly.py (git show 926e93b^:models/bolted-glider-balanced/assembly.py);
# verify.sol uses it for the fit checks, the aerodynamic estimates and the preview.
#
#   wing-right  print (x chord, y = -span, z up) -> wing frame by a quarter turn about z
#               and the 2 mm root gap; then dihedral, incidence and up to the saddle.
#   wing-left   the mirror image of wing-right in use (its source is the y-mirror of the right).
#   stab        print (x chord, y = -span) -> quarter turn, then to the tail platform.
#   fin         print frame is its use orientation; moved onto the stab's centre block.
#   fuselage    already in the use frame.
#   The stab and fin then turn with the integral tail saddle's incidence, about the
#   tail screw datum (y = screw_y_ref, z = platform_top_z).
#
# A placement is a list of steps, outermost first, read like assembly.py's matrix
# products: [Move 0 0 44, Turn 0 -2.5] is Tr(0, 0, 44) @ R('x', -2.5). One list gives both
# the CoScad text the kernel places (each step wraps the shape, so the last applies first)
# and the 4x4 matrix the verifier uses for points, so the two cannot drift apart.
J = use "std/jsondoc".
N = use "../lib/num".

parts = ["wing-right", "wing-left", "stab", "fin", "fuselage"].

# Move dx dy dz; Turn axis degrees (axis 0, 1, 2 is x, y, z); Flip axis (mirror across
# the plane normal to that axis).
Step = Type (Move F64 F64 F64 | Turn Int F64 | Flip Int).

# ---- design.json ----------------------------------------------------------------
real : J.Json -> F64 .
real j = unwrap (Try.parseF64 (unwrap (J.real j))).
numAt : List String -> J.Json -> F64 .
numAt keys doc = real (unwrap (J.path keys doc)).
numsAt : List String -> J.Json -> List F64 .
numsAt keys doc = List.map real (unwrap (J.items (unwrap (J.path keys doc)))).
pairsAt : List String -> J.Json -> List (F64, F64) .
pairsAt keys doc = List.map (fn j -> case List.map real (unwrap (J.items j)) of
    [a, b] -> (a, b)
  | _ -> error "design.json: {String.join "." keys} holds a pair that is not two numbers")
  (unwrap (J.items (unwrap (J.path keys doc)))).

Design = Type (Design {
  zs : F64, incidence : F64, dihedral : F64, rootGap : F64, panelLength : F64, rootChord : F64,
  sweepTip : F64, sweepOffsets : List F64, stations : List F64, chords : List F64,
  screwStation : F64, screwU : List F64, cbFloor : F64,
  tailIncidence : F64, platformTop : F64, platformThickness : F64, stabLe : F64, stabSpan : F64,
  stabRoot : F64, stabTip : F64, blockTop : F64, finFoot : List F64, finRoot : F64, finTip : F64,
  finHeight : F64, finSweep : F64, finY0 : F64, tailScrews : List (F64, F64), screwY : F64 }).

load : String -> Design .
load dir =
  doc = unwrap (J.parse (readPath "{dir}/design.json"));
  w = fn k -> numAt ["wing", k] doc;
  t = fn k -> numAt ["tail", k] doc;
  f = fn k -> numAt ["tail", "fin", k] doc;
  Design { zs = numAt ["saddle", "top_z"] doc, incidence = w "incidence_deg", dihedral = w "dihedral_deg",
    rootGap = w "root_gap", panelLength = w "panel_length", rootChord = w "root_chord",
    sweepTip = w "sweep_tip_mm", sweepOffsets = numsAt ["wing", "sweep_offsets"] doc,
    stations = numsAt ["wing", "stations"] doc, chords = numsAt ["wing", "chords"] doc,
    screwStation = w "screw_station", screwU = numsAt ["wing", "screw_u"] doc, cbFloor = w "counterbore_floor",
    tailIncidence = t "incidence_deg", platformTop = t "platform_top_z", platformThickness = t "platform_thickness",
    stabLe = t "stab_le_y", stabSpan = t "stab_span", stabRoot = t "stab_root_chord", stabTip = t "stab_tip_chord",
    blockTop = t "stab_block_top", finFoot = numsAt ["tail", "fin", "foot"] doc, finRoot = f "root_chord",
    finTip = f "tip_chord", finHeight = f "height", finSweep = f "sweep", finY0 = f "blade_y0_in_foot",
    tailScrews = pairsAt ["tail", "screws"] doc, screwY = t "screw_y_ref" }.

# ---- placements -------------------------------------------------------------------
neg : F64 -> F64 .
neg x = 0.0 - x.
wingToUse : Design -> List Step .
wingToUse dd = case dd of Design d -> [Move 0.0 0.0 d.zs, Turn 0 (neg d.incidence), Turn 1 (neg d.dihedral)].
printToWing : Design -> List Step .
printToWing dd = case dd of Design d -> [Move d.rootGap 0.0 0.0, Turn 2 90.0].
tailToUse : Design -> List Step .
tailToUse dd = case dd of Design d ->
  [Move 0.0 d.screwY d.platformTop, Turn 0 (neg d.tailIncidence), Move 0.0 (neg d.screwY) (neg d.platformTop)].
place : Design -> String -> List Step .
place dd part = case dd of Design d ->
  if part == "wing-right" then wingToUse dd + printToWing dd
  else if part == "wing-left" then [Flip 0] + wingToUse dd + printToWing dd + [Flip 1]
  else if part == "stab" then tailToUse dd + [Move 0.0 d.stabLe d.platformTop, Turn 2 90.0]
  else if part == "fin" then tailToUse dd + [Move 0.0 (d.stabLe + 3.0) (d.platformTop + d.blockTop)]
  else if part == "fuselage" then []
  else error "no placement for part {part}".
# How many leading steps of a part's placement turn it into its seat; a shift along the
# seat normal goes right after them (so a 0.05 mm drop is exact, without trigonometry).
seatDepth : String -> Int .
seatDepth part =
  if part == "wing-right" then 3 else if part == "wing-left" then 4
  else if part == "stab" or part == "fin" then 2 else error "no seat for part {part}".
# The placement moved by dz along the seat normal of a part (assembly.py's
# -0.05 * normal translation applied after placement).
seated : Design -> String -> F64 -> List Step .
seated dd part dz = steps = place dd part; k = seatDepth part;
  List.take k steps + [Move 0.0 0.0 dz] + List.drop k steps.

# ---- CoScad text ------------------------------------------------------------------
# A plain decimal (CoScad numbers have no exponent).
num : F64 -> String .
num x = r = N.repr x; if String.contains "e" r then N.stripZeros (N.fixed 12 x) else r.
wrapStep : Step -> String -> String .
wrapStep s shape = case s of
    Move x y z -> "({shape} |> move {num x} {num y} {num z})"
  | Turn a deg -> "({if a == 0 then "θ" else if a == 1 then "ϕ" else "ω"} {num deg} {shape})"
  | Flip a -> "(⇋ {if a == 0 then "1 0 0" else if a == 1 then "0 1 0" else "0 0 1"} {shape})".
placed : List Step -> String -> String .
placed steps shape = List.fold (fn acc s -> wrapStep s acc) shape (List.rev steps).

# The expression of a part's `main`, from its generated source (a header comment and
# one `main = ...` line; anything else would need more than inlining).
mainExpr : String -> String .
mainExpr text =
  body = List.filter (fn l -> not (String.startsWith "//" l) and String.trim l != "") (String.lines text);
  case body of
    [line] -> if String.startsWith "main = " line then String.slice line 7 (String.len line) else error "expected `main = ...`: {line}"
  | _ -> error "a part source must hold only `main = ...` to be inlined".

# ---- matrices (rows), as trimesh.transformations builds them ----------------------
identity : List (List F64) .
identity = [[1.0, 0.0, 0.0, 0.0], [0.0, 1.0, 0.0, 0.0], [0.0, 0.0, 1.0, 0.0], [0.0, 0.0, 0.0, 1.0]].
matMul : List (List F64) -> List (List F64) -> List (List F64) .
matMul a b = List.map (fn ar -> List.map (fn j ->
    List.fold (fn acc k -> acc + (ar ! k) * ((b ! k) ! j)) 0.0 [0, 1, 2, 3]) [0, 1, 2, 3]) a.
radians : F64 -> F64 .
radians d = d * (N.pi / 180.0).
# rotation_matrix(angle, axis): diag(c) + outer(d, d) (1 - c), then the skew of d sin.
rotation : Int -> F64 -> List (List F64) .
rotation axis deg =
  a = radians deg;
  s = Num.sin a;
  c = Num.cos a;
  d = List.map (fn i -> if i == axis then 1.0 else 0.0) [0, 1, 2];
  sd = List.map (fn v -> v * s) d;
  skew = [[0.0, neg (sd ! 2), sd ! 1], [sd ! 2, 0.0, neg (sd ! 0)], [neg (sd ! 1), sd ! 0, 0.0]];
  top = List.map (fn i -> List.map (fn j -> ((if i == j then c else 0.0) + (d ! i) * (d ! j) * (1.0 - c)) + ((skew ! i) ! j)) [0, 1, 2] + [0.0]) [0, 1, 2];
  top + [[0.0, 0.0, 0.0, 1.0]].
translation : F64 -> F64 -> F64 -> List (List F64) .
translation x y z = [[1.0, 0.0, 0.0, x], [0.0, 1.0, 0.0, y], [0.0, 0.0, 1.0, z], [0.0, 0.0, 0.0, 1.0]].
flip : Int -> List (List F64) .
flip axis = List.map (fn i -> List.map (fn j -> if i != j then 0.0 else if i == axis then 0.0 - 1.0 else 1.0) [0, 1, 2, 3]) [0, 1, 2, 3].
stepMatrix : Step -> List (List F64) .
stepMatrix s = case s of Move x y z -> translation x y z | Turn a deg -> rotation a deg | Flip a -> flip a.
# Steps compose left to right, as Python evaluates A @ B @ C.
matrix : List Step -> List (List F64) .
matrix steps = List.fold (fn m s -> matMul m (stepMatrix s)) identity steps.
# The matrix applied to a point [x, y, z].
apply : List (List F64) -> List F64 -> List F64 .
apply m p = q = p + [1.0];
  List.map (fn i -> List.fold (fn acc k -> acc + ((m ! i) ! k) * (q ! k)) 0.0 [0, 1, 2, 3]) [0, 1, 2].
