# Bambu relative-extrusion mass moments, with explicit assembly-frame transforms.
# Supports G90/M83 moves, G17 XY arcs and the slicer's object, layer and feature comments.
# Unknown active object IDs and unsupported deposition modes fail. Skirt, brim, support,
# purge and wipe features are not model material. Reads only what it is handed; it never
# talks to a printer.
J = use "std/jsondoc".
L = use "std/list".
M = use "std/sortedmap".
O = use "std/order".
N = use "../../models/lib/num".
T = use "../../models/lib/tools".

twoPi : F64 .
twoPi = 2.0 * N.pi.
fabs : F64 -> F64 .
fabs x = if x < 0.0 then 0.0 - x else x.
finite : F64 -> Bool .
finite x = x - x == 0.0.

# Errors are values: the first one stops the calculation and is reported as it is.
realOf : J.Json -> Result F64 String .
realOf j = T.realOf j.
positiveOf : String -> J.Json -> Result F64 String .
positiveOf name j = case j of
    J.JBool b -> Err "{name} must be numeric, not boolean"
  | _ -> (case realOf j of Ok v -> (if finite v and v > 0.0 then Ok v else Err "{name} must be positive and finite")
                         | Err e -> Err "{name} must be numeric").
positiveText : String -> String -> Result F64 String .
positiveText name s = case Try.parseF64 (String.trim s) of
    Ok v -> if finite v and v > 0.0 then Ok v else Err "{name} must be positive and finite"
  | Err e -> Err "could not convert string to float: '{String.trim s}'".
field : String -> J.Json -> Result J.Json String .
field key obj = case J.get key obj of Ok v -> Ok v | Err e -> Err "missing key '{key}'".
listOf : J.Json -> Result (List J.Json) String .
listOf j = case J.items j of Ok xs -> Ok xs | Err e -> Err "expected a list".
reals : J.Json -> Result (List F64) String .
reals j = listOf j |>? (fn xs -> List.fold (fn acc x -> acc |>? (fn done -> realOf x |>? (fn v -> Ok (v :: done)))) (Ok []) xs |>? (fn r -> Ok (List.rev r))).
# Python's float modulo for |x| <= y, as the arc sweep needs it.
pymod : F64 -> F64 -> F64 .
pymod x y = m = if x >= y or x <= 0.0 - y then 0.0 else x; if m < 0.0 then m + y else if m == 0.0 then 0.0 else m.

# The centre of a single-turn XY arc from start to end around start + ij.
arcCentroid : List F64 -> List F64 -> List F64 -> Bool -> Result (List F64) String .
arcCentroid start end ij clockwise =
  cx = (start ! 0) + (ij ! 0); cy = (start ! 1) + (ij ! 1);
  radius = Num.sqrt ((ij ! 0) * (ij ! 0) + (ij ! 1) * (ij ! 1));
  if not (List.all finite (start + end + ij)) or radius <= 0.0 then Err "invalid arc" else
  a = Num.atan2 ((start ! 1) - cy) ((start ! 0) - cx);
  b = Num.atan2 ((end ! 1) - cy) ((end ! 0) - cx);
  turned = if clockwise then 0.0 - pymod (a - b) twoPi else pymod (b - a) twoPi;
  sweep = if fabs turned < 0.0000000001 then (if clockwise then 0.0 - twoPi else twoPi) else turned;
  ex = (end ! 0) - cx; ey = (end ! 1) - cy;
  if fabs (Num.sqrt (ex * ex + ey * ey) - radius) > 0.05 then Err "inconsistent arc radius" else
  Ok [cx + radius * ((Num.sin (a + sweep) - Num.sin a) / sweep), cy + radius * ((Num.cos a - Num.cos (a + sweep)) / sweep)].

# A 4 x 4 plate-to-assembly matrix that only rotates, reflects and translates.
rigidTransform : J.Json -> Result (List (List F64)) String .
rigidTransform j =
  bad = "plate_to_assembly must be a finite affine 4x4 matrix";
  rows = case listOf j of Ok xs -> List.map reals xs | Err e -> [Err e];
  if List.len rows != 4 or List.any (fn r -> case r of Ok v -> List.len v != 4 | Err e -> True) rows then Err bad else
  m = List.map (fn r -> case r of Ok v -> v | Err e -> []) rows;
  last = m ! 3;
  if not (List.all (fn r -> List.all finite r) m) or not (List.all (fn k -> fabs ((last ! k) - (if k == 3 then 1.0 else 0.0)) <= 0.0000000001) [0, 1, 2, 3]) then Err bad else
  gram = fn i k -> (m ! 0) ! i * (m ! 0) ! k + (m ! 1) ! i * (m ! 1) ! k + (m ! 2) ! i * (m ! 2) ! k;
  orthogonal = List.all (fn i -> List.all (fn k -> fabs (gram i k - (if i == k then 1.0 else 0.0)) <= 0.00000001) [0, 1, 2]) [0, 1, 2];
  if not orthogonal then Err "plate_to_assembly must preserve lengths (rotation/reflection and translation only)" else Ok m.
apply : List (List F64) -> List F64 -> List F64 .
apply m c = List.map (fn r -> (r ! 0) * (c ! 0) + (r ! 1) * (c ! 1) + (r ! 2) * (c ! 2) + (r ! 3) * 1.0) (List.take 3 m).

# ---------------------------------------------------------------- the toolpath
accepted : List String .
accepted = ["Outer wall","Inner wall","Overhang wall","Sparse infill","Internal solid infill","Top surface","Bottom surface","Bridge","Internal bridge","Gap infill","Floating vertical shell"].
excludedFeature : String -> Bool .
excludedFeature f = f == "Custom" or f == "Skirt" or String.startsWith "Support" f or String.startsWith "Brim" f or String.startsWith "Wipe" f.
afterColon : String -> String .
afterColon s = case String.split 58 s of first :: second :: rest -> second | _ -> "".
afterFirstColon : String -> String .
afterFirstColon s = case String.split 58 s of first :: rest -> String.join ":" rest | [] -> "".
afterLastColon : String -> String .
afterLastColon s = case List.rev (String.split 58 s) of last :: rest -> last | [] -> "".
afterLetter : String -> String .
afterLetter w = String.sub w 1 (String.len w).
isToolChange : String -> Bool .
isToolChange op = String.len op > 1 and String.startsWith "T" op and List.all (fn i -> String.at op i >= 48 and String.at op i <= 57) (List.range 1 (String.len op - 1)).
# The last value of a letter in a motion line, or the fallback.
valueOr : Int -> F64 -> List (Int, F64) -> F64 .
valueOr letter fallback vs = List.fold (fn acc p -> (k, v) = p; if k == letter then v else acc) fallback vs.
hasLetter : Int -> List (Int, F64) -> Bool .
hasLetter letter vs = List.any (fn p -> (k, v) = p; k == letter) vs.

# Each line moves the state on; once an error is set the rest of the file is skipped.
# Only comment lines carry the slicer's annotations, and only other lines carry a command.
step : {ids : M.SortedMap Int String, single : String, factor : F64, ox : F64, oy : F64} -> {n : Int, x : F64, y : F64, obj : String, feat : String, relE : Bool, absXYZ : Bool, plane : String, mm : Bool, z : F64, hasZ : Bool, h : F64, hasH : Bool, tool : Int, many : Bool, vol : Bool, flow : F64, acc : M.SortedMap String (List F64), err : String} -> String -> {n : Int, x : F64, y : F64, obj : String, feat : String, relE : Bool, absXYZ : Bool, plane : String, mm : Bool, z : F64, hasZ : Bool, h : F64, hasH : Bool, tool : Int, many : Bool, vol : Bool, flow : F64, acc : M.SortedMap String (List F64), err : String} .
step ctx s0 line =
  if s0.err != "" then s0 else
  s = { s0 | n = s0.n + 1 };
  if String.startsWith ";" line then annotation ctx s line else command ctx s line.

annotation : {ids : M.SortedMap Int String, single : String, factor : F64, ox : F64, oy : F64} -> {n : Int, x : F64, y : F64, obj : String, feat : String, relE : Bool, absXYZ : Bool, plane : String, mm : Bool, z : F64, hasZ : Bool, h : F64, hasH : Bool, tool : Int, many : Bool, vol : Bool, flow : F64, acc : M.SortedMap String (List F64), err : String} -> String -> {n : Int, x : F64, y : F64, obj : String, feat : String, relE : Bool, absXYZ : Bool, plane : String, mm : Bool, z : F64, hasZ : Bool, h : F64, hasH : Bool, tool : Int, many : Bool, vol : Bool, flow : F64, acc : M.SortedMap String (List F64), err : String} .
annotation ctx s line =
  at = "line {s.n}: ";
  if String.startsWith "; start printing object, unique label id:" line then
    (case Try.parseInt (String.trim (afterLastColon line)) of
        Err e -> { s | err = "invalid literal for int() with base 10: '{String.trim (afterLastColon line)}'" }
      | Ok id -> name = M.getOr "" id ctx.ids; if name == "" then { s | err = at + "unknown object ID {id}" } else { s | obj = name })
  else if String.startsWith "; stop printing object" line then { s | obj = "" }
  else if String.startsWith "; FEATURE:" line then { s | feat = String.trim (afterFirstColon line) }
  else if String.startsWith "; Z_HEIGHT:" line then
    (case positiveText "layer Z" (afterColon line) of
        Err e -> { s | err = e }
      | Ok v -> { s | z = v, hasZ = True, obj = (if ctx.single != "" then ctx.single else s.obj) })
  else if String.startsWith "; LAYER_HEIGHT:" line then
    (case positiveText "layer height" (afterColon line) of Err e -> { s | err = e } | Ok v -> { s | h = v, hasH = True })
  else s.

command : {ids : M.SortedMap Int String, single : String, factor : F64, ox : F64, oy : F64} -> {n : Int, x : F64, y : F64, obj : String, feat : String, relE : Bool, absXYZ : Bool, plane : String, mm : Bool, z : F64, hasZ : Bool, h : F64, hasH : Bool, tool : Int, many : Bool, vol : Bool, flow : F64, acc : M.SortedMap String (List F64), err : String} -> String -> {n : Int, x : F64, y : F64, obj : String, feat : String, relE : Bool, absXYZ : Bool, plane : String, mm : Bool, z : F64, hasZ : Bool, h : F64, hasH : Bool, tool : Int, many : Bool, vol : Bool, flow : F64, acc : M.SortedMap String (List F64), err : String} .
command ctx s line =
  code = String.trim (case String.split 59 line of first :: rest -> first | [] -> "");
  if code == "" then s else
  at = "line {s.n}: ";
  words = String.words code;
  op = words ! 0;
  operands = List.drop 1 words;
  if op == "G0" or op == "G1" or op == "G2" or op == "G3" then motion ctx s at op operands else
  if op == "G92" and List.any (fn w -> List.has (String.at w 0) [88, 89, 90]) operands then { s | err = at + "coordinate resets are unsupported" } else
  toolNumber = if isToolChange op then unwrap (Try.parseInt (afterLetter op)) else 255;
  flows = List.map (fn w -> Try.parseF64 (afterLetter w)) (List.filter (fn w -> String.startsWith "S" w and String.len w > 1) operands);
  ds = List.map (fn w -> Try.parseF64 (afterLetter w)) (List.filter (fn w -> String.startsWith "D" w) operands);
  bad = List.filter (fn r -> case r of Ok v -> False | Err e -> True) ((if op == "M221" then flows else []) + (if op == "M200" then ds else []));
  if List.len bad != 0 then { s | err = "could not convert string to float" } else
  if op == "M200" and List.len ds == 0 then { s | err = at + "unknown volumetric extrusion setting" } else
  lastOk = fn rs -> case List.rev rs of (Ok v) :: rest -> v | _ -> 0.0;
  s2 = { s | absXYZ = (if op == "G90" or op == "G91" then op == "G90" else s.absXYZ),
             relE = (if op == "M82" or op == "M83" then op == "M83" else s.relE),
             plane = (if List.has op ["G17","G18","G19"] then op else s.plane),
             mm = (if op == "G20" or op == "G21" then op == "G21" else s.mm),
             tool = (if toolNumber < 255 and s.tool < 0 then toolNumber else s.tool),
             many = s.many or (toolNumber < 255 and s.tool >= 0 and toolNumber != s.tool),
             flow = (if op == "M221" and List.len flows != 0 then lastOk flows else s.flow),
             vol = (if op == "M200" then lastOk ds != 0.0 else s.vol) };
  if s2.obj != "" and List.has s2.feat accepted and String.startsWith "G" op and List.any (fn w -> String.startsWith "E" w) operands and op != "G92"
  then { s2 | err = at + "unsupported extrusion command {op}" } else s2.

motion : {ids : M.SortedMap Int String, single : String, factor : F64, ox : F64, oy : F64} -> {n : Int, x : F64, y : F64, obj : String, feat : String, relE : Bool, absXYZ : Bool, plane : String, mm : Bool, z : F64, hasZ : Bool, h : F64, hasH : Bool, tool : Int, many : Bool, vol : Bool, flow : F64, acc : M.SortedMap String (List F64), err : String} -> String -> String -> List String -> {n : Int, x : F64, y : F64, obj : String, feat : String, relE : Bool, absXYZ : Bool, plane : String, mm : Bool, z : F64, hasZ : Bool, h : F64, hasH : Bool, tool : Int, many : Bool, vol : Bool, flow : F64, acc : M.SortedMap String (List F64), err : String} .
motion ctx s at op operands =
  fields = List.filter (fn w -> List.has (String.at w 0) [88, 89, 69, 73, 74, 82, 80]) operands;
  parsed = List.map (fn w -> (w, Try.parseF64 (afterLetter w))) fields;
  malformed = List.filter (fn p -> (w, r) = p; case r of Ok v -> False | Err e -> True) parsed;
  firstBad = case malformed of (w, r) :: rest -> w | [] -> "";
  if List.len malformed != 0 then { s | err = at + "malformed motion field {firstBad}" } else
  vs = List.map (fn p -> (w, r) = p; (String.at w 0, unwrap r)) parsed;
  if not (List.all (fn p -> (k, v) = p; finite v) vs) then { s | err = at + "nonfinite motion" } else
  ex = if s.absXYZ then valueOr 88 s.x vs else s.x + valueOr 88 0.0 vs;
  ey = if s.absXYZ then valueOr 89 s.y vs else s.y + valueOr 89 0.0 vs;
  e = valueOr 69 0.0 vs;
  arc = op == "G2" or op == "G3";
  dx = ex - s.x; dy = ey - s.y;
  deposition = e > 0.0 and (Num.sqrt (dx * dx + dy * dy) > 0.0000000001 or arc);
  moved = { s | x = ex, y = ey };
  if s.obj != "" and deposition then
    (if excludedFeature s.feat then moved
     else if not (List.has s.feat accepted) then { s | err = at + "unsupported model feature '{s.feat}'" }
     else if not (s.relE and s.absXYZ and s.mm and s.plane == "G17") or s.vol or s.many or s.flow != 100.0 then { s | err = at + "unsupported extrusion mode" }
     else if not s.hasZ or not s.hasH or s.h > s.z + 0.00000001 then { s | err = at + "missing/inconsistent layer annotation" }
     else if arc and (hasLetter 82 vs or valueOr 80 1.0 vs != 1.0) then { s | err = at + "only single-turn IJ arcs supported" }
     else
       centre = if arc then arcCentroid [s.x, s.y] [ex, ey] [valueOr 73 0.0 vs, valueOr 74 0.0 vs] (op == "G2")
                else Ok [(s.x + ex) / 2.0, (s.y + ey) / 2.0];
       case centre of
           Err why -> { s | err = at + why }
         | Ok c -> mass = e * ctx.factor;
             old = M.getOr [0.0, 0.0, 0.0, 0.0] s.obj s.acc;
             add = [mass, mass * ((c ! 0) + ctx.ox), mass * ((c ! 1) + ctx.oy), mass * (s.z - s.h / 2.0)];
             { moved | acc = M.insert s.obj (List.map (fn k -> (old ! k) + (add ! k)) [0, 1, 2, 3]) s.acc })
  else if deposition and List.has s.feat accepted and s.hasZ then { s | err = at + "model extrusion without an object label" }
  else moved.

# Per-object grams and plate-frame centres (modelled mouse ears included).
moments : String -> List (Int, String) -> F64 -> F64 -> List F64 -> Result (List (String, F64, List F64)) String .
moments text objects density diameter offset =
  r = diameter / 2.0;
  factor = density / 1000.0 * N.pi * (r * r);
  names = List.map (fn p -> (i, name) = p; name) objects;
  ok = List.len objects != 0 and List.len (L.unique names) == List.len names and List.all (fn name -> name != "") names;
  if List.len offset != 2 or not (List.all finite offset) then Err "invalid extruder offset" else
  if not ok then Err "object IDs and names must be nonempty and unique" else
  ids = List.fold (fn m p -> (i, name) = p; M.insert i name m) (M.empty O.int) objects;
  ctx = {ids = ids, single = (if List.len objects == 1 then names ! 0 else ""), factor = factor, ox = offset ! 0, oy = offset ! 1};
  start = {n = 0, x = 0.0, y = 0.0, obj = "", feat = "", relE = False, absXYZ = True, plane = "G17", mm = True,
           z = 0.0, hasZ = False, h = 0.0, hasH = False, tool = 0 - 1, many = False, vol = False, flow = 100.0,
           acc = List.fold (fn m name -> M.insert name [0.0, 0.0, 0.0, 0.0] m) (M.empty O.string) names, err = ""};
  final = List.fold (step ctx) start (String.lines text);
  if final.err != "" then Err final.err else
  results = List.map (fn name -> v = M.getOr [0.0, 0.0, 0.0, 0.0] name final.acc;
    (name, v ! 0, [(v ! 1) / (v ! 0), (v ! 2) / (v ! 0), (v ! 3) / (v ! 0)], List.all finite v and v ! 0 > 0.0)) names;
  case List.filter (fn t -> (name, m, c, good) = t; not good) results of
      (name, m, c, good) :: rest -> Err "{name}: no finite deposited mass"
    | [] -> Ok (List.map (fn t -> (name, m, c, good) = t; (name, m, c)) results).

# ---------------------------------------------------------------- the report
jreal : F64 -> J.Json .
jreal x = J.JReal (N.repr x).
# A number as Python's JSON reader and writer would give it back: integers stay integers.
renumber : J.Json -> J.Json .
renumber j = case j of J.JReal t -> (case Try.parseF64 t of Ok v -> jreal v | Err e -> j) | _ -> j.
renumberAll : J.Json -> J.Json .
renumberAll j = case J.items j of Ok xs -> J.JArr (List.map renumber xs) | Err e -> renumber j.
textOf : J.Json -> String .
textOf j = case j of J.JStr t -> t | _ -> "".
orEmpty : J.Json -> String -> List J.Json .
orEmpty obj key = case J.get key obj of Ok v -> (case J.items v of Ok xs -> xs | Err e -> []) | Err e -> [].
# One printed object: its deposited mass and centre moved into the assembly frame.
printed : List (String, F64, List F64) -> J.Json -> Result J.Json String .
printed found row =
  name = textOf (unwrap (J.get "name" row));
  case List.filter (fn t -> (n, m, c) = t; n == name) found of
      [] -> Err "missing object {name}"
    | (n, deposited, c) :: rest ->
        field "plate_to_assembly" row |>? rigidTransform |>? (fn m ->
          centre = apply m (c + [1.0]);
          measured = case J.get "measured_mass_g" row of Ok J.JNull -> Ok (0.0 - 1.0) | Ok v -> positiveOf "measured mass" v | Err e -> Ok (0.0 - 1.0);
          measured |>? (fn given ->
            Ok (J.JObj [("name", unwrap (J.get "name" row)), ("kind", J.JStr (if given > 0.0 then "measured" else "sliced")),
                        ("mass_g", jreal (if given > 0.0 then given else deposited)), ("center_mm", J.JArr (List.map jreal centre)),
                        ("deposited_mass_g", jreal deposited), ("center_basis", J.JStr "sliced-extrusion")]))).
# Every job's G-code is read here: the bytes, their hash and the moments.
job : String -> J.Json -> Result (List J.Json, J.Json) String .
job base j =
  rows = orEmpty j "objects";
  ids = List.map (fn r -> case J.get "id" r of Ok (J.JNum i) -> i | _ -> 0 - 1) rows;
  names = List.map (fn r -> case J.get "name" r of Ok (J.JStr t) -> t | _ -> "") rows;
  if List.any (fn i -> i < 0) ids or List.len (L.unique ids) != List.len rows then Err "object IDs must be unique nonnegative integers" else
  gcode = unwrap (J.get "gcode" j);
  path = if String.startsWith "/" (textOf gcode) then textOf gcode else "{base}/{textOf gcode}";
  case readBytes path of
      Err why -> Err "{path}: {why}"
    | Ok data -> (case Utf8.decode data of
          Err why -> Err "{path}: not UTF-8"
        | Ok text ->
            offset = case J.get "extruder_offset_xy_mm" j of Ok v -> reals v | Err e -> Ok [0.0, 0.0];
            field "density_g_cm3" j |>? positiveOf "density" |>? (fn density ->
            field "filament_diameter_mm" j |>? positiveOf "diameter" |>? (fn diameter ->
            offset |>? (fn off ->
            moments text (List.zip ids names) density diameter off |>? (fn found ->
            List.fold (fn acc r -> acc |>? (fn done -> printed found r |>? (fn c -> Ok (c :: done)))) (Ok []) rows |>? (fn rev ->
            Ok (List.rev rev, J.JObj [("gcode", gcode), ("sha256", J.JStr (Hex.encode (Sha256.bytes data)))]))))))).
hardware : J.Json -> Result J.Json String .
hardware row = field "mass_g" row |>? positiveOf "hardware mass" |>? (fn mass ->
  field "center_mm" row |>? (fn c ->
  Ok (J.JObj [("name", unwrap (J.get "name" row)), ("kind", J.JStr "hardware"), ("mass_g", jreal mass), ("center_mm", renumberAll c)]))).
# The checks every component passes, wherever it came from.
checkAll : List J.Json -> Result (List (F64, List F64)) String .
checkAll cs =
  names = List.map (fn c -> case J.get "name" c of Ok (J.JStr t) -> t | _ -> "") cs;
  if List.any (fn n -> n == "") names or List.len (L.unique names) != List.len names
  then Err "component names must be nonempty and unique across all jobs and hardware" else
  List.fold (fn acc c -> acc |>? (fn done ->
    field "mass_g" c |>? positiveOf "mass" |>? (fn m ->
    field "center_mm" c |>? reals |>? (fn centre ->
    if List.len centre != 3 or not (List.all finite centre) then Err "center_mm must contain three finite coordinates"
    else Ok ((m, centre) :: done))))) (Ok []) cs |>? (fn rev -> Ok (List.rev rev)).

# The sum Python's sum() gives for floats: compensated (Neumaier) after the first term.
pythonSum : List F64 -> F64 .
pythonSum xs = case xs of
    [] -> 0.0
  | first :: rest ->
      (total, c) = List.fold (fn acc x -> (f, comp) = acc; t = f + x;
        (t, comp + (if fabs f >= fabs x then (f - t) + x else (x - t) + f))) (first, 0.0) rest;
      if c != 0.0 and finite c then total + c else total.

limitations : List String .
limitations = ["Modeled mouse ears remain included; purge, support, brim and skirt excluded.",
  "Measured mass overrides retain sliced centres. Filament density, diameter and flow are estimates, not physical measurements.",
  "Rigid transforms are explicit; no automatic assembly placement, uncertainty bound, inertia or strength verdict."].

# The mass report for a coscad.slice-mass/1 manifest whose G-code paths are relative to base.
report : J.Json -> String -> Result J.Json String .
report manifest base =
  schema = case J.get "schema" manifest of Ok (J.JStr t) -> t | _ -> "";
  dialect = case J.get "dialect" manifest of Ok (J.JStr t) -> t | _ -> "";
  if schema != "coscad.slice-mass/1" then Err "expected coscad.slice-mass/1" else
  if dialect != "bambu-relative-e" then Err "only bambu-relative-e is supported" else
  jobs = List.fold (fn acc j -> acc |>? (fn done -> job base j |>? (fn r -> Ok (r :: done)))) (Ok []) (orEmpty manifest "jobs");
  jobs |>? (fn rev ->
  done = List.rev rev;
  parts = List.fold (fn acc r -> (cs, src) = r; List.rev cs + acc) [] done |> List.rev;
  sources = List.map (fn r -> (cs, src) = r; src) done;
  extra = List.fold (fn acc h -> acc |>? (fn got -> hardware h |>? (fn c -> Ok (c :: got)))) (Ok []) (orEmpty manifest "hardware");
  extra |>? (fn hw ->
  components = parts + List.rev hw;
  checkAll components |>? (fn masses ->
  if List.len masses == 0 then Err "no components" else
  total = pythonSum (List.map (fn p -> (m, c) = p; m) masses);
  ref = (masses ! 0) |> (fn p -> (m, c) = p; c);
  moment = List.fold (fn acc p -> (m, c) = p; List.map (fn k -> (acc ! k) + m * ((c ! k) - (ref ! k))) [0, 1, 2]) [0.0, 0.0, 0.0] masses;
  centre = List.map (fn k -> (ref ! k) + (moment ! k) / total) [0, 1, 2];
  if not (finite total) or not (List.all finite centre) then Err "mass moment overflow" else
  Ok (J.JObj [("schema", J.JStr "coscad.mass-report/1"), ("basis", J.JStr "sliced-extrusion-plus-explicit-hardware"),
              ("mass_g", jreal total), ("center_mm", J.JArr (List.map jreal centre)), ("components", J.JArr components),
              ("sources", J.JArr sources), ("limitations", J.JArr (List.map J.JStr limitations))])))).
