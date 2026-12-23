# Intent: prepare print projects from each model's job table: the four flattened presets, the Bambu
# 3MF project (one object per part at its plate position) and, for multi-part plates,
# layout.json. Fixed layouts (two-hand top, TT propellers, tank) use the tables the models'
# prepare_slice.py held; the boats one hull per plate; the bolted gliders join each part's
# mouse-ear pads with CoScad and turn it to the angle that fits the plate best. Nothing here
# slices or contacts a printer.
#
#   sol scripts/prepare-projects.sol [--coscad PATH] MODEL-DIR [JOB ...]
B = use "sol/lib/base".
C = use "sol/lib/cli".
D = use "sol/lib/digest".
J = use "std/jsondoc".
P = use "sol/lib/proc".
M = use "std/sortedmap".
O = use "std/order".
L = use "std/list".
N = use "../models/lib/num".
S = use "lib/stl".
X = use "lib/project3mf".
G = use "../models/bolted-glider-balanced/provenance".
T = use "../models/lib/tools".
query argv = T.query argv.
check : Bool -> String -> Unit .
check ok why = if ok then Unit else error why.
fixed4 : F64 -> String .
fixed4 x = X.fixedPy 4 x.

# ---------------------------------------------------------------- fixed layouts
a1 = ["Bambu Lab A1 0.4 nozzle","Bambu PLA Basic @BBL A1","Bambu Lab A1","0.20mm Standard @BBL A1"].
x1c = ["Bambu Lab X1 Carbon 0.4 nozzle","Bambu PLA Basic @BBL X1C","Bambu Lab X1 Carbon","0.20mm Standard @BBL X1C"].
p1s = ["Bambu Lab P1S 0.4 nozzle","Bambu PLA Basic @BBL P1S 0.4 nozzle","Bambu Lab P1S","0.20mm Standard @BBL X1C"].
x1cFine = ["Bambu Lab X1 Carbon 0.4 nozzle","Bambu PLA Basic @BBL X1C","Bambu Lab X1 Carbon","0.12mm Fine @BBL X1C"].
plain = [("enable_support","0"),("support_on_build_plate_only","1"),("only_one_wall_top","0"),
         ("sparse_infill_pattern","zig-zag"),("brim_object_gap","0.1")].
grid : List Int -> List Int -> List (Int, Int) .
grid xs ys = List.concat (List.map (fn y -> List.map (fn x -> (x, y)) xs) ys).
named : String -> List (Int, Int) -> List (String, (Int, Int)) .
named part spots = List.map (fn at -> (part, at)) spots.
fixedJobs : String -> List String .
fixedJobs model = case model of
    "two-hand-top" -> ["a1-top","a1-stems"]
  | "tt-propellers" -> ["x1c-props"]
  | "tank-model-2020" -> ["x1c-bed1","x1c-bed2","p1s-bed2"]
  | _ -> [].
# Per model: baseline project folder, layer height, project stem and plate label.
fixedModel : String -> (String, String, String, String) .
fixedModel model = case model of
    "two-hand-top" -> ("models/print-in-place-globe","0.2","top","two-hand top")
  | "tt-propellers" -> ("models/print-in-place-globe/p1s","0.12","props","TT propellers")
  | "tank-model-2020" -> ("models/print-in-place-globe/p1s","0.2","tank","tank")
  | _ -> error "unknown model: {model}".
# Per job: parts (stl/NAME.stl) at plate centres in mm, the process settings, the profile
# (machine, filament, printer model, process) and the excluded front-left corner.
fixedJob : String -> String -> (List (String, (Int, Int)), List (String, String), List String, (Int, Int)) .
fixedJob model job = case job of
    "a1-top" -> (named "body_print" [(105,128)] + named "stem_print" [(215,128)],
        plain + [("wall_loops","4"),("sparse_infill_density","100%"),("top_shell_layers","5"),("bottom_shell_layers","5"),
                 ("brim_type","outer_only"),("brim_width","3")], a1, (0,0))
  | "a1-stems" -> (named "stem-fit15_print" [(88,128)] + named "stem-fit10_print" [(128,128)] + named "stem-fit05_print" [(168,128)],
        plain + [("wall_loops","4"),("sparse_infill_density","15%"),("sparse_infill_pattern","gyroid"),("top_shell_layers","5"),
                 ("bottom_shell_layers","5"),("brim_type","no_brim"),("brim_width","0")], a1, (0,0))
  | "x1c-props" -> (named "P3-60" [(60,110)] + named "P2-50" [(130,110)] + named "P3-50" [(195,110)] + named "P4-40" [(60,185)] +
                    named "shaft-coupon" [(140,185)],
        [("enable_support","1"),("support_type","tree(auto)"),("support_on_build_plate_only","1"),("only_one_wall_top","0"),
         ("sparse_infill_pattern","zig-zag"),("brim_object_gap","0.1"),("wall_loops","3"),("sparse_infill_density","100%"),
         ("top_shell_layers","5"),("bottom_shell_layers","5"),("brim_type","outer_only"),("brim_width","3")], x1cFine, (18,28))
  | "x1c-bed1" -> (named "panel_wall" [(45,85),(125,85),(205,85),(45,165)] + named "panel_floor" [(125,165)] +
                   named "bracket" (grid [45,90,135,180,225] [27] + grid [185,230] [150] + grid [30,75,120,165,210] [225]),
        plain + [("wall_loops","4"),("sparse_infill_density","100%"),("top_shell_layers","5"),("bottom_shell_layers","5"),
                 ("brim_type","no_brim"),("brim_width","0")], x1c, (18,28))
  | _ -> if job == "x1c-bed2" or job == "p1s-bed2" then
      (named "rail100" (grid [70,105,140,175] [90]) + named "rail60" (grid [70,105,140,175] [125,160]) +
       named "bracket" (grid [40,95,150,205] [215]),
       plain + [("wall_loops","3"),("sparse_infill_density","25%"),("sparse_infill_pattern","gyroid"),("top_shell_layers","4"),
                ("bottom_shell_layers","4"),("brim_type","outer_only"),("brim_width","5")], if job == "x1c-bed2" then x1c else p1s, (18,28))
    else error "unknown {model} job: {job}".
# Inside the plate with a 6 mm margin, clear of the excluded corner; answers the box.
bounds : (Int, Int) -> String -> (F64, F64) -> (Int, Int) -> (F64, F64, F64, F64) .
bounds exclude name size at =
  (w, d) = size;
  (cx, cy) = at;
  (ex, ey) = exclude;
  left = F64.ofInt cx - w / 2.0;
  right = F64.ofInt cx + w / 2.0;
  bottom = F64.ofInt cy - d / 2.0;
  top = F64.ofInt cy + d / 2.0;
  if left < 6.0 or bottom < 6.0 or right > 250.0 or top > 250.0 then error "{name} leaves build plate margin"
  else if left < F64.ofInt ex + 6.0 and bottom < F64.ofInt ey + 6.0 then error "{name} enters exclusion corner"
  else (left,right,bottom,top).
apart : F64 -> (F64, F64, F64, F64) -> (F64, F64, F64, F64) -> Bool .
apart gap a b =
  (left,right,bottom,top) = a;
  (x0,x1,y0,y1) = b;
  right + gap <= x0 or x1 + gap <= left or top + gap <= y0 or y1 + gap <= bottom.
lookup : String -> List (String, String) -> String .
lookup key pairs = List.fold (fn acc p -> (k, v) = p; if k == key then v else acc) "" pairs.
# Copy the staged outputs into the job folder.
publishJob : String -> String -> List String -> Unit .
publishJob stage folder names =
  _ = X.mkdirs "{folder}/presets";
  _ = List.map (fn n -> X.copyFile "{stage}/{n}" "{folder}/{n}") names;
  Unit.
presetFiles : List String .
presetFiles = List.map (fn n -> "presets/{n}.json") ["machine","process","filament","project"].
prepareFixed : String -> String -> String -> String -> Unit .
prepareFixed repo root model job =
  (layout, extras, profile, exclude) = fixedJob model job;
  (baseline, height, stem, label) = fixedModel model;
  overrides = X.fields (X.update (J.JObj []) (X.strPairs extras));
  names = L.unique (List.map (fn e -> (n, at) = e; n) layout);
  meshes = List.fold (fn m n -> (vs, faces) = X.loadMesh "{root}/stl/{n}.stl"; M.insert n (X.centred vs, faces) m) (M.empty O.string) names;
  mesh = fn n -> M.getOr ([], []) n meshes;
  boxes = List.map (fn e -> (n, at) = e; (vs, faces) = mesh n; bounds exclude n (X.extents vs) at) layout;
  gap = if lookup "brim_type" extras == "no_brim" then 3.0 else 3.0 + 2.0 * unwrap (Try.parseF64 (lookup "brim_width" extras));
  _ = List.fold (fn previous box ->
    if List.all (apart gap box) previous then box :: previous else error "parts too close on {job}") [] boxes;
  stage = tempDir "coscad-fixed-project";
  _ = X.mkdirs "{stage}/presets";
  project = X.fixedPresets "{stage}/presets" "{repo}/{baseline}" profile overrides height;
  (counts, objects) = List.fold (fn st e -> (seen, rev) = st; (n, at) = e; (cx, cy) = at;
      k = M.getOr 0 n seen + 1;
      (vs, faces) = mesh n;
      (M.insert n k seen, ("{n}_{k}", vs, faces, "{cx} {cy}") :: rev)) (M.empty O.string, []) layout;
  (model3, config) = X.projectXml 6 True "{label} {job}" (List.rev objects);
  archive = "{stem}-project.3mf";
  _ = X.packProject stage archive model3 config project;
  placed = J.JArr (List.map (fn e -> (n, at) = e; (cx, cy) = at; J.JObj [("part",J.JStr n),("centre_mm",J.nums [cx, cy])]) layout);
  _ = X.put "{stage}/layout.json" (X.indented 1 placed + "\n");
  _ = publishJob stage "{root}/{job}" ([archive,"layout.json"] + presetFiles);
  print "Prepared {job} {List.len layout} objects".

# ---------------------------------------------------------------- boats
boatJobs model = case model of
    "beach-monohull" -> ["p1s-pla","a1-pla","x1c-pla"]
  | "beach-outrigger" -> ["p1s-pla","p1s-petg","a1-pla","a1-petg","x1c-pla","x1c-petg"]
  | "twin-boat-trials" -> ["monohull","outrigger"]
  | _ -> [].
# One hull per plate, as the model's own STL (not re-centred), from the print-in-place
# globe's reference process (P1S folder for the P1S and X1C) with the boat's overrides.
prepareBoat : String -> String -> String -> String -> Unit .
prepareBoat repo root model job =
  twin = model == "twin-boat-trials";
  mono = model == "beach-monohull";
  printer = if job == "monohull" or String.startsWith "p1s-" job then "P1S"
            else if String.startsWith "x1c-" job then "X1C" else "A1";
  spool = if String.endsWith "-petg" job then "PETG HF" else "PLA Basic";
  nozzle = if printer == "P1S" then " 0.4 nozzle" else "";
  stem = if twin then job else model;
  label = if twin then "{job} buoyancy trial" else "{model} {job}";
  (cx, cy) = if twin or printer == "A1" then (128,128) else (if mono then 128 else 134,136);
  wall = if mono then "8" else "6";
  brim = if twin then "3" else if mono then "5" else "4";
  options = [("wall_loops",wall),("sparse_infill_density","100%"),("sparse_infill_pattern","zig-zag"),
             ("top_shell_layers","6"),("bottom_shell_layers","6"),("enable_support","0"),
             ("support_on_build_plate_only","1"),("brim_type","outer_only"),("brim_width",brim),
             ("brim_object_gap","0.1"),("only_one_wall_top","0")];
  overrides = X.strPairs options + [("outer_wall_speed",J.strs ["35"])];
  filamentName = "Bambu {spool} @BBL {printer}{nozzle}";
  height = if twin then "0.16" else "0.2";
  temperature = if mono then "225" else "";
  printerModel = if printer == "X1C" then "Bambu Lab X1 Carbon" else "Bambu Lab {printer}";
  machineName = printerModel + " 0.4 nozzle";
  globe = "{repo}/models/print-in-place-globe";
  baseline = if printer == "A1" then globe else "{globe}/p1s";
  facets = S.load "{root}/{stem}.stl";
  _ = check (S.watertight facets) "Open hull mesh: {stem}";
  (vs, faces) = X.merged facets;
  machine = X.machineWithTemplates machineName;
  project = X.readJson "{baseline}/presets/project.json";
  process = X.readJson "{baseline}/presets/process.json";
  spoolPreset = if twin then X.readJson "{baseline}/presets/filament.json" else X.flatten "filament" filamentName;
  filament = if temperature == "" then spoolPreset else
    X.update spoolPreset (List.concat (List.map (fn key -> case J.get key spoolPreset of
        Ok (J.JArr xs) -> [(key, J.strs (List.map (fn x -> temperature) xs))]
      | Ok other -> error "{key} is not a list"
      | Err e -> []) ["nozzle_temperature","nozzle_temperature_initial_layer"]));
  known = List.map (fn p -> (k, v) = p; k) (X.fields process);
  _ = check (List.all (fn p -> (k, v) = p; List.has k known or k == "brim_type") overrides) "Boat override absent from reference profile";
  tuned = X.update process (overrides + X.strPairs [("layer_height",height),("initial_layer_print_height","0.2")]);
  stage = tempDir "coscad-boat-project";
  _ = X.mkdirs "{stage}/presets";
  folded = X.finishProject "{stage}/presets" project [("machine",machine),("process",tuned),("filament",filament)] overrides;
  final = if twin then folded else X.update folded [("filament_settings_id",J.strs [filamentName]),("printer_settings_id",J.JStr machineName)];
  _ = check (X.field "printer_model" final == J.JStr printerModel) "Wrong machine in source project: {X.compact (X.field "printer_model" final)}";
  _ = X.put "{stage}/presets/project.json" (X.indented 2 final + "\n");
  (model3, config) = X.projectXml 7 False label [(stem, vs, faces, "{cx} {cy}")];
  archive = "{stem}-project.3mf";
  _ = X.packProject stage archive model3 config final;
  _ = publishJob stage "{root}/{job}" ([archive] + presetFiles);
  print (if twin then "Prepared {job} for {printer}" else "Prepared {job} {printer} {filamentName}").

# ---------------------------------------------------------------- gliders
gliderJobs = ["a1-wing-right","p1s-wing-left","x1c-fuselage","a1-tail"].
p1sExtras = ["p1s-wing-right","p1s-tail"].
side : F64 .
side = 256.0.
pad : F64 .
pad = 5.0.
gliderCommon = [("enable_support","0"),("support_on_build_plate_only","1"),("only_one_wall_top","0"),("brim_type","no_brim"),
  ("brim_width","0"),("brim_object_gap","0.1"),("sparse_infill_pattern","gyroid"),("top_shell_thickness","0"),("bottom_shell_thickness","0")].
gliderShells job = if String.endsWith "-fuselage" job
  then [("wall_loops","2"),("sparse_infill_density","8%"),("top_shell_layers","3"),("bottom_shell_layers","3")]
  else [("wall_loops","2"),("sparse_infill_density","8%"),("top_shell_layers","3"),("bottom_shell_layers","2")].
gliderProfile job = case (String.split 45 job) ! 0 of
    "a1" -> (a1, False) | "p1s" -> (p1s, True) | "x1c" -> (x1c, True) | other -> error "unknown printer: {other}".
digest root name = unwrap (D.sha256File "{root}/{name}").
geometry root =
  rows = G.entries "{root}/meshes.json";
  _ = G.requireKeys (["design.sol","design.json"] + G.geometryFiles (G.sourceFiles root)) rows;
  _ = G.requireFresh root rows;
  rows.
# The right-hand side of a one-definition CoScad source (`main = ...`, comments aside).
mainOf : String -> String .
mainOf path =
  lines = List.filter (fn l -> String.trim l != "" and not (String.startsWith "//" (String.trim l))) (String.lines (readPath path));
  case lines of
    [one] -> if String.startsWith "main =" one then String.trim (String.slice one 6 (String.len one)) else error "{path}: expected main = ..."
  | _ -> error "{path}: expected one definition".
near : F64 -> F64 -> Bool .
near a b = N.abs (a - b) <= 0.0001.
# The part with its mouse-ear pads joined on (CoScad union of both sources), one
# watertight piece, centred on the bed.
eared : String -> String -> String -> String -> (List (List F64), List (Int, Int, Int)) .
eared compiler stage root part =
  src = "{stage}/{part}-eared.coscad";
  mesh = "{stage}/{part}-eared.stl";
  _ = X.put src "main = ({mainOf "{root}/{part}.coscad"}) ⊕ ({mainOf "{root}/ears-{part}.coscad"})\n";
  _ = query [compiler,"stl",src,"-o",mesh];
  facets = S.load mesh;
  _ = check (S.watertight facets and S.components facets == 1) "{part}: ears not joined";
  # The union spans exactly the part and its pads as the model's meshes have them.
  _ = if exists "{root}/{part}.stl" and exists "{root}/ears-{part}.stl" then
        a = S.bounds (S.load "{root}/{part}.stl"); b = S.bounds (S.load "{root}/ears-{part}.stl"); u = S.bounds facets;
        expect = List.map (fn k -> if k < 3 then S.fmin (a ! k) (b ! k) else S.fmax (a ! k) (b ! k)) (List.range 0 5);
        check (List.all (fn k -> near (u ! k) (expect ! k)) (List.range 0 5)) "{part}: joined mesh does not span {part}.stl and ears-{part}.stl"
      else Unit;
  (vs, faces) = X.merged facets;
  (X.centred vs, faces).
# 2D convex hull (monotone chain; collinear points dropped), as scipy's ConvexHull keeps them.
cross2 : (F64, F64) -> (F64, F64) -> (F64, F64) -> F64 .
cross2 o a b = (ox, oy) = o; (ax, ay) = a; (bx, by) = b; (ax - ox) * (by - oy) - (ay - oy) * (bx - ox).
pointOrder : (F64, F64) -> (F64, F64) -> O.Ordering .
pointOrder p q = (px, py) = p; (qx, qy) = q;
  if px < qx then O.Less else if px > qx then O.Greater else if py < qy then O.Less else if py > qy then O.Greater else O.Equal.
popWhile : (chain : List (F64, F64) | measure chain) -> (F64, F64) -> List (F64, F64) .
popWhile chain p = case chain of
    b :: tail -> (case tail of a :: _ -> if cross2 a b p <= 0.0 then popWhile tail p else chain | [] -> chain)
  | [] -> chain.
halfHull : List (F64, F64) -> List (F64, F64) .
halfHull pts = List.fold (fn chain p -> p :: popWhile chain p) [] pts.
# Equal points are neighbours once sorted. The language has no (==) for decimals inside
# a pair, so pointOrder, which sorted them, also says which are equal.
dropRepeats : List (F64, F64) -> List (F64, F64) .
dropRepeats sorted = List.rev (List.fold (fn kept p -> case kept of
    q :: _ -> (case pointOrder q p of O.Equal -> kept | _ -> p :: kept)
  | [] -> [p]) [] sorted).
hull : List (F64, F64) -> List (F64, F64) .
hull pts =
  sorted = dropRepeats (L.sortWith pointOrder pts);
  lower = halfHull sorted;
  upper = halfHull (List.rev sorted);
  List.drop 1 lower + List.drop 1 upper.
fmin = S.fmin.
fmax = S.fmax.
radians : F64 -> F64 .
radians d = d * (N.pi / 180.0).
spanOf : List (F64, F64) -> (F64, F64, F64, F64) .
spanOf ps = case ps of
    [] -> error "empty hull"
  | p0 :: rest -> (x0, y0) = p0;
    List.fold (fn acc p -> (a, b, c, d) = acc; (x, y) = p; (fmin a x, fmax b x, fmin c y, fmax d y)) (x0, x0, y0, y0) rest.
cornered : (F64, F64) -> List (F64, F64) -> F64 -> F64 -> Bool .
cornered corner ps dx dy = (cx, cy) = corner; List.any (fn p -> (x, y) = p; x + dx < cx + pad and y + dy < cy + pad) ps.
# place_one: the best z turn (0.0 to 179.5 degrees in half degrees) and centre for one
# part on its own plate: the most slack, slid away from an excluded corner if there is room.
placeOne : List (List F64) -> Bool -> (F64, F64, F64, F64) .
placeOne vs corner =
  pts = hull (List.map (fn v -> (v ! 0, v ! 1)) vs);
  limit = side - 2.0 * pad;
  best = List.fold (fn best a10 ->
      deg = F64.ofInt a10 / 10.0;
      a = radians deg;
      c = N.cos a; s = N.sin a;
      p = List.map (fn q -> (x, y) = q; (x * c + y * (0.0 - s), x * s + y * c)) pts;
      (lo0, hi0, lo1, hi1) = spanOf p;
      w = hi0 - lo0; d = hi1 - lo1;
      if w > limit or d > limit then best else
        c0 = side / 2.0 - (lo0 + hi0) / 2.0;
        c1 = side / 2.0 - (lo1 + hi1) / 2.0;
        hit = corner and cornered (18.0, 28.0) p c0 c1;
        (sx, sy) = if hit then (side - pad - hi0 - c0, side - pad - hi1 - c1) else (0.0, 0.0);
        if hit and cornered (18.0, 28.0) (List.map (fn q -> (x, y) = q; (x + c0, y + c1)) p) sx sy then best else
          slack = fmin (limit - w) (limit - d);
          (bs, ba, bx, by) = best;
          if ba < 0.0 or slack > bs then (slack, deg, c0 + sx, c1 + sy) else best) (0.0, 0.0 - 1.0, 0.0, 0.0) (List.map (fn i -> 5 * i) (List.range 0 359));
  (bs, ba, bx, by) = best;
  if ba < 0.0 then error "does not fit the plate" else best.
# Turned about z (as trimesh's rotation matrix, whose zz term is cos + (1 - cos)) and moved.
turned : F64 -> F64 -> F64 -> List (List F64) -> List (List F64) .
turned deg x y vs =
  a = radians deg;
  c = N.cos a; s = N.sin a;
  zz = c + (1.0 - c);
  List.map (fn v -> [((v ! 0) * c + (v ! 1) * (0.0 - s)) + x, ((v ! 0) * s + (v ! 1) * c) + y, (v ! 2) * zz]) vs.
# numpy round(x, 2): half to even on x * 100.
round2 : F64 -> F64 .
round2 x =
  y = x * 100.0;
  k = Num.floor y;
  f = y - F64.ofInt k;
  r = if f > 0.5 then k + 1 else if f < 0.5 then k else if k % 2 == 0 then k else k + 1;
  F64.ofInt r / 100.0.
reals : List F64 -> J.Json .
reals xs = J.JArr (List.map X.jfloat xs).
# The glider plate: presets, project, layout.json and each part's placed STL, staged.
exportGlider : String -> String -> String -> String -> String -> List String -> Unit .
exportGlider compiler repo root job stage parts =
  (profile, corner) = gliderProfile job;
  overrides = X.fields (X.update (J.JObj (X.strPairs gliderCommon)) (X.strPairs (gliderShells job)));
  meshes = List.map (fn p -> (p, eared compiler stage root p)) parts;
  placed = case meshes of
      [(p, m)] -> (vs, faces) = m; (slack, ang, x, y) = placeOne vs corner; [(p, vs, faces, ang, x, y)]
    | [(p1, m1), (p2, m2)] ->
      (v1, f1) = m1; (v2, f2) = m2;
      (w1, d1) = X.extents v1; (w2, d2) = X.extents v2;
      [(p1, v1, f1, 0.0, pad + 30.0 + w1 / 2.0, side / 2.0), (p2, v2, f2, 0.0, pad + 30.0 + w1 + 15.0 + w2 / 2.0, side / 2.0)]
    | _ -> error "a glider plate holds one part or the stab and fin";
  onPlate = List.map (fn e -> (p, vs, faces, ang, x, y) = e;
      mm = turned ang x y vs;
      b = X.boundsOf mm;
      _ = check ((b ! 0) >= pad - 0.000001 and (b ! 1) >= pad - 0.000001 and (b ! 3) <= side - pad + 0.000001 and (b ! 4) <= side - pad + 0.000001)
            "{job}: {p} leaves the plate margin";
      _ = check (not corner or not (cornered (18.0, 28.0) (List.map (fn v -> (v ! 0, v ! 1)) mm) 0.0 0.0)) "{job}: {p} enters the exclusion corner";
      (p, mm, faces, ang, x, y, b)) placed;
  boxes = List.map (fn e -> (p, mm, faces, ang, x, y, b) = e; b) onPlate;
  _ = List.fold (fn previous a ->
      clear = List.all (fn o -> (a ! 3) + 5.0 <= (o ! 0) or (o ! 3) + 5.0 <= (a ! 0) or (a ! 4) + 5.0 <= (o ! 1) or (o ! 4) + 5.0 <= (a ! 1)) previous;
      if clear then a :: previous else error "{job}: parts too close") [] boxes;
  _ = X.mkdirs "{stage}/presets";
  project = X.fixedPresets "{stage}/presets" "{repo}/models/print-in-place-globe" profile overrides "0.2";
  objects = List.map (fn e -> (p, mm, faces, ang, x, y, b) = e;
      c0 = ((b ! 0) + (b ! 3)) / 2.0; c1 = ((b ! 1) + (b ! 4)) / 2.0;
      (p, X.shift [X.neg c0, X.neg c1, X.neg 0.0] mm, faces, "{fixed4 c0} {fixed4 c1}")) onPlate;
  (model3, config) = X.projectXml 6 True "bolted glider {job}" objects;
  _ = X.packProject stage "glider-project.3mf" model3 config project;
  _ = List.map (fn e -> (p, mm, faces, ang, x, y, b) = e;
      fs = X.facetsOf mm faces;
      put = PipelineSpec [P.spec ["cat"]] (PipeBytes (S.encode (List.map S.computedNormal fs) fs)) (PipePublish "{stage}/{p}-on-plate.stl" True) PipeOutputInherit 0 PipeFail;
      case Proc.pipeline put of Ok (PipelineResult 0 _ _ _) -> Unit | other -> error "cannot write {p}-on-plate.stl: {other}") onPlate;
  rows = List.map (fn e -> (p, mm, faces, ang, x, y, b) = e;
      J.JObj [("part",J.JStr p),("rotation_deg",X.jfloat ang),("centre_mm",reals [x, y]),
              ("bounds_mm",J.JArr [reals (List.map round2 (List.take 3 b)), reals (List.map round2 (List.drop 3 b))]),
              ("mesh_volume_mm3",X.jfloat (X.meshVolume (X.facetsOf mm faces)))]) onPlate;
  _ = X.put "{stage}/layout.json" (X.indented 1 (J.JArr rows) + "\n");
  summary = String.join ", " (List.map (fn e -> (p, mm, faces, ang, x, y, b) = e;
      "'{p}': ({N.repr (round2 (ang * 10.0) / 10.0)}, [{Num.round x}, {Num.round y}])") onPlate);
  print "Prepared {job} \{{summary}\}".
prepareGlider : String -> String -> String -> String -> String -> Unit .
prepareGlider compiler repo root model job =
  balanced = model == "bolted-glider-balanced";
  extra = List.has job p1sExtras;
  folder = "{root}/{job}";
  guard = fn unused -> if extra then
    ProcessResult code msg why = unwrap (Proc.query (P.spec ["test","!","-e","{folder}/print-run.json"]));
    if code == 0 then Unit else error "Existing dispatch prevents rebuilding this job"
    else Unit;
  _ = guard Unit;
  producers = ["../../scripts/prepare-projects.sol","provenance.sol"];
  source = ["meshes.json"] + producers;
  fingerprint = fn name -> (name,J.JStr (digest root name));
  initial = if balanced then List.map fingerprint source else [];
  checked = if balanced then geometry root else [];
  parts = if String.endsWith "-tail" job then ["stab","fin"]
          else if String.endsWith "-fuselage" job then ["fuselage"]
          else [if String.endsWith "-right" job then "wing-right" else "wing-left"];
  stage = tempDir "coscad-glider-project";
  _ = exportGlider compiler repo root job stage parts;
  _ = if balanced and (geometry root != checked or List.map fingerprint source != initial) then error "glider inputs changed during preparation" else Unit;
  _ = guard Unit;
  outputs = ["glider-project.3mf","layout.json"] + presetFiles + List.map (fn p -> "{p}-on-plate.stl") parts;
  _ = publishJob stage folder outputs;
  if balanced then
    _ = guard Unit;
    _ = if geometry root == checked and List.map fingerprint source == initial then Unit else error "glider inputs changed before receipt";
    # The receipt hashes the meshes, the prepared project and the scripts that produced it.
    names = ["meshes.json","{job}/glider-project.3mf","{job}/layout.json"] +
      List.map (fn n -> "{job}/presets/{n}") (List.filter (String.endsWith ".json") (ls "{folder}/presets")) + producers;
    generated = List.map fingerprint names;
    receipt = "{stage}/prepared-inputs.json";
    _ = G.publish receipt generated;
    X.copyFile receipt "{folder}/prepared-inputs.json"
  else Unit.

# ---------------------------------------------------------------- command line
usage = "usage: prepare-projects.sol [--coscad PATH] MODEL-DIR [JOB ...]".
run : List String -> Unit .
run argv =
  if List.has "--help" argv or List.has "-h" argv then print usage else
    opts = unwrap (C.parse [C.Option "coscad" "" C.One] argv);
    compiler = C.valueOr "coscad" "coscad" opts;
    case C.operands opts of
      directory :: chosen ->
        root = String.trim (query ["realpath",directory]);
        repo = String.trim (query ["realpath","{root}/../.."]);
        model = B.baseName root;
        boats = boatJobs model;
        glider = List.has model ["bolted-glider","bolted-glider-balanced"];
        optional = if model == "bolted-glider-balanced" then List.filter (fn job -> List.has job chosen) p1sExtras else [];
        fixed = fixedJobs model;
        jobs = if glider then gliderJobs + optional else if boats != [] then boats else if fixed != [] then fixed
               else error "unknown model: {model}";
        _ = List.map (fn job -> if List.has job jobs then Unit else error "unknown {model} job: {job}") chosen;
        selected = List.filter (fn job -> chosen == [] or List.has job chosen) jobs;
        _ = List.map (fn job ->
              if glider then prepareGlider compiler repo root model job
              else if boats != [] then prepareBoat repo root model job
              else prepareFixed repo root model job) selected;
        Unit
    | [] -> error usage.
>! run (args Unit).
