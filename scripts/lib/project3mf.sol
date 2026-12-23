# Bambu project files for the prepared print jobs (scripts/prepare-projects.sol): system
# presets flattened along their `inherits` chains with the printer's G-code templates, the
# JSON text Python's json module writes, STL meshes merged and measured as trimesh does,
# and the 3MF project archive (model, model settings, project settings) packed with zip.
# Reads Bambu Studio's installed profiles; it never talks to a printer.
J = use "std/jsondoc".
M = use "std/sortedmap".
O = use "std/order".
Opt = use "std/option".
L = use "std/list".
P = use "sol/lib/proc".
N = use "../../models/lib/num".
S = use "stl".

# ---------------------------------------------------------------- processes and files
checked : List String -> Unit .
checked argv = case Proc.streamNow (P.spec argv) of
    Ok 0 -> Unit
  | Ok code -> error "exit {code}: {String.join " " argv}"
  | Err why -> error (str why).
output : List String -> String .
output argv = unwrap (P.output (Proc.query (P.spec argv))).
# Write text now (the zip and the slicer read it within the same statement).
put : String -> String -> Unit .
put path text =
  bytes = unwrap (Utf8.encode text);
  spec = PipelineSpec [P.spec ["cat"]] (PipeBytes bytes) (PipePublish path True) PipeOutputInherit 0 PipeFail;
  case Proc.pipeline spec of Ok (PipelineResult 0 _ _ _) -> Unit | other -> error "cannot write {path}: {other}".
copyFile : String -> String -> Unit .
copyFile src dest = case Fs.copyPublishNow src dest 65536 True of
    Ok bytes -> Unit
  | Err why -> error "cannot copy {src} to {dest}: {why}".
mkdirs : String -> Unit .
mkdirs dir = checked ["mkdir","-p",dir].
home : Unit -> String .
home u = case unwrap (Env.get "HOME") of EnvText h -> h | EnvMissing -> error "HOME is not set".

# ---------------------------------------------------------------- Python json text
hex4 : Int -> String .
hex4 n = String.join "" (List.map (fn k -> String.sub "0123456789abcdef" ((n / k) % 16) 1) [4096,256,16,1]).
# UTF-8 bytes to code points (the text comes from valid JSON or from this program).
codePoints : String -> List Int .
codePoints t =
  (left, cp, out) = List.fold (fn st b -> (left, cp, out) = st;
      if left > 1 then (left - 1, cp * 64 + b % 64, out)
      else if left == 1 then (0, 0, (cp * 64 + b % 64) :: out)
      else if b < 128 then (0, 0, b :: out)
      else if b >= 240 then (3, b % 8, out)
      else if b >= 224 then (2, b % 16, out)
      else (1, b % 32, out)) (0, 0, []) (String.codes t);
  List.rev out.
# json.dumps escapes quote, backslash and everything outside space..tilde (ensure_ascii).
escapeCode : Int -> String .
escapeCode c = case c of
    34 -> "\\\"" | 92 -> "\\\\" | 10 -> "\\n" | 13 -> "\\r" | 9 -> "\\t" | 8 -> "\\b" | 12 -> "\\f"
  | _ -> if c >= 32 and c <= 126 then String.fromCode c
         else if c > 65535 then "\\u{hex4 (55296 + (c - 65536) / 1024)}\\u{hex4 (56320 + (c - 65536) % 1024)}"
         else "\\u{hex4 c}".
plainByte : Int -> Bool .
plainByte c = c >= 32 and c <= 126 and c != 34 and c != 92.
quote : String -> String .
quote t = if List.all plainByte (String.codes t) then "\"{t}\"" else "\"{String.join "" (List.map escapeCode (codePoints t))}\"".
# Python floats print as repr ("46.0" for a whole value); ints stay ints.
scalar : J.Json -> String .
scalar j = case j of
    J.JNull -> "null" | J.JBool True -> "true" | J.JBool False -> "false"
  | J.JNum n -> str n
  | J.JReal t -> N.repr (unwrap (Try.parseF64 t))
  | J.JStr t -> quote t
  | _ -> error "json: not a scalar".
JTok = Type (JVal v | JRaw s).
joinToks : JTok -> (xs : List JTok | measure xs) -> List JTok -> List JTok .
joinToks sep xs tail = case xs of
    [] -> tail
  | [x] -> x :: tail
  | x :: rest -> x :: sep :: joinToks sep rest tail.
joinObjToks : JTok -> (kvs : List (String, J.Json) | measure kvs) -> String -> List JTok -> List JTok .
joinObjToks sep kvs prefix tail = case kvs of
    [] -> tail
  | [(k, v)] -> JRaw (prefix + quote k + ": ") :: JVal v :: tail
  | (k, v) :: rest -> JRaw (prefix + quote k + ": ") :: JVal v :: sep :: joinObjToks sep rest prefix tail.
# json.dumps(value): ", " and ": " separators on one line.
compact : J.Json -> String .
compact j0 =
  (_, out) = Sys.loop ([JVal j0], []) (fn st ->
    (work, acc) = st;
    case work of
        [] -> (False, ([], acc))
      | JRaw s :: rest -> (True, (rest, s :: acc))
      | JVal (J.JArr xs) :: rest -> (True, (JRaw "[" :: joinToks (JRaw ", ") (List.map JVal xs) (JRaw "]" :: rest), acc))
      | JVal (J.JObj kvs) :: rest -> (True, (JRaw "\{" :: joinObjToks (JRaw ", ") kvs "" (JRaw "\}" :: rest), acc))
      | JVal other :: rest -> (True, (rest, scalar other :: acc)));
  String.join "" (List.rev out).
JInd = Type (IV ind v | IR s).
joinIndArr : String -> String -> (xs : List J.Json | measure xs) -> List JInd -> List JInd .
joinIndArr sep inner xs tail = case xs of
    [] -> tail
  | [x] -> IR inner :: IV inner x :: tail
  | x :: rest -> IR inner :: IV inner x :: IR sep :: joinIndArr sep inner rest tail.
joinIndObj : String -> String -> (kvs : List (String, J.Json) | measure kvs) -> List JInd -> List JInd .
joinIndObj sep inner kvs tail = case kvs of
    [] -> tail
  | [(k, v)] -> IR (inner + quote k + ": ") :: IV inner v :: tail
  | (k, v) :: rest -> IR (inner + quote k + ": ") :: IV inner v :: IR sep :: joinIndObj sep inner rest tail.
indentedAt : String -> String -> J.Json -> String .
indentedAt step ind0 j0 =
  (_, out) = Sys.loop ([IV ind0 j0], []) (fn st ->
    (work, acc) = st;
    case work of
        [] -> (False, ([], acc))
      | IR s :: rest -> (True, (rest, s :: acc))
      | IV ind (J.JArr []) :: rest -> (True, (rest, "[]" :: acc))
      | IV ind (J.JObj []) :: rest -> (True, (rest, "\{\}" :: acc))
      | IV ind (J.JArr xs) :: rest ->
          inner = ind + step;
          (True, (IR "[\n" :: joinIndArr ",\n" inner xs (IR ("\n" + ind + "]") :: rest), acc))
      | IV ind (J.JObj kvs) :: rest ->
          inner = ind + step;
          (True, (IR "\{\n" :: joinIndObj ",\n" inner kvs (IR ("\n" + ind + "\}") :: rest), acc))
      | IV ind other :: rest -> (True, (rest, scalar other :: acc)));
  String.join "" (List.rev out).
# json.dumps(value, indent=n): "," at line ends and ": " after keys.
indented : Int -> J.Json -> String .
indented n j = indentedAt (String.join "" (List.map (fn i -> " ") (List.range 1 n))) "" j.
jfloat : F64 -> J.Json .
jfloat x = J.JReal (N.repr x).

# Python dict.update: a key already present keeps its place, a new key goes to the end.
update : J.Json -> List (String, J.Json) -> J.Json .
update base pairs = case base of
    J.JObj kvs ->
      known = List.fold (fn m p -> (k, v) = p; M.insert k v m) (M.empty O.string) kvs;
      order = List.fold (fn acc p -> (k, v) = p; (seen, rev) = acc;
          if M.member k seen then acc else (M.insert k True seen, k :: rev)) (M.empty O.string, []) kvs;
      (seen0, keys0) = order;
      (values, seen, rev) = List.fold (fn st p -> (m, s, r) = st; (k, v) = p;
          if M.member k s then (M.insert k v m, s, r) else (M.insert k v m, M.insert k True s, k :: r)) (known, seen0, []) pairs;
      J.JObj (List.map (fn k -> (k, M.getOr J.JNull k values)) (List.rev keys0 + List.rev rev))
  | _ -> error "json: update needs an object".
set : String -> J.Json -> J.Json -> J.Json .
set k v obj = update obj [(k, v)].
fields : J.Json -> List (String, J.Json) .
fields obj = unwrap (J.fields obj).
field : String -> J.Json -> J.Json .
field k obj = case J.get k obj of Ok v -> v | Err e -> error "missing key '{k}'".
textOf : String -> J.Json -> String .
textOf k obj = unwrap (J.text (field k obj)).
readJson : String -> J.Json .
readJson path = case J.parse (readPath path) of Ok j -> j | Err why -> error "{path}: {why}".

# ---------------------------------------------------------------- Bambu system presets
systemDir : Unit -> String .
systemDir u = case unwrap (Env.get "BAMBU_PROFILES") of
    EnvText dir -> dir
  | EnvMissing -> "{home Unit}/Library/Application Support/BambuStudio/system/BBL".
# Vendor filaments sit in subdirectories while `inherits` names them without one.
presetPath : String -> String -> String .
presetPath kind name =
  dir = "{systemDir Unit}/{kind}";
  direct = "{dir}/{name}.json";
  if exists direct then direct else
    hits = List.filter (fn p -> p != "") (String.split 0 (output ["find",dir,"-name","{name}.json","-type","f","-print0"]));
    case hits of
      [one] -> one
    | [] -> error "no {kind} preset '{name}' under {dir}"
    | _ -> error "ambiguous {kind} preset '{name}' under {dir}".
# A system preset with its `inherits` chain resolved into one object; `inherits` ends "".
flattenFrom : List String -> String -> String -> J.Json .
flattenFrom active0 kind name0 =
  (_, _, layers) = Sys.loop (active0, name0, []) (fn st ->
    (active, name, stack) = st;
    path = presetPath kind name;
    identity = String.trim (output ["realpath",path]);
    if List.has identity active then error "cycle in {kind} preset inheritance at '{name}'" else
      d = readJson path;
      parent = case J.get "inherits" d of Ok (J.JStr p) -> p | _ -> "";
      own = List.filter (fn p -> (k, v) = p; k != "inherits") (fields d);
      if parent == "" then (False, (identity :: active, "", own :: stack))
      else (True, (identity :: active, parent, own :: stack)));
  List.fold (fn base own -> set "inherits" (J.JStr "") (update base own)) (J.JObj []) layers.
flatten : String -> String -> J.Json .
flatten kind name = flattenFrom [] kind name.
# The GUI merges `<printer> template <key>.json` G-code into the machine preset; the CLI
# does not, and without it the start G-code never loads filament.
templateGcode : String -> List String -> List (String, J.Json) .
templateGcode dir names =
  List.fold (fn found n ->
    if found != [] then found else
      files = List.filter (fn f -> String.startsWith (n + " template ") f and String.endsWith ".json" f) (L.sortWith O.string (ls dir));
      List.concat (List.map (fn f -> List.filter (fn p -> (k, v) = p; String.endsWith "_gcode" k) (fields (readJson "{dir}/{f}"))) files)) [] names.
machineWithTemplates : String -> J.Json .
machineWithTemplates printer =
  m = flatten "machine" printer;
  words = String.split 32 printer;
  count = List.len words;
  alt = if count >= 3 and List.drop (count - 1) words == ["nozzle"] and (List.drop (count - 2) words) != ["0.4","nozzle"]
        then [String.join " " (List.take (count - 2) words) + " 0.4 nozzle"] else [];
  found = templateGcode "{systemDir Unit}/machine" ([printer] + alt);
  _ = if found == [] then unwrap (IO.stderrText "warning: no gcode templates found for '{printer}'; using the preset's inline gcode\n") else Unit;
  update m found.
# Keys a preset carries about itself, not settings for the project.
identityKeys : List String .
identityKeys = ["type","name","inherits","from","instantiation","setting_id"].
settingsOf : J.Json -> List (String, J.Json) .
settingsOf preset = List.filter (fn p -> (k, v) = p; not (List.has k identityKeys)) (fields preset).
strPairs : List (String, String) -> List (String, J.Json) .
strPairs pairs = List.map (fn p -> (k, v) = p; (k, J.JStr v)) pairs.
# The four presets of a fixed-layout job from the system profiles (fixed_presets):
# machine with templates, process with the job's overrides, filament, and the project
# settings started from the baseline project. Writes {dir}/{machine,process,filament,project}.json
# and answers the project settings.
fixedPresets : String -> String -> List String -> List (String, J.Json) -> String -> J.Json .
fixedPresets dir baseline profile overrides height =
  (machineName, filamentName, model, processName) = case profile of
      [a, b, c, d] -> (a, b, c, d) | _ -> error "a profile is machine, filament, printer model and process";
  machine = machineWithTemplates machineName;
  process = update (flatten "process" processName)
    (overrides + strPairs [("curr_bed_type","Textured PEI Plate"),("layer_height",height),("initial_layer_print_height","0.2")]);
  filament = flatten "filament" filamentName;
  project = finishProject dir (readJson "{baseline}/presets/project.json") [("machine",machine),("process",process),("filament",filament)] overrides;
  final = update project [("filament_settings_id",J.strs [filamentName]),("printer_settings_id",J.JStr machineName)];
  _ = if field "printer_model" final == J.JStr model then Unit else error "printer model {compact (field "printer_model" final)}, expected {model}";
  _ = put "{dir}/project.json" (indented 2 final + "\n");
  final.
# Write each preset and fold its settings, then the overrides, into the project.
finishProject : String -> J.Json -> List (String, J.Json) -> List (String, J.Json) -> J.Json .
finishProject dir project presets overrides =
  folded = List.fold (fn proj kd -> (kind, data) = kd;
      _ = put "{dir}/{kind}.json" (indented 2 data + "\n");
      update proj (settingsOf data)) project presets;
  update folded overrides.

# ---------------------------------------------------------------- meshes
neg : F64 -> F64 .
neg x = (0.0 - 1.0) * x.
# f"{x:.nf}", "-0.000000" for negative zero as Python prints it.
fixedPy : Int -> F64 -> String .
fixedPy n x = if x == 0.0 and Num.bits x < 0 then "-" + N.fixed n 0.0 else N.fixed n x.
triples : List Int -> List (Int, Int, Int) .
triples ids =
  (cur, done) = List.fold (fn st i -> (c, d) = st;
      case c of [b, a] -> ([], (a, b, i) :: d) | _ -> (i :: c, d)) ([], []) ids;
  List.rev done.
# trimesh's merged mesh: corners equal to 8 decimals are one vertex, in order of first
# appearance with the first one's coordinates; faces index them in file order.
merged : List (List F64) -> (List (List F64), List (Int, Int, Int)) .
merged facets =
  step = fn st p -> (ids, n, rev, idx) = st;
    k = S.vertexKey p;
    case M.get k ids of
      Opt.Some i -> (ids, n, rev, i :: idx)
    | Opt.None -> (M.insert k n ids, n + 1, p :: rev, n :: idx);
  (ids, n, rev, idx) = List.fold step (M.empty O.string, 0, [], []) (S.flatten (List.map S.corners facets));
  (List.rev rev, triples (List.rev idx)).
# [x0, y0, z0, x1, y1, z1] of a vertex list.
boundsOf : List (List F64) -> List F64 .
boundsOf vs = case vs of
    [] -> error "empty mesh"
  | p0 :: rest -> List.fold (fn acc p -> [S.fmin (acc ! 0) (p ! 0), S.fmin (acc ! 1) (p ! 1), S.fmin (acc ! 2) (p ! 2),
                          S.fmax (acc ! 3) (p ! 0), S.fmax (acc ! 4) (p ! 1), S.fmax (acc ! 5) (p ! 2)])
      [p0 ! 0, p0 ! 1, p0 ! 2, p0 ! 0, p0 ! 1, p0 ! 2] rest.
# trimesh's apply_translation: a move under 1e-8 on every axis is the identity and is skipped.
shift : List F64 -> List (List F64) -> List (List F64) .
shift d vs =
  if List.all (fn x -> N.abs x < 0.00000001) d then vs
  else List.map (fn p -> [(p ! 0) + (d ! 0), (p ! 1) + (d ! 1), (p ! 2) + (d ! 2)]) vs.
# m.apply_translation([-mean x bounds, -mean y bounds, -min z]): centred, on the bed.
centred : List (List F64) -> List (List F64) .
centred vs =
  b = boundsOf vs;
  shift [neg (((b ! 0) + (b ! 3)) / 2.0), neg (((b ! 1) + (b ! 4)) / 2.0), neg (b ! 2)] vs.
# A watertight STL, merged.
loadMesh : String -> (List (List F64), List (Int, Int, Int)) .
loadMesh path =
  facets = S.load path;
  if S.watertight facets then merged facets else error "Open mesh: {path}".
extents : List (List F64) -> (F64, F64) .
extents vs = b = boundsOf vs; ((b ! 3) - (b ! 0), (b ! 4) - (b ! 1)).

# numpy's pairwise float64 sum (blocks of 128, eight running sums), which mesh volumes use.
blockSum : List F64 -> F64 .
blockSum xs =
  n = List.len xs;
  if n < 8 then List.fold (fn acc x -> acc + x) 0.0 xs else
    head = List.take (n - n % 8) xs;
    tail = List.drop (n - n % 8) xs;
    sums = lanes head;
    total = (((sums ! 0) + (sums ! 1)) + ((sums ! 2) + (sums ! 3))) + (((sums ! 4) + (sums ! 5)) + ((sums ! 6) + (sums ! 7)));
    List.fold (fn acc x -> acc + x) total tail.
lanes : List F64 -> List F64 .
lanes xs =
  first = List.take 8 xs;
  (k, rs) = List.fold (fn st x -> (i, acc) = st;
      (if i == 7 then 0 else i + 1, M.insert i (M.getOr 0.0 i acc + x) acc)) (0, List.fold (fn m i -> M.insert i (first ! i) m) (M.empty O.int) (List.range 0 7)) (List.drop 8 xs);
  List.map (fn i -> M.getOr 0.0 i rs) (List.range 0 7).
pairwiseSumGo : (rem : Int | measure rem) -> List F64 -> F64 .
pairwiseSumGo rem xs | rem <= 0 = blockSum xs.
pairwiseSumGo rem xs =
  n = List.len xs;
  if n <= 128 then blockSum xs else
    half = n / 2;
    n2 = half - half % 8;
    pairwiseSumGo (rem - 1) (List.take n2 xs) + pairwiseSumGo (rem - 1) (List.drop n2 xs).
pairwiseSum : List F64 -> F64 .
pairwiseSum xs = pairwiseSumGo (List.len xs) xs.
# trimesh volume: crosses of (v1 - v0, v2 - v1), x components times x0 + x1 + x2, summed
# pairwise and divided by 6 (not times 1/6: the tank brackets tell the two apart).
volumeTerm : List F64 -> F64 .
volumeTerm f =
  cs = S.corners f;
  a = cs ! 0; b = cs ! 1; c = cs ! 2;
  d1y = (b ! 1) - (a ! 1); d1z = (b ! 2) - (a ! 2);
  d2y = (c ! 1) - (b ! 1); d2z = (c ! 2) - (b ! 2);
  (d1y * d2z - d1z * d2y) * (((a ! 0) + (b ! 0)) + (c ! 0)).
meshVolume : List (List F64) -> F64 .
meshVolume facets = pairwiseSum (List.map volumeTerm facets) / 6.0.
facetsOf : List (List F64) -> List (Int, Int, Int) -> List (List F64) .
facetsOf vs faces =
  table = List.fold (fn m p -> (i, v) = p; M.insert i v m) (M.empty O.int) (List.zip (List.range 0 (List.len vs - 1)) vs);
  at = fn i -> M.getOr [] i table;
  List.map (fn t -> (a, b, c) = t; [0.0, 0.0, 0.0] + at a + at b + at c) faces.

# ---------------------------------------------------------------- the 3MF project
xmlEscape : String -> String .
xmlEscape s = if not (String.contains "&" s or String.contains "<" s or String.contains ">" s or String.contains "\"" s or String.contains "\n" s) then s
  else String.join "" (List.map (fn c -> case c of 38 -> "&amp;" | 60 -> "&lt;" | 62 -> "&gt;" | 34 -> "&quot;" | 10 -> "&#10;" | _ -> String.fromCode c) (String.codes s)).
meta : String -> String -> String .
meta k v = "<metadata key=\"{k}\" value=\"{xmlEscape v}\" />".
# One object of a project: its label, its mesh in object coordinates and the build transform.
objectXml : Int -> Int -> String -> List (List F64) -> List (Int, Int, Int) -> String .
objectXml precision i label vs faces =
  vtext = String.join "" (List.map (fn v -> "<vertex x=\"{fixedPy precision (v ! 0)}\" y=\"{fixedPy precision (v ! 1)}\" z=\"{fixedPy precision (v ! 2)}\" />") vs);
  ttext = String.join "" (List.map (fn t -> (a, b, c) = t; "<triangle v1=\"{a}\" v2=\"{b}\" v3=\"{c}\" />") faces);
  name = xmlEscape label;
  "<object id=\"{2 * i + 1}\" type=\"model\" name=\"{name}\"><mesh><vertices>{vtext}</vertices><triangles>{ttext}</triangles></mesh></object>" +
  "<object id=\"{2 * i + 2}\" type=\"model\" name=\"{name}\"><components><component objectid=\"{2 * i + 1}\" /></components></object>".
# The two XML documents of export_objects: 3D/3dmodel.model and Metadata/model_settings.config.
# Each object is (label, vertices, faces, "x y" of the build transform).
projectXml : Int -> Bool -> String -> List (String, List (List F64), List (Int, Int, Int), String) -> (String, String) .
projectXml precision plateFirst plateName objects =
  indexed = List.zip (List.range 0 (List.len objects - 1)) objects;
  resources = String.join "" (List.map (fn p -> (i, o) = p; (label, vs, faces, at) = o; objectXml precision i label vs faces) indexed);
  items = String.join "" (List.map (fn p -> (i, o) = p; (label, vs, faces, at) = o;
      "<item objectid=\"{2 * i + 2}\" transform=\"1 0 0 0 1 0 0 0 1 {at} 0\" printable=\"1\" />") indexed);
  decl = "<?xml version='1.0' encoding='utf-8'?>\n";
  model = decl + "<model xmlns=\"http://schemas.microsoft.com/3dmanufacturing/core/2015/02\" unit=\"millimeter\">" +
    "<metadata name=\"Application\">BambuStudio-02.08.02.61</metadata><metadata name=\"BambuStudio:3mfVersion\">1</metadata>" +
    "<resources>{resources}</resources><build>{items}</build></model>";
  configObjects = String.join "" (List.map (fn p -> (i, o) = p; (label, vs, faces, at) = o;
      "<object id=\"{2 * i + 2}\">{meta "name" label}{meta "extruder" "1"}<part id=\"1\" subtype=\"normal_part\">{meta "name" label}{meta "matrix" "1 0 0 0 0 1 0 0 0 0 1 0 0 0 0 1"}</part></object>") indexed);
  instances = String.join "" (List.map (fn p -> (i, o) = p;
      oid = str (2 * i + 2);
      "<model_instance>{meta "object_id" oid}{meta "instance_id" "0"}{meta "identify_id" oid}</model_instance>") indexed);
  plate = "<plate>{meta "plater_id" "1"}{meta "plater_name" plateName}{instances}</plate>";
  config = decl + "<config>" + (if plateFirst then plate + configObjects else configObjects + plate) + "</config>";
  (model, config).
# The content types and package relationships every project took from the print-in-place
# globe's globe-project.3mf (both copies of that template carry these exact bytes; the
# archive itself is not tracked, so they are written out here).
contentTypes : String .
contentTypes = "<?xml version=\"1.0\"?><Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"model\" ContentType=\"application/vnd.ms-package.3dmanufacturing-3dmodel+xml\"/></Types>".
packageRels : String .
packageRels = "<?xml version=\"1.0\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Target=\"/3D/3dmodel.model\" Id=\"rel0\" Type=\"http://schemas.microsoft.com/3dmanufacturing/2013/01/3dmodel\"/></Relationships>".
# Pack {stage}/{name}: the model, the settings, the content types and relationships,
# deflated, in the order Python's zipfile wrote them.
packProject : String -> String -> String -> String -> J.Json -> Unit .
packProject stage name model config project =
  pkg = "{stage}/pkg-{name}";
  _ = mkdirs "{pkg}/3D";
  _ = mkdirs "{pkg}/Metadata";
  _ = mkdirs "{pkg}/_rels";
  _ = put "{pkg}/3D/3dmodel.model" model;
  _ = put "{pkg}/Metadata/model_settings.config" config;
  _ = put "{pkg}/Metadata/project_settings.config" (compact project);
  _ = put "{pkg}/[Content_Types].xml" contentTypes;
  _ = put "{pkg}/_rels/.rels" packageRels;
  entries = ["3D/3dmodel.model","Metadata/model_settings.config","Metadata/project_settings.config","[Content_Types].xml","_rels/.rels"];
  case Proc.query (ProcessSpec (["zip","-q","-X","-D","-nw","{stage}/{name}"] + entries) pkg [] "" 0) of
    Ok (ProcessResult 0 _ _) -> Unit
  | other -> error "cannot pack {stage}/{name}: {other}".
