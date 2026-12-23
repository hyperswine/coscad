# Slicer presets and project 3MFs for the globe builds (2026-12-06), in place of the deleted
# prepare_slice.py (A1 globe), v2-threaded/prepare_slice.py, v2-threaded/prepare_coupon.py and
# the preset flattening of scripts/bambu-slice.py.
#
#   sol prepare.sol DIR a1        DIR is the A1 model directory
#   sol prepare.sol DIR threaded  DIR is v2-threaded; run before `coupon`
#   sol prepare.sol DIR coupon
#
# a1: Bambu Studio's system presets (BAMBU_PROFILES, default the installed BBL folder),
# flattened along their `inherits` chains (the CLI does not resolve them), with the machine's
# `... template ..._gcode` files merged in and the overrides below applied; every override must
# name a key the preset has. Writes process-overrides.json, filament-overrides.json, presets/
# machine.json, process.json, filament.json (indent 1), presets/project.json (base-project.json
# plus the overrides) and globe-project.3mf: stand, rotor and the bearing support blocker as
# parts of one object at the bed centre.
#
# threaded: the machine preset is refreshed the same way; process and filament start from
# ../p1s/presets (the successful P1S print) and the full project from ../p1s/presets/project.json.
# Writes presets/*.json (indent 2), process-overrides.json and globe-project.3mf with two
# objects: gimbal + rotor + support blocker (the rotor keeps the A1 globe's shell settings), and
# the screw-on base.
#
# coupon: the two thread coupons on a support-free copy of the threaded project
# (thread-coupon-project.3mf, presets/process-coupon.json).
#
# Mesh vertices and triangles are listed as trimesh listed them (models/lib/mesh-check), the
# XML is ElementTree's spelling, and the JSON is json.dumps' (pyjson.sol), so a project made
# from the same STL files and presets has the same entries as the recorded one.
J = use "std/jsondoc".
L = use "std/list".
O = use "std/order".
P = use "sol/lib/proc".
N = use "../lib/num".
Mesh = use "../lib/mesh-check".
Py = use "pyjson".
W = use "workflow".

# ---------------------------------------------------------------- overrides
a1Process = [("wall_loops", J.JStr "3"), ("sparse_infill_density", J.JStr "12%"), ("sparse_infill_pattern", J.JStr "gyroid"),
  ("top_shell_layers", J.JStr "5"), ("bottom_shell_layers", J.JStr "4"),
  ("brim_type", J.JStr "outer_only"), ("brim_width", J.JStr "4"), ("brim_object_gap", J.JStr "0.1"),
  ("enable_support", J.JStr "1"), ("support_type", J.JStr "tree(auto)"), ("support_style", J.JStr "default"),
  ("support_on_build_plate_only", J.JStr "0"), ("support_threshold_angle", J.JStr "35"),
  ("support_top_z_distance", J.JStr "0.2"), ("support_bottom_z_distance", J.JStr "0.2"),
  ("support_object_xy_distance", J.JStr "0.35"), ("support_interface_top_layers", J.JStr "3"),
  ("support_interface_spacing", J.JStr "0.25"), ("tree_support_wall_count", J.JStr "2"),
  ("enable_prime_tower", J.JStr "0"), ("initial_layer_speed", Py.str1 "25"), ("initial_layer_infill_speed", Py.str1 "35"),
  ("initial_layer_acceleration", Py.str1 "300"), ("initial_layer_travel_acceleration", Py.str1 "1500"),
  ("outer_wall_speed", Py.str1 "55"), ("inner_wall_speed", Py.str1 "80"), ("sparse_infill_speed", Py.str1 "100"),
  ("internal_solid_infill_speed", Py.str1 "80"), ("top_surface_speed", Py.str1 "45"), ("gap_infill_speed", Py.str1 "45"),
  ("default_acceleration", Py.str1 "2000"), ("outer_wall_acceleration", Py.str1 "1000"), ("inner_wall_acceleration", Py.str1 "2000"),
  ("travel_acceleration", Py.str1 "3000")].
a1Filament = [("close_fan_the_first_x_layers", Py.str1 "3"), ("full_fan_speed_layer", Py.str1 "5")].
v2Process = [("wall_loops", J.JStr "6"), ("sparse_infill_density", J.JStr "20%"), ("sparse_infill_pattern", J.JStr "gyroid"),
  ("top_shell_layers", J.JStr "6"), ("bottom_shell_layers", J.JStr "6"),
  ("support_on_build_plate_only", J.JStr "1"), ("support_type", J.JStr "tree(auto)"),
  ("support_top_z_distance", J.JStr "0.24"), ("support_bottom_z_distance", J.JStr "0.24"),
  ("support_object_xy_distance", J.JStr "0.4"), ("support_interface_top_layers", J.JStr "2"),
  ("support_interface_spacing", J.JStr "0.35"), ("tree_support_wall_count", J.JStr "1"),
  ("brim_type", J.JStr "outer_only"), ("brim_width", J.JStr "5"), ("brim_object_gap", J.JStr "0.1"),
  ("only_one_wall_top", J.JStr "0"), ("outer_wall_speed", Py.str1 "40")].
# Keys of a preset that describe the preset itself, not a setting of the project.
identityKeys = ["type", "name", "inherits", "from", "instantiation", "setting_id"].

# ---------------------------------------------------------------- presets
readJson : String -> J.Json .
readJson path = case J.parse (readPath path) of Ok v -> v | Err why -> error "{path}: {why}".
keysOf : J.Json -> List String .
keysOf v = List.map (fn kv -> (k, x) = kv; k) (Py.fields v).
# A system preset with its `inherits` chain resolved: each child's keys update its parent's,
# and `inherits` is left empty (in the root's place).
flatten : String -> String -> String -> List String -> J.Json .
flatten system kind name0 active0 =
  (_, _, layers) = Sys.loop (name0, active0, []) (fn st ->
    (name, active, acc) = st;
    path = "{system}/{kind}/{name}.json";
    _ = if exists path then Unit else error "no {kind} preset '{name}' under {system}/{kind}";
    _ = if List.has path active then error "cycle in {kind} preset inheritance at '{name}'" else Unit;
    d = readJson path;
    parent = case Py.lookup "inherits" d of Some (J.JStr p) -> p | _ -> "";
    own = List.filter (fn kv -> (k, x) = kv; k != "inherits") (Py.fields d);
    if parent != "" then (True, (parent, path :: active, own :: acc)) else (False, ("", active, own :: acc)));
  base = List.fold (fn acc own -> Py.update acc own) (J.JObj []) layers;
  J.set "inherits" (J.JStr "") base.
# The printer's start, end, filament-change, layer-change and timelapse G-code live in
# "<printer> template <key>.json" files beside the preset; the GUI merges them, the CLI does not.
machineWithTemplates : String -> String -> J.Json .
machineWithTemplates system printer =
  m = flatten system "machine" printer [];
  dir = "{system}/machine";
  names = L.sortBy O.string (fn s -> s) (String.lines (W.query (P.spec ["ls", "-1", dir])));
  files = List.filter (fn f -> String.startsWith (printer + " template ") f and String.endsWith ".json" f) names;
  gcode = List.fold (fn acc f -> acc + List.filter (fn kv -> (k, x) = kv; String.endsWith "_gcode" k) (Py.fields (readJson "{dir}/{f}"))) [] files;
  if gcode == [] then error "no G-code templates for '{printer}' in {dir}" else Py.update m gcode.
isText : J.Json -> Bool .
isText v = case v of J.JStr s -> True | _ -> False.
# Misspelled or malformed overrides stop the run instead of being dropped.
checkOverrides : String -> J.Json -> List (String, J.Json) -> List String -> Unit .
checkOverrides what preset overrides extra =
  known = keysOf preset + extra;
  unknown = L.sortBy O.string (fn s -> s) (List.filter (fn k -> not (List.has k known)) (List.map (fn kv -> (k, x) = kv; k) overrides));
  bad = List.filter (fn kv -> (k, x) = kv; not (isText x or (case x of J.JArr (y :: ys) -> List.all isText (y :: ys) | _ -> False))) overrides;
  if unknown != [] then error "unknown {what} override settings: {String.join ", " unknown}"
  else case bad of
      (k, x) :: rest -> error "{what} override {k} must be a string or a nonempty list of strings"
    | [] -> Unit.

# ---------------------------------------------------------------- 3MF
declaration = "<?xml version='1.0' encoding='utf-8'?>\n".
modelHead = declaration + "<model xmlns=\"http://schemas.microsoft.com/3dmanufacturing/core/2015/02\" unit=\"millimeter\" xml:lang=\"en-US\">" +
  "<metadata name=\"Application\">BambuStudio-02.08.02.61</metadata><metadata name=\"BambuStudio:3mfVersion\">1</metadata>".
contentTypes = "<?xml version=\"1.0\"?><Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\"><Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/><Default Extension=\"model\" ContentType=\"application/vnd.ms-package.3dmanufacturing-3dmodel+xml\"/></Types>".
rels = "<?xml version=\"1.0\"?><Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\"><Relationship Target=\"/3D/3dmodel.model\" Id=\"rel0\" Type=\"http://schemas.microsoft.com/3dmanufacturing/2013/01/3dmodel\"/></Relationships>".
identity = "1 0 0 0 0 1 0 0 0 0 1 0 0 0 0 1".
# f"{x:.7f}": the sign bit decides the minus, so -0.0 keeps it as Python does (N.fixed drops it).
fixed7 : F64 -> String .
fixed7 x = negative = Num.bits x < 0;
  body = N.fixed 7 (if negative then 0.0 - x else x);
  if negative then "-" + body else body.
vertexXml : List F64 -> String .
vertexXml p = "<vertex x=\"{fixed7 (p ! 0)}\" y=\"{fixed7 (p ! 1)}\" z=\"{fixed7 (p ! 2)}\" />".
triangleXml : (Int, Int, Int) -> String .
triangleXml t = (a, b, c) = t; "<triangle v1=\"{a}\" v2=\"{b}\" v3=\"{c}\" />".
meshObject : String -> (Int, String) -> String .
meshObject dir part =
  (id, name) = part;
  mesh = Mesh.indexed (Mesh.load "{dir}/{name}.stl");
  "<object id=\"{id}\" type=\"model\" name=\"{name}\"><mesh><vertices>" + String.join "" (List.map vertexXml mesh.vertices) +
  "</vertices><triangles>" + String.join "" (List.map triangleXml (Mesh.triples mesh.ids)) + "</triangles></mesh></object>".
# An object made of others; name "" leaves the attribute out.
groupObject : Int -> String -> List Int -> String .
groupObject id name members =
  label = if name == "" then "" else " name=\"{name}\"";
  "<object id=\"{id}\" type=\"model\"{label}><components>" + String.join "" (List.map (fn m -> "<component objectid=\"{m}\" />") members) + "</components></object>".
buildItem : (Int, Int) -> String .
buildItem item = (id, cx) = item; "<item objectid=\"{id}\" transform=\"1 0 0 0 1 0 0 0 1 {cx} 128 0\" printable=\"1\" />".
model : List String -> List (Int, Int) -> String .
model objects items = modelHead + "<resources>" + String.join "" objects + "</resources><build>" + String.join "" (List.map buildItem items) + "</build></model>".
meta : (String, String) -> String .
meta kv = (k, v) = kv; "<metadata key=\"{k}\" value=\"{v}\" />".
# One part of a config object: (id, name, subtype, extra metadata).
partXml : (Int, String, String, List (String, String)) -> String .
partXml p = (id, name, subtype, extra) = p;
  "<part id=\"{id}\" subtype=\"{subtype}\">" + String.join "" (List.map meta ([("name", name), ("matrix", identity)] + extra)) + "</part>".
configObject : (Int, String, List (Int, String, String, List (String, String))) -> String .
configObject o = (id, label, parts) = o;
  "<object id=\"{id}\">" + meta ("name", label) + meta ("extruder", "1") + String.join "" (List.map partXml parts) + "</object>".
settings : List (Int, String, List (Int, String, String, List (String, String))) -> String -> String .
settings objects plateName =
  instance = fn o -> (id, label, parts) = o;
    "<model_instance>" + String.join "" (List.map meta [("object_id", str id), ("instance_id", "0"), ("identify_id", str id)]) + "</model_instance>";
  declaration + "<config>" + String.join "" (List.map configObject objects) + "<plate>" +
  String.join "" (List.map meta [("plater_id", "1"), ("plater_name", plateName), ("locked", "false")]) +
  String.join "" (List.map instance objects) + "</plate></config>".
# The zip entries in this order, replacing `path` only once the archive is whole.
writeProject : String -> List (String, String) -> Unit .
writeProject path entries =
  stage = tempDir "globe-3mf";
  out = tempDir "globe-3mf-out";
  _ = W.command (P.spec ["mkdir", "-p", "{stage}/3D", "{stage}/Metadata", "{stage}/_rels"]);
  _ = List.map (fn e -> (name, text) = e; writeNow "{stage}/{name}" text) entries;
  _ = W.command (P.inDir stage (P.spec (["zip", "-q", "-X", "-D", "{out}/project.3mf"] + List.map (fn e -> (name, text) = e; name) entries)));
  W.command (P.spec ["mv", "-f", "{out}/project.3mf", path]).
normal = "normal_part".
blocker = "support_blocker".

# ---------------------------------------------------------------- the three projects
prepareA1 : String -> String -> Unit .
prepareA1 dir system =
  _ = writeNow "{dir}/process-overrides.json" (Py.indented 2 (J.JObj a1Process) + "\n");
  _ = writeNow "{dir}/filament-overrides.json" (Py.indented 2 (J.JObj a1Filament) + "\n");
  process0 = flatten system "process" "0.16mm Optimal @BBL A1" [];
  # brim_type may come from the slicer's compiled default; it is still a process key.
  _ = checkOverrides "process" process0 a1Process ["brim_type"];
  process = J.set "curr_bed_type" (J.JStr "Textured PEI Plate") (Py.update process0 a1Process);
  filament0 = flatten system "filament" "Bambu PLA Basic @BBL A1" [];
  _ = checkOverrides "filament" filament0 a1Filament [];
  filament = Py.update filament0 a1Filament;
  machine = machineWithTemplates system "Bambu Lab A1 0.4 nozzle";
  _ = W.command (P.spec ["mkdir", "-p", "{dir}/presets"]);
  _ = List.map (fn kv -> (kind, v) = kv; writeNow "{dir}/presets/{kind}.json" (Py.indented 1 v)) [("machine", machine), ("process", process), ("filament", filament)];
  full = J.set "filament_colour" (Py.str1 "#F4EE2A") (Py.update (Py.update (readJson "{dir}/presets/base-project.json") a1Process) a1Filament);
  objects = List.map (meshObject dir) [(1, "stand"), (2, "rotor"), (3, "bearing-blocker")] + [groupObject 4 "Print-in-place globe" [1, 2, 3]];
  config = settings [(4, "Print-in-place globe", [(1, "stand", normal, []), (2, "rotor", normal, []), (3, "bearing-blocker", blocker, [])])] "Captive globe";
  _ = writeNow "{dir}/presets/project.json" (Py.indented 2 full + "\n");
  _ = writeProject "{dir}/globe-project.3mf" [("3D/3dmodel.model", model objects [(4, 128)]), ("Metadata/model_settings.config", config),
    ("Metadata/project_settings.config", Py.compact full), ("[Content_Types].xml", contentTypes), ("_rels/.rels", rels)];
  print "Prepared globe-project.3mf with two moving/standing parts and one support blocker".

prepareThreaded : String -> String -> Unit .
prepareThreaded dir system =
  # The fully populated project of the successful P1S print, with the installed machine
  # preset and templates refreshed and this revision's process changes on top.
  baseline = "{dir}/../p1s/presets";
  machine = machineWithTemplates system "Bambu Lab P1S 0.4 nozzle";
  process0 = readJson "{baseline}/process.json";
  _ = checkOverrides "process" process0 v2Process [];
  process = Py.update process0 v2Process;
  filament = readJson "{baseline}/filament.json";
  presets = [("machine", machine), ("process", process), ("filament", filament)];
  full0 = List.fold (fn f kv -> (kind, v) = kv; Py.update f (List.filter (fn p -> (k, x) = p; not (List.has k identityKeys)) (Py.fields v)))
    (readJson "{baseline}/project.json") presets;
  full = Py.update full0 v2Process;
  _ = case Py.lookup "printer_model" full of Some (J.JStr "Bambu Lab P1S") -> Unit | _ -> error "the threaded project is not for a Bambu Lab P1S";
  _ = W.command (P.spec ["mkdir", "-p", "{dir}/presets"]);
  _ = List.map (fn kv -> (kind, v) = kv; writeNow "{dir}/presets/{kind}.json" (Py.indented 2 v + "\n")) presets;
  _ = writeNow "{dir}/presets/project.json" (Py.indented 2 full + "\n");
  _ = writeNow "{dir}/process-overrides.json" (Py.indented 2 (J.JObj v2Process) + "\n");
  objects = List.map (meshObject dir) [(1, "gimbal"), (2, "rotor"), (3, "support-blocker"), (4, "base")] +
    [groupObject 5 "" [1, 2, 3], groupObject 6 "" [4]];
  # The globe keeps the A1 shell and infill; six walls help the threaded foot and ring only.
  globeShell = [("wall_loops", "3"), ("sparse_infill_density", "12%"), ("top_shell_layers", "5"), ("bottom_shell_layers", "4")];
  config = settings [(5, "Captive globe and gimbal", [(1, "gimbal", normal, []), (2, "rotor", normal, globeShell), (3, "support-blocker", blocker, [])]),
    (6, "Screw-on base", [(4, "base", normal, [])])] "Threaded globe revision 2";
  _ = writeProject "{dir}/globe-project.3mf" [("3D/3dmodel.model", model objects [(5, 78), (6, 178)]), ("Metadata/model_settings.config", config),
    ("Metadata/project_settings.config", Py.compact full), ("[Content_Types].xml", contentTypes), ("_rels/.rels", rels)];
  print "Prepared two-piece P1S plate: six walls, bed-only trees, blocked socket/bearings".

prepareCoupon : String -> Unit .
prepareCoupon dir =
  globe = "{dir}/globe-project.3mf";
  project = case J.parse (W.query (P.spec ["unzip", "-p", globe, "Metadata/project_settings.config"])) of
      Ok v -> v | Err why -> error "{globe}: {why}";
  objects = [meshObject dir (1, "coupon-female"), groupObject 3 "coupon-female" [1], meshObject dir (2, "coupon-male"), groupObject 4 "coupon-male" [2]];
  config = settings [(3, "coupon-female", [(1, "coupon-female", normal, [])]), (4, "coupon-male", [(2, "coupon-male", normal, [])])] "Thread fit test";
  _ = writeProject "{dir}/thread-coupon-project.3mf" [("3D/3dmodel.model", model objects [(3, 100), (4, 156)]), ("Metadata/model_settings.config", config),
    ("Metadata/project_settings.config", Py.compact (J.set "enable_support" (J.JStr "0") project)), ("[Content_Types].xml", contentTypes), ("_rels/.rels", rels)];
  _ = writeNow "{dir}/presets/process-coupon.json" (Py.indented 2 (J.set "enable_support" (J.JStr "0") (readJson "{dir}/presets/process.json")) + "\n");
  print "Prepared support-free pair of identical thread test pieces".

prepare : List String -> Unit .
prepare argv =
  usage = "usage: prepare.sol DIR a1|threaded|coupon";
  case argv of
      [dir, mode] ->
        system = W.env "BAMBU_PROFILES" "{W.env "HOME" ""}/Library/Application Support/BambuStudio/system/BBL";
        if mode == "a1" then prepareA1 dir system
        else if mode == "threaded" then prepareThreaded dir system
        else if mode == "coupon" then prepareCoupon dir
        else error usage
    | _ -> error usage.
>! prepare (args Unit).
