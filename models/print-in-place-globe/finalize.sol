# Finish the A1/P1S globe plates and threaded fit coupon without changing G-code.
#
# Bambu Studio's standalone export leaves printer_model_id empty in
# Metadata/slice_info.config; the installed vendor machine profile is authoritative,
# so this fills it in (only that entry of the archive is rewritten) and records
# package-validation.json (coupon-package-validation.json for the coupon). The
# package step was a Python helper until the repository became Sol-only; it now
# runs here with unzip, zip and shasum.
#
#   sol finalize.sol MODEL-DIR a1|p1s|threaded|coupon
C = use "sol/lib/cli".
D = use "sol/lib/digest".
J = use "std/jsondoc".
P = use "sol/lib/proc".
N = use "../lib/num".
field name obj = unwrap (J.get name obj).
num name obj = unwrap (J.num (field name obj)).
realOf : J.Json -> Result F64 String .
realOf j = case j of J.JNum n -> Ok (F64.ofInt n) | J.JReal t -> Try.parseF64 t | _ -> Err "json: not a number".
real : String -> J.Json -> F64 .
real name obj = unwrap (realOf (field name obj)).
check ok message = if ok then Unit else error message.
load path = unwrap (J.parse (unwrap (P.output (Proc.query (P.spec ["cat",path]))))).
hash path = unwrap (D.sha256File path).
intersection geometry name =
  check (real "maximum_intersection_mm3" (field name geometry) < 0.00001) "interference in {name}".
threadChecks root codeHash =
  geom = load "{root}/validation.json";
  _ = intersection geom "rotation";
  _ = intersection geom "thread_fit";
  paths = load "{root}/toolpath-validation.json";
  _ = check (field "passed" paths == J.JBool True and field "gcode_sha256" paths == J.JStr codeHash) "stale toolpath validation";
  _ = check (field "effective_support_on_build_plate_only" paths == J.JStr "1") "support must start on plate";
  _ = List.map (fn key -> check (field key paths == J.JArr []) "unexpected {key}")
        ["socket_support_intrusions","male_thread_support_intrusions","bearing_region_support"];
  _ = check (num "bearing_gap_crossing_segments" paths == 0 and num "support_segments_checked" paths > 0) "invalid bearing or support paths";
  roots = field "support_roots" paths;
  check (field "components_without_prior_support" roots == J.JArr [] and num "bed_components" roots > 0) "unsupported thread toolpaths".
checkSlice folder coupon =
  result = load "{folder}/result.json";
  _ = check (num "return_code" result == 0 and field "error_string" result == J.JStr "Success.") "slicing failed";
  plates = unwrap (J.items (field "sliced_plates" result));
  _ = check (List.len plates == 1) "expected one sliced plate";
  plate = plates ! 0;
  _ = check (field "warning_message" plate == J.JStr "") "slicer reported a warning";
  if coupon then check (List.len (unwrap (J.items (field "objects" plate))) == 2) "expected both coupon parts" else Unit.

# ---------------------------------------------------------------- the 3MF package
query argv = unwrap (P.output (Proc.query (P.spec argv))).
ran argv = case Proc.streamNow (P.spec argv) of Ok 0 -> Unit | Ok n -> error "{Str.join " " argv} exited {n}" | Err why -> error why.
entry archive name = query ["unzip","-p",archive,name].
entryHash archive name = Str.trim (query ["sh","-c","unzip -p \"$1\" \"$2\" | shasum -a 256 | cut -d ' ' -f 1","globe-entry",archive,name]).
# XML elements found by text: the opening tag that carries key="NAME", and an
# attribute's value inside one tag. Bambu writes these elements one per line.
tagWithKey : String -> String -> (Int, Int) .
tagWithKey xml key =
  at = Str.indexOf "key=\"{key}\"" xml;
  start = if at < 0 then 0 - 1 else List.fold (fn acc i -> if Str.at xml i == 60 then i else acc) (0 - 1) (List.range 0 at);
  stop = if at < 0 then 0 - 1 else at + Str.indexOf ">" (Str.slice xml at (Str.len xml));
  (start, stop + 1).
attr name tag = at = Str.indexOf " {name}=\"" tag;
  if at < 0 then "" else
  rest = Str.slice tag (at + Str.len name + 3) (Str.len tag);
  Str.slice rest 0 (Str.indexOf "\"" rest).
modelId xml = (start, stop) = tagWithKey xml "printer_model_id";
  if start < 0 then error "slice_info.config has no printer_model_id" else
  tag = Str.slice xml start stop;
  if Str.indexOf " value=\"" tag < 0 then error "printer_model_id has no value" else attr "value" tag.
withModelId xml id = (start, stop) = tagWithKey xml "printer_model_id";
  tag = Str.slice xml start stop;
  old = " value=\"{attr "value" tag}\"";
  Str.slice xml 0 start + Str.replace old " value=\"{id}\"" tag + Str.slice xml stop (Str.len xml).
# The <part> elements of model_settings.config, each up to its closing tag.
parts xml = List.map (fn piece -> Str.slice piece 0 (Str.indexOf "</part>" piece)) (List.drop 1 (Str.split 1 (Str.replace "<part " (Str.fromCode 1) xml))).
partSetting part key = (start, stop) = tagWithKey part key; if start < 0 then "" else attr "value" (Str.slice part start stop).

unchanged sliced path archiveHash codeHash =
  _ = check (hash path == archiveHash) "Package changed during verification";
  _ = check (hash "{sliced}/plate_1.gcode" == codeHash) "Plate G-code changed during verification";
  hash path.
# Rewrite only Metadata/slice_info.config in a staged copy, check it, then replace the package.
# A package that already carries the identifier is left as it is.
stamp sliced path id archiveHash codeHash =
  key = "Metadata/slice_info.config";
  xml = entry path key;
  if modelId xml == id then unchanged sliced path archiveHash codeHash else
  work = tempDir "globe-stamp";
  staged = "{path}.stamp";
  _ = ran ["mkdir","-p","{work}/Metadata"];
  _ = ran ["cp","-p",path,staged];
  put = PipelineSpec [P.spec ["cat"]] (PipeBytes (unwrap (Utf8.encode (withModelId xml id)))) (PipeFileNew "{work}/{key}") PipeOutputInherit 0 PipeFail;
  _ = case Proc.pipeline put of Ok (PipelineResult 0 _ _ _) -> Unit | other -> error "could not stage {key}";
  _ = ran ["sh","-c","cd \"$1\" && zip -q -X \"$2\" \"$3\"","globe-stamp",work,staged,key];
  _ = ran ["unzip","-tq",staged];
  _ = check (entryHash staged "Metadata/plate_1.gcode" == codeHash) "G-code changed while stamping package";
  _ = check (modelId (entry staged key) == id) "Incorrect stamped model ID";
  _ = unchanged sliced path archiveHash codeHash;
  _ = ran ["mv","-f",staged,path];
  hash path.

publish path text =
  spec = PipelineSpec [P.spec ["cat"]] (PipeBytes (unwrap (Utf8.encode text))) (PipePublish path True) PipeOutputInherit 0 PipeFail;
  case Proc.pipeline spec of Ok (PipelineResult 0 _ _ _) -> Unit | _ -> error "could not write {path}".
# A JSON number as Python's json module writes it: integers bare, floats in repr form.
pyNumber j = case j of J.JReal t -> J.JReal (N.repr (unwrap (Try.parseF64 t))) | other -> other.

couponChecks path setting =
  _ = check (setting "enable_support" == "0") "Fit coupon must be support-free";
  ProcessResult found _ _ = unwrap (Proc.query (P.spec ["sh","-c","unzip -p \"$1\" Metadata/plate_1.gcode | grep -q -F '; FEATURE: Support'","globe-coupon",path]));
  check (found != 0) "Coupon contains support".
threadedChecks path setting =
  _ = check (setting "support_on_build_plate_only" == "1" and setting "support_type" == "tree(auto)" and setting "wall_loops" == "6") "Wrong threaded globe settings";
  rotor = List.filter (fn part -> partSetting part "name" == "rotor") (parts (entry path "Metadata/model_settings.config"));
  _ = check (List.len rotor == 1) "Expected a single rotor";
  _ = List.map (fn kv -> (key, value) = kv; check (partSetting (rotor ! 0) key == value) "Wrong rotor {key}") [("wall_loops","3"),("sparse_infill_density","12%")];
  Unit.
couponReport result =
  plate = unwrap (J.items (field "sliced_plates" (load result))) ! 0;
  used = field "total_used_g" (unwrap (J.items (field "filaments" plate)) ! 0);
  [("supports",J.JBool False),("estimated_seconds",pyNumber (field "total_predication" plate)),("filament_g",pyNumber used),
   ("physical_fit",J.JStr "Not yet printed")].

finalizeGlobe root kind folder stem device id codeHash archiveHash receipts snapshots =
  sliced = "{root}/{folder}";
  path = "{sliced}/{stem}.gcode.3mf";
  config = unwrap (J.parse (entry path "Metadata/project_settings.config"));
  setting key = case J.get key config |>? J.text of Ok t -> t | Err _ -> "";
  _ = check (setting "printer_model" == "Bambu Lab {device}") "Wrong printer in project";
  current = modelId (entry path "Metadata/slice_info.config");
  _ = check (current == "" or current == id) "Wrong printer ID in package";
  _ = if kind == "coupon" then couponChecks path setting else Unit;
  _ = if kind == "threaded" then threadedChecks path setting else Unit;
  extra = if kind == "coupon" then couponReport (receipts ! 0)
    else [("metadata_correction",J.JStr "Filled missing printer_model_id from installed {device} vendor profile; G-code bytes unchanged.")];
  _ = check (List.map hash receipts == snapshots) "Validation changed before finalization";
  stamped = stamp sliced path id archiveHash codeHash;
  report = J.pretty (J.JObj ([("package_sha256",J.JStr stamped),("gcode_sha256",J.JStr codeHash),("printer_model_id",J.JStr id)] + extra));
  _ = publish "{root}/{if kind == "coupon" then "coupon-package-validation.json" else "package-validation.json"}" (report + "\n");
  print report.

finalize root kind =
  (folder,stem,device,id) = case kind of
      "a1" -> ("slice","globe-a1","A1","N2S")
    | "p1s" -> ("slice","globe-p1s","P1S","C12")
    | "threaded" -> ("slice","globe-v2-p1s","P1S","C12")
    | "coupon" -> ("coupon-slice","thread-coupon-p1s","P1S","C12")
    | _ -> error "unknown globe plate: {kind}";
  modelFile = "/Applications/BambuStudio.app/Contents/Resources/profiles/BBL/machine/Bambu Lab {device}.json";
  _ = check (field "model_id" (load modelFile) == J.JStr id) "unexpected vendor printer identifier";
  path = "{root}/{folder}";
  codeHash = hash "{path}/plate_1.gcode";
  archiveHash = hash "{path}/{stem}.gcode.3mf";
  receipts = if kind == "threaded" then ["{path}/result.json","{root}/validation.json","{root}/toolpath-validation.json"]
             else if kind == "coupon" then ["{path}/result.json"] else [];
  snapshots = List.map hash receipts;
  _ = if List.len receipts == 0 then Unit else checkSlice path (kind == "coupon");
  _ = if kind == "threaded" then threadChecks root codeHash else Unit;
  finalizeGlobe root kind folder stem device id codeHash archiveHash receipts snapshots.
>! argv = args Unit;
  usage = "usage: finalize.sol MODEL-DIR a1|p1s|threaded|coupon";
  if List.has "--help" argv or List.has "-h" argv then print usage else
    opts = unwrap (C.parse [] argv);
    case C.operands opts of [dir,kind] ->
      root = Str.trim (unwrap (P.output (Proc.query (P.spec ["realpath",dir]))));
      finalize root kind
    | _ -> error usage.
