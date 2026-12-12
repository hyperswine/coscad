# Slice and send any model that has a print.json (2026-11-30). One driver for every model, so a
# model folder holds its job description and no build.sol / dispatch.sol or preset copies.
#
#   sol models/print.sol slice long-tweezers --printer x1c
#   sol models/print.sol slice long-tweezers --printer x2d --colour "#000000" --cooldown
#   sol models/print.sol send  long-tweezers --printer x2d --dry-run
#   sol models/print.sol send  long-tweezers --printer x2d --confirm-bed-clear --note "owner confirmed ..."
#   sol models/print.sol outcome models/turbofan-pip/pla-pure/x2d --result failed --layer 12 --cause "fan blade came off the bed"
#                                                    (how a sent job turned out: ok, failed or poor; kept in its print-run.json)
#   sol models/print.sol outcomes [--all]          (sent jobs with their outcome and checks; --all: also those without one)
#   sol models/print.sol outcomes --pull           (take the answers given on the dashboard into the jobs' run records)
#   sol models/print.sol spools --printer x2d      (state and loaded spools, read-only)
#   sol models/print.sol setspool --printer p1s --material PETG --idx GFG00 --colour "#00AE42" --temp-min 240 --temp-max 270
#   sol models/print.sol report --printer x2d --out FILE.json   (full status report, read-only)
#   sol models/print.sol photo  --printer x2d --out FILE.jpg    (one camera frame; any of the four printers)
#   sol models/print.sol detect --printer x2d [--out FILE.jpg]   (one camera frame judged for spaghetti)
#   sol models/print.sol detect --photo FILE.jpg                 (judge a picture already taken)
#   sol models/print.sol stop   --printer x2d --confirm-stop    (cancel the running job)
#   sol models/print.sol cool   --printer x2d [--minutes 10]    (run the cool-down fans now; idle printer only)
#   sol models/print.sol mass [--printer a1] [--push]           (filament left on each spool)
#   sol models/print.sol mass --record MODEL --printer a1 [--job NAME]   (take off a job that was sent but not recorded)
#   sol models/print.sol setmass --printer a1 --slot 1 --grams 1000      (AMS slot; --ams N for a second AMS)
#   sol models/print.sol setmass --printer x1c --external --grams 640    (external spool; X2D: --unit 254|255)
#   sol models/print.sol reload --printer x1c [--grams 1000]              (a new spool was loaded: start it at --grams,
#                                                    1000 if not given; name the feed as for setmass when there is more than one)
#
# The model is a folder holding print.json: a path, or a name under models/.
#
# slice options
#   --printer P        x1c, a1, p1s or x2d
#   --job NAME         output folder inside the model folder (default: the printer name)
#   --colour #RRGGBB   spool colour for every filament whose "colour" is ""
#   --cooldown[=MIN]   fans at full speed for MIN minutes after the print. On by default, 10
#                      minutes, on every printer with an auxiliary fan (x1c, p1s, x2d)
#   --no-cooldown      no fan run after the print (the same as --cooldown=0)
#   --set KEY=VALUE    one more process setting, after the job's own; may be repeated
#   --skip-analysis    do not check the stress reports print.json lists (recorded in job.json)
#   --filament-map "1 2"   nozzle for each filament on a two-nozzle printer (default: read from
#                          the printer's live spool report, read-only)
#   --bed N            for an "assembly": which of next's beds to slice (default: the only one)
# send options
#   --printer P, --job NAME as above; --dry-run, or --confirm-bed-clear --note TEXT
#   --accept-other-preset   send although a filament was sliced with the preset for another filament
#                      than the spool reports (the G-code's filament_ids against the spool's id);
#                      only when the owner chooses to; recorded in print-run.json
#   --accept-stale-hms ATTR:CODE   send past one HMS alert the printer keeps reporting, given as
#                      the printer's decimal attr and code (e.g. 83886592:196618), only when the
#                      owner has looked at the printer and chosen to; accepted only if raised at
#                      least a day ago, recorded in print-run.json (see models/lib/bambu.sol)
#
# print.json
#   {"name": "long-tweezers",            package and remote file names
#    "model": "print.coscad",            or "assembly": "x.assemble" (see Assemblies below)
#    "layout": "shelf",                  with "assembly": the bed layout to pin (default: the assembly's)
#    "filaments": [{"key": "pla", "material": "PLA", "colour": "", "idx": "", "preset": "pla"}],
#    "parts": [{"name": "main", "filament": "pla"}],
#    "supports": "pla",                  filament for supports (matters with two or more filaments)
#    "support_interface": "petg",        filament for the layers that touch the part (default: "supports")
#    "process": {"wall_loops": "8"},     settings laid over the shared process preset
#    "machine": {},                      settings laid over the shared machine preset (rarely needed)
#    "bed": "auto",
#    "position": [x, y],                 plate position of the model origin (default: footprint centred)
#    "options": {},                      extra fields for the printer's start command
#    "printers": {"x2d": {"bed": "textured_plate", "process": {}, "machine": {}}},
#    "analysis": {"reports": [{"source": "fea.coscad", "report": "fea/cases.json"}], "solid": true}}
#
# Presets come from models/presets/<printer>/: machine.json, process.json and filament/<preset>.json.
# A filament "preset" with a "/" or ending in .json is a file relative to the model folder instead.
# The bed is that machine preset, after the job's own machine settings are laid over it.
# A part taller than printable_height is refused. On the X2D a two-filament job must also stay
# in the area and height both nozzles share (the auxiliary nozzle starts at x = 20.5). One
# filament keeps the whole bed. A part, or the prime tower, that enters bed_exclude_area is
# refused: the X1C and P1S profiles list the filament-cutter corner there, and the A1 and X2D
# profiles do not. Clearing that field in print.json is the opt-out. Volumes: models/presets/README.md.
#
# Parts. One part without "main" renders the model as it stands. Otherwise each part is the model
# with its `main = ...` line replaced by the part's "main" (or its name), and the parts share one
# plate position, so colours stay registered.
#
# Assemblies (2026-12-06). With "assembly" in place of "model", slice runs `coscad next -o
# <job>/next/<name>` (with --layout= when print.json pins one) and slices the manifest's bed as it
# stands: each placement is its own slicer object, its variant's STL turned as the placement says and
# moved so its box is the placement's rectangle. A part's filament is its "parts" entry by part name
# ("rotor3" for instance rotor3_1), else the first filament. Placements must lie on the printer's
# bed, and one that reserves a brim is refused (per-object brims are not passed on yet). After
# slicing, the package's own plate (Metadata/plate_1.json) must hold one object per placement, each
# from its placement's STL and within 0.01 mm of its rectangle; the slicer's plate picture becomes
# <job>/bed.png, the final bed preview. job.json records the assembly, layout, bed, objects and that
# check, and its sources hold the assembly and every part source, so send refuses when any changed.
# Multi-material objects are not part of the manifest yet: use "model" for those.
#
# Analysis. When print.json has "analysis", slice refuses unless every listed `coscad stress` report
#   - exists, and was made from the source file as it is now (the report holds its source's SHA-256);
#   - passes its requested safety factor in every load case;
#   - used the material of the job's filaments (or of the entry's "filament");
#   - and, because the solver models a solid part, the process prints 100% infill. "solid": false
#     drops this last check for a model whose conclusions do not rest on a solid interior.
# --skip-analysis slices anyway and job.json says so.
#
# Checks (docs/2026-12-10-PRINT-CHECKS.md, docs/2026-12-10-PRINT-GEOMETRY-CHECK.md). slice runs
# `coscad printcheck` on each mesh it slices (what every body stands on: contact, height against
# footprint, shallow undersides that rise from the bed) and counts the layers that print faster than the
# filament's own minimum layer time even after the slicer slowed them (models/lib/sanity.sol),
# prints one line and keeps the figures in job.json under "checks". It reports; it does not refuse.
# send refuses a filament sliced with the preset for another filament than its spool's.
#
# Filament mass. When the printer acknowledges a job, send takes the slicer's gram estimate for each
# filament off the spool it prints from: models/printer-filament.json (see models/lib/filament.sol),
# which the dashboard at 3dprint.cswine.cloud shows. setmass tells it what a spool weighs now.
#
# slice writes <job>/job.json: what was sliced, for which spools, and the SHA-256 of the model and
# print.json (and of each analysed source). send reads it and refuses when any of them has changed since. The printer checks,
# upload, start and the once-only print-run.json are models/lib/bambu.sol.
J = use "std/jsondoc".
N = use "lib/num".
Bambu = use "lib/bambu".
Filament = use "lib/filament".
Bed = use "lib/bed".
Sanity = use "lib/sanity".

usage = "usage: sol models/print.sol slice|send MODEL --printer x1c|a1|p1s|x2d [options]; see the head of models/print.sol".
printers = ["x1c", "a1", "p1s", "x2d"].

# ---------------------------------------------------------------- small helpers
fieldsOf j = case J.fields j of Ok kvs -> kvs | Err _ -> [].
itemsOf j = case J.items j of Ok xs -> xs | Err _ -> [].
textOf j = case J.text j of Ok t -> t | Err _ -> "".
layer overrides base = List.fold (fn acc kv -> (k, v) = kv; J.set k v acc) base overrides.
sha path = h = Bambu.out ["sh", "-c", "shasum -a 256 \"$1\" | cut -d' ' -f1", "print-sha", path];
  if Str.len h == 64 then h else error "cannot hash {path}".
# Values of a repeated flag, in order.
allAfter flag argv = List.fold (fn acc i -> if argv ! i == flag then acc + [argv ! (i + 1)] else acc) [] (List.range 0 (List.len argv - 2)).
keyValue kv = i = Str.find 61 kv;
  if i < 1 then error "--set takes KEY=VALUE, not '{kv}'" else (Str.slice kv 0 i, J.JStr (Str.slice kv (i + 1) (Str.len kv))).
# Minutes of fan cool-down after the print. A printer with cool-down fans (an auxiliary fan: all
# but the A1) gets 10 by default (2026-12-07); --no-cooldown or --cooldown=0 turns it off.
cooldown p argv = given = List.fold (fn acc a -> if a == "--cooldown" then "10" else if a == "--no-cooldown" then "0" else if Str.startsWith "--cooldown=" a then Str.slice a 11 (Str.len a) else acc) "" argv;
  if given == "" then (if p.fans == [] then 0 else 10) else unwrap (Try.parseInt given).

# COSCAD, else the newest binary built in this checkout, else `coscad` from PATH.
builtCoscad root = built = Bambu.out ["sh", "-c", "ls -t \"$1\"/dist-newstyle/build/*/*/coscad-*/x/coscad/build/coscad/coscad 2>/dev/null | head -1", "print-coscad", root];
  if built == "" then "coscad" else built.
coscadBin root = case unwrap (Env.get "COSCAD") of
    EnvText path -> path
  | EnvMissing -> builtCoscad root.

# A folder holding print.json: absolute, or relative to the working directory, the repository or models/.
modelDir root target =
  cwd = unwrap (IO.cwd Unit);
  tries = if Str.startsWith "/" target then [target] else ["{cwd}/{target}", "{root}/{target}", "{root}/models/{target}"];
  found = List.filter (fn d -> Bambu.pathExists "{d}/print.json") tries;
  case found of
    d :: _ -> Bambu.out ["sh", "-c", "cd \"$1\" && pwd", "print-dir", d]
  | [] -> error "no print.json for '{target}' (looked in {Str.join ", " tries})".
readJob dir = unwrap (J.parse (Bambu.readText "{dir}/print.json")).
common argv = printer = Bambu.argAfter "--printer" argv;
  named = Bambu.argAfter "--job" argv;
  if not (List.has printer printers) then error usage else
  {printer = printer, jobName = if named == "" then printer else named}.

# ---------------------------------------------------------------- presets and filaments
presetDir root printer = "{root}/models/presets/{printer}".
filamentPreset root dir printer q =
  if q == "" then error "a filament in print.json has no \"preset\""
  else if Str.contains "/" q or Str.endsWith ".json" q then Bambu.within dir q
  else "{presetDir root printer}/filament/{q}.json".
# The job's filaments for one printer: preset files resolved, unset colours taken from --colour.
filamentsFor root dir printer colour job = J.JArr (List.map (fn f ->
    own = Bambu.text "colour" f;
    J.JObj [("key", J.JStr (Bambu.text "key" f)), ("material", J.JStr (Bambu.text "material" f)),
      ("colour", J.JStr (if own == "" then colour else own)), ("idx", J.JStr (Bambu.text "idx" f)),
      ("preset", J.JStr (filamentPreset root dir printer (Bambu.text "preset" f)))]) (Bambu.items "filaments" job)).
# Bed limits are models/lib/bed.sol, read from the machine preset.
fmax : F64 -> F64 -> F64 .
fmax a b = N.fmax a b.
fmin : F64 -> F64 -> F64 .
fmin a b = N.fmin a b.

# ---------------------------------------------------------------- parts
# "... bounds [x0 y0 z0] .. [x1 y1 z1]" from coscad stl.
bounds line = i = Str.indexOf "bounds [" line;
  t = if i < 0 then error "coscad stl printed no bounds: {line}" else Str.slice line (i + 8) (Str.len line);
  ws = Str.words (Str.replace "]" " " (Str.replace "[" " " (Str.replace ".." " " t)));
  List.map (fn w -> unwrap (Try.parseF64 w)) (List.take 6 ws).
withMain source expr = Str.join Bambu.nl (List.map (fn l -> if Str.startsWith "main = " l then "main = {expr}" else l) (Str.lines source)).
# Render one part into the job folder: {name, stl, box}.
render bin dir job model alone q =
  name = Bambu.text "name" q;
  given = Bambu.text "main" q;
  expr = if given != "" then given else if alone then "" else name;
  src = if expr == "" then "{dir}/{model}" else "{job}/{name}.coscad";
  u = if expr == "" then Unit else Bambu.putNow src (withMain (Bambu.readText "{dir}/{model}") expr + Bambu.nl);
  stl = "{job}/{name}.stl";
  ProcessResult code stdout err = Bambu.runCmd [bin, "stl", src, "-o", stl];
  if code != 0 then error "coscad failed on {name}: {err}{stdout}" else
  v = Bambu.runCmd ["rm", "-f", "{job}/{name}.scad"];
  {name = name, stl = stl, box = bounds stdout}.
# The box around every part: [x0, y0, x1, y1].
footprint : List {name : String, stl : String, box : List F64} -> List F64 .
footprint rendered = head = rendered ! 0; b0 = head.box;
  List.fold (fn acc r -> b = r.box;
    [fmin (acc ! 0) (b ! 0), fmin (acc ! 1) (b ! 1), fmax (acc ! 2) (b ! 3), fmax (acc ! 3) (b ! 4)])
  [b0 ! 0, b0 ! 1, b0 ! 3, b0 ! 4] rendered.

# Two-nozzle printers: which nozzle holds each tagged spool now (read-only status).
liveMap p tags = code = Bambu.accessCode p;
  u = Bambu.identity p code;
  pl = Bambu.plan p (Bambu.status p code) (Bambu.filamentsOf tags);
  u2 = print "spools now: {J.render (Bambu.planJson p pl)}";
  pl.filamentMap.

# ---------------------------------------------------------------- analysis
# The few fields needed from a stress report (one case or several), by jq: a --full report is tens
# of megabytes.
reportQuery = "\{material: .material.name, source: .artifacts.source.sha256, pass: .safety.pass, requested: .safety.requested, lowest: ([.safety, (.cases[]? | .safety)] | map(.in_plane, .across_layers) | map(select(. != null)) | min), failing: [.cases[]? | select(.safety.pass | not) | .name]\}".
# One {"source", "report", "filament"} entry: an error, or the record for job.json.
checkReport dir materials entry =
  source = Bambu.text "source" entry;
  report = Bambu.text "report" entry;
  u0 = if source == "" or report == "" then error "an analysis entry in print.json needs \"source\" and \"report\"" else Unit;
  rerun = "coscad stress {source} -o {report}";
  u1 = if Bambu.pathExists "{dir}/{report}" then Unit else error "no stress report {report}: run `{rerun}` in {dir}";
  ProcessResult code stdout err = Bambu.runCmd ["jq", "-c", reportQuery, "{dir}/{report}"];
  facts = if code != 0 then error "cannot read {report}: {err}" else unwrap (J.parse stdout);
  now = sha "{dir}/{source}";
  failing = List.map textOf (Bambu.items "failing" facts);
  material = Bambu.text "material" facts;
  wrong = List.filter (fn m -> Str.upper m != Str.upper material) materials;
  if Bambu.text "source" facts != now then error "{report} was made from an earlier {source}: run `{rerun}` in {dir}"
  else if Bambu.get "pass" facts != J.JBool True then
    error "{report} does not meet its safety factor {J.render (Bambu.get "requested" facts)} (lowest {J.render (Bambu.get "lowest" facts)}{if failing == [] then "" else "; cases " + Str.join ", " failing})"
  else if wrong != [] then error "{report} analysed {material}, but the job prints {Str.join ", " wrong}"
  else J.JObj [("source", J.JStr source), ("source_sha256", J.JStr now), ("report", J.JStr report), ("material", J.JStr material),
    ("safety_requested", Bambu.get "requested" facts), ("safety_lowest", Bambu.get "lowest" facts)].
# Every report, then the solid-interior rule against the process as it will be sliced.
checkAnalysis dir spec filaments process skip =
  analysis = Bambu.get "analysis" spec;
  entries = Bambu.items "reports" analysis;
  materialOf key = List.map (fn f -> Bambu.text "material" f) (List.filter (fn f -> key == "" or Bambu.text "key" f == key) (itemsOf filaments));
  infill = Bambu.text "sparse_infill_density" process;
  solid = Bambu.get "solid" analysis != J.JBool False;
  if entries == [] then J.JObj [("checked", J.JBool False), ("why", J.JStr "print.json lists no analysis")]
  else if skip then J.JObj [("checked", J.JBool False), ("why", J.JStr "--skip-analysis")]
  else
    reports = List.map (fn e -> checkReport dir (materialOf (Bambu.text "filament" e)) e) entries;
    if solid and infill != "100%" then error "the stress analysis models a solid part, but the process prints {infill} infill: set sparse_infill_density to 100%, or \"solid\": false in print.json's analysis"
    else J.JObj [("checked", J.JBool True), ("solid_interior_required", J.JBool solid), ("reports", J.JArr reports)].

# The prime tower must not land on the part. The preset gives it a fixed place (a slicer left to
# choose put it at x < 20.5 on the X2D, where the second nozzle cannot reach, 2026-12-01), so a
# large part can reach it. The tower is taken as a square of its width from (x, y); its depth
# grows with the purge volume and is not known before slicing. `towerMargin` covers brim and
# supports around the part. `box` is the parts' [x0, y0, x1, y1] on the bed.
towerMargin = 8.0.
setting : String -> J.Json -> F64 .
setting key process = case Try.parseF64 (Bambu.text key process) of Ok n -> n | Err _ -> 0.0 - 1.0.
mm : F64 -> String .
mm x = Bambu.show x.
# Text naming the exclusion a rectangle enters, or "" when it does not.
cutText lim x0 y0 x1 y1 =
  hits = Bed.hitCuts lim x0 y0 x1 y1;
  if List.len hits == 0 then "" else
    (a0, b0, a1, b1) = hits ! 0;
    "covers x {mm x0}..{mm x1}, y {mm y0}..{mm y1}, inside the filament-cutter exclusion (x {mm a0}..{mm a1}, y {mm b0}..{mm b1})".
towerClear printer process filaments box lim =
  tx = setting "wipe_tower_x" process;
  ty = setting "wipe_tower_y" process;
  tw = setting "prime_tower_width" process;
  active = filaments >= 2 and Bambu.text "enable_prime_tower" process == "1" and tx >= 0.0 and ty >= 0.0 and tw >= 0.0;
  towerCut = if active then cutText lim tx ty (tx + tw) (ty + tw) else "";
  if towerCut != "" then error "the prime tower at x {mm tx}, y {mm ty} ({mm tw} mm square) {towerCut}"
  else if not active then Unit
  else if (box ! 2) + towerMargin > tx and (box ! 0) - towerMargin < tx + tw and (box ! 3) + towerMargin > ty and (box ! 1) - towerMargin < ty + tw then
    error "the parts (x {mm (box ! 0)}..{mm (box ! 2)}, y {mm (box ! 1)}..{mm (box ! 3)}) come within {mm towerMargin} mm of the prime tower at x {mm tx}, y {mm ty} ({mm tw} mm wide): move the tower with \"wipe_tower_x\"/\"wipe_tower_y\" in print.json's process, or the parts with \"position\""
  else print "prime tower at x {mm tx}, y {mm ty}, clear of the parts".

# ---------------------------------------------------------------- assemblies
# print.json "assembly" (2026-12-06): `coscad next -o <job>/next/<name>` lays the bed out and its
# manifest is the plan. Each placement becomes its own slicer object whose box is the placement's
# rectangle, so the slicer's bed is the bed next packed. next turns a variant (rot_z 90) a quarter
# turn counter-clockwise, x, y -> -y, x, before shifting it into its w x d rectangle; the variant
# STLs next writes keep their own origin, so each object is moved by the rectangle's corner less
# its own box's.
fadd : F64 -> F64 -> F64 .
fadd a b = a + b.
fnear : F64 -> F64 -> Bool .
fnear a b = a - b < 0.01 and b - a < 0.01.
runNext bin dir job spec =
  layout = Bambu.text "layout" spec;
  base = "{job}/next/{Bambu.text "name" spec}";
  ProcessResult code stdout err = Bambu.runCmd ([bin, "next"] + (if layout == "" then [] else ["--layout={layout}"]) +
    ["-o", base, "{dir}/{Bambu.text "assembly" spec}"]);
  if code != 0 then error "coscad next failed ({code}): {err}{stdout}" else
  unwrap (J.parse (Bambu.readText "{base}_manifest.json")).
# --bed N, or the only bed.
chooseBed manifest argv =
  beds = Bambu.items "beds" manifest;
  given = Bambu.argAfter "--bed" argv;
  n = if given != "" then Bambu.toInt given else if List.len beds == 1 then 1
    else error "the assembly packs {List.len beds} beds: choose one with --bed N";
  case List.filter (fn b -> Bambu.num "index" b == n) beds of
    b :: _ -> b
  | [] -> error "the manifest has no bed {n} (it has {List.len beds})".
# "rotor3_1" -> "rotor3": next names an instance after its part and copy.
partOf instance = ws = Str.split 95 instance; Str.join "_" (List.take (List.len ws - 1) ws).
# The filament of a part: its entry in print.json "parts", else the first filament.
filamentKeyOf spec part = case List.filter (fn q -> Bambu.text "name" q == part) (Bambu.items "parts" spec) of
    q :: _ -> Bambu.text "filament" q
  | [] -> Bambu.text "key" (Bambu.items "filaments" spec ! 0).
# A quarter turn of an ASCII STL: x, y -> -y, x for vertices and normals, by flipping the sign
# token so every digit is kept.
turnScript = "function neg(s) \{ return substr(s, 1, 1) == \"-\" ? substr(s, 2) : \"-\" s \} $1 == \"vertex\" \{ print \"vertex \" neg($3) \" \" $2 \" \" $4; next \} $1 == \"facet\" \{ print \"facet normal \" neg($4) \" \" $3 \" \" $5; next \} \{ print \}".
# The box of an ASCII STL: [x0, x1, y0, y1, z0, z1].
boundsScript = "$1 == \"vertex\" \{ if (!n) \{ x0 = x1 = $2; y0 = y1 = $3; z0 = z1 = $4; n = 1 \} if ($2 < x0) x0 = $2; if ($2 > x1) x1 = $2; if ($3 < y0) y0 = $3; if ($3 > y1) y1 = $3; if ($4 < z0) z0 = $4; if ($4 > z1) z1 = $4 \} END \{ printf \"%.17g %.17g %.17g %.17g %.17g %.17g\", x0, x1, y0, y1, z0, z1 \}".
meshBox : String -> List F64 .
meshBox path = ws = Str.words (Bambu.out ["awk", boundsScript, path]);
  if List.len ws != 6 then error "{path} has no vertices" else List.map (fn w -> unwrap (Try.parseF64 w)) ws.
# One placement as a slicer object, its STL written to <job>/next/objects/<instance>.stl.
placedObject job variants tags spec ip = (index, pl) = ip;
  instance = Bambu.text "instance" pl;
  vid = Bambu.text "variant" pl;
  v = case List.filter (fn v -> Bambu.text "id" v == vid) variants of
      x :: _ -> x
    | [] -> error "placement {instance} names variant {vid}, which the manifest does not have";
  rot = if Bambu.has "rot_z" pl then Bambu.num "rot_z" pl else 0;
  brim = Bambu.real "brim_mm" pl;
  u0 = if brim > 0.0 then error "placement {instance} reserves a {mm brim} mm brim, and the driver does not pass per-object brims to the slicer yet" else Unit;
  x = Bambu.real "x" pl;
  y = Bambu.real "y" pl;
  w = Bambu.real "w" pl;
  d = Bambu.real "d" pl;
  height = unwrap (Bambu.realOf (Bambu.items "footprint" v ! 2));
  src = Bambu.text "mesh" v;
  dst = "{job}/next/objects/{instance}.stl";
  ProcessResult code _ err = if rot == 0 then Bambu.runCmd ["cp", src, dst]
    else if rot == 90 then Bambu.runCmd ["sh", "-c", "awk \"$1\" \"$2\" > \"$3\"", "print-turn", turnScript, src, dst]
    else error "placement {instance} turns {rot} degrees; the driver knows 0 and 90";
  if code != 0 then error "cannot write {dst}: {err}" else
  b = meshBox dst;
  u1 = if fnear ((b ! 1) - (b ! 0)) w and fnear ((b ! 3) - (b ! 2)) d and fnear ((b ! 5) - (b ! 4)) height then Unit
    else error "{instance} ({vid}, turned {rot}) measures {mm ((b ! 1) - (b ! 0))} x {mm ((b ! 3) - (b ! 2))} x {mm ((b ! 5) - (b ! 4))} mm, but its placement is {mm w} x {mm d} x {mm height} mm";
  part = partOf instance;
  key = filamentKeyOf spec part;
  {instance = instance, variant = vid, part = part, source = Bambu.text "source" v, rot = rot, filamentKey = key,
   path = dst, filament = Bambu.filamentIndex tags key, x = x - (b ! 0), y = y - (b ! 2), index = index,
   height = height, rect = [x, y, fadd x w, fadd y d], centre = [fadd x (w / 2.0), fadd y (d / 2.0), height / 2.0]}.
# A path under the model folder as the record keeps it: relative to that folder.
relative dir path = if Str.startsWith "{dir}/" path then Str.slice path (Str.len dir + 1) (Str.len path) else path.
unique xs = List.fold (fn acc x -> if List.has x acc then acc else acc + [x]) [] xs.
assemblyPlan bin dir job spec argv lim tags filaments =
  assembly = Bambu.text "assembly" spec;
  manifest = runNext bin dir job spec;
  bed = chooseBed manifest argv;
  u0 = Bambu.runCmd ["mkdir", "-p", "{job}/next/objects"];
  placements = Bambu.items "placements" bed;
  u1 = if List.len placements == 0 then error "bed {Bambu.num "index" bed} of the manifest has no placements" else Unit;
  objects = List.map (placedObject job (Bambu.items "variants" manifest) tags spec) (List.zip (List.range 1 (List.len placements)) placements);
  outside = List.filter (fn o -> r = o.rect; (r ! 0) < 0.0 or (r ! 1) < 0.0 or (r ! 2) > lim.w or (r ! 3) > lim.d) objects;
  u2 = if List.len outside == 0 then Unit
    else error "{Str.join ", " (List.map (fn o -> o.instance) outside)} reach past the {mm lim.w} x {mm lim.d} mm bed: give the assembly's plate this printer's bed";
  zone = Bed.region lim filaments;
  outShared = if not zone.shared then [] else List.filter (fn o -> r = o.rect; not (Bed.fitsXY (r ! 0) (r ! 1) (r ! 2) (r ! 3) zone)) objects;
  u2b = if List.len outShared == 0 then Unit
    else error "{Str.join ", " (List.map (fn o -> o.instance) outShared)} reach outside the area both nozzles can reach (x {mm zone.x0}..{mm zone.x1}, y {mm zone.y0}..{mm zone.y1})";
  worst = List.fold (fn acc o -> if o.height > acc.height then o else acc) (objects ! 0) objects;
  u2c = if Bed.fitsZ worst.height zone then Unit
    else error "{worst.instance} is {mm worst.height} mm tall, over this printer's printable height of {mm zone.z} mm";
  cutOnes = List.filter (fn o -> r = o.rect; cutText lim (r ! 0) (r ! 1) (r ! 2) (r ! 3) != "") objects;
  blamed = if List.len cutOnes == 0 then "" else
    o0 = cutOnes ! 0; r0 = o0.rect; cutText lim (r0 ! 0) (r0 ! 1) (r0 ! 2) (r0 ! 3);
  u2d = if List.len cutOnes == 0 then Unit
    else error "{Str.join ", " (List.map (fn o -> o.instance) cutOnes)} {blamed}";
  first = objects ! 0;
  box = List.fold (fn acc o -> r = o.rect; [fmin (acc ! 0) (r ! 0), fmin (acc ! 1) (r ! 1), fmax (acc ! 2) (r ! 2), fmax (acc ! 3) (r ! 3)]) first.rect objects;
  u3 = print "assembly {assembly}: bed {Bambu.num "index" bed} of {List.len (Bambu.items "beds" manifest)}, {List.len objects} objects in x {mm (box ! 0)}..{mm (box ! 2)}, y {mm (box ! 1)}..{mm (box ! 3)}";
  parts = unique (List.map (fn o -> o.source) objects);
  layout = Bambu.text "layout" spec;
  # next names the layout in the manifest unless it is the default, shelf.
  used = Bambu.text "layout" (Bambu.get "bed" manifest);
  {rendered = [], center = (0.0, 0.0), objects = objects, box = box,
   sources = [(assembly, J.JStr (sha "{dir}/{assembly}"))] + List.map (fn src -> (relative dir src, J.JStr (sha src))) parts,
   extra = [("assembly", J.JStr assembly), ("layout", J.JStr (if used == "" then "shelf" else used)), ("layout_pinned", J.JBool (layout != "")),
     ("bed_index", Bambu.get "index" bed), ("beds", J.JNum (List.len (Bambu.items "beds" manifest))),
     ("assembly_only", Bambu.get "assembly_only" manifest),
     ("objects", J.JArr (List.map (fn o -> J.JObj [("instance", J.JStr o.instance), ("variant", J.JStr o.variant), ("filament", J.JStr o.filamentKey),
       ("x", Bambu.jreal (o.rect ! 0)), ("y", Bambu.jreal (o.rect ! 1)), ("rot_z", J.JNum o.rot)]) objects))]}.

# After slicing, the package's own account of the plate against the plan: one slicer object per
# placement (Metadata/plate_1.json "bbox_objects", named assemble_<index>), each made from its
# placement's STL (model_settings.config) and standing where its placement puts it, to 0.01 mm. The
# slicer's box of an object is the box of what touches the bed, so it is compared with the box of
# the STL's lowest vertices moved to the placement: for a part with a chamfered foot that is smaller
# than the placement's rectangle (2026-12-12; a chamfered tyre was refused as 0.9 mm off). An
# object that fills its rectangle is still held to 0.01 mm.
# The slicer's picture of the plate becomes the job's bed preview, bed.png.
# The x, y box of an ASCII STL's lowest vertices (within 1 micron of its lowest z): [x0, y0, x1, y1].
footScript = "$1 == \"vertex\" \{ n++; x[n] = $2; y[n] = $3; z[n] = $4; if (n == 1 || $4 < z0) z0 = $4 \} END \{ for (i = 1; i <= n; i++) if (z[i] - z0 < 0.001) \{ if (!m) \{ x0 = x1 = x[i]; y0 = y1 = y[i]; m = 1 \} if (x[i] < x0) x0 = x[i]; if (x[i] > x1) x1 = x[i]; if (y[i] < y0) y0 = y[i]; if (y[i] > y1) y1 = y[i] \} printf \"%.17g %.17g %.17g %.17g\", x0, y0, x1, y1 \}".
footBox : String -> List F64 .
footBox path = ws = Str.words (Bambu.out ["awk", footScript, path]);
  if List.len ws != 4 then error "{path} has no vertices" else List.map (fn w -> unwrap (Try.parseF64 w)) ws.
sourceFiles package = lines = Str.lines (Bambu.out ["sh", "-c",
    "unzip -p \"$1\" Metadata/model_settings.config | grep -o -E 'value=\"assemble_[0-9]+\"|key=\"source_file\" value=\"[^\"]*\"' | sed -E 's/.*value=\"([^\"]*)\"/\\1/'",
    "print-pkg", package]);
  (pairs, _) = List.fold (fn acc l -> (ps, cur) = acc; if Str.startsWith "assemble_" l then (ps, l) else (ps + [(cur, l)], cur)) ([], "") lines;
  pairs.
fabs : F64 -> F64 .
fabs a = if a < 0.0 then 0.0 - a else a.
checkPlacements job package objects =
  plate = unwrap (J.parse (Bambu.out ["unzip", "-p", package, "Metadata/plate_1.json"]));
  boxes = Bambu.items "bbox_objects" plate;
  files = sourceFiles package;
  u0 = if List.len boxes != List.len objects then error "the slicer has {List.len boxes} objects on the plate, the plan {List.len objects}" else Unit;
  offsets = List.map (fn o ->
      object = "assemble_{o.index}";
      box = case List.filter (fn b -> Bambu.text "name" b == object) boxes of
          b :: _ -> List.map (fn j -> unwrap (Bambu.realOf j)) (Bambu.items "bbox" b)
        | [] -> error "the slicer has no object {object} ({o.instance})";
      file = Bambu.lookup object files;
      u = if file != "{o.instance}.stl" then error "slicer object {object} came from '{file}', not {o.instance}.stl" else Unit;
      foot = footBox o.path;
      want = [(foot ! 0) + o.x, (foot ! 1) + o.y, (foot ! 2) + o.x, (foot ! 3) + o.y];
      off to = List.fold (fn acc i -> fmax acc (fabs ((box ! i) - (to ! i)))) 0.0 (List.range 0 3);
      whole = off o.rect;
      # A foot smaller than the box (a chamfer) is cut by the slicer at its own height and
      # resolution, so that comparison is only good to about 0.1 mm: 0.15 passes.
      (o.instance, if whole <= 0.01 then whole else if off want <= 0.15 then 0.0 else off want)) objects;
  (worstName, worst) = List.fold (fn acc ow -> (_, a) = acc; (_, w) = ow; if w > a then ow else acc) ("", 0.0) offsets;
  u1 = if worst > 0.01 then error "the slicer put {worstName} {mm worst} mm away from its placement" else Unit;
  ProcessResult code _ err = Bambu.runCmd ["sh", "-c", "unzip -p \"$1\" Metadata/plate_1.png > \"$2\"", "print-preview", package, "{job}/bed.png"];
  u2 = if code != 0 then error "cannot extract the bed preview: {err}" else Unit;
  u3 = print "placements: {List.len objects} slicer objects, each its placement's STL, the farthest ({worstName}) {mm (Bambu.rounded 10000 worst)} mm off; bed preview {job}/bed.png";
  J.JObj [("objects", J.JNum (List.len objects)), ("farthest_mm", Bambu.jreal (Bambu.rounded 10000 worst)), ("farthest", J.JStr worstName),
    ("bed_type", Bambu.get "bed_type" plate), ("preview", J.JStr "bed.png")].

# The model as one object (or one registered group of parts) at print.json "position", or centred.
directPlan bin dir job spec lim printer filaments =
  model = Bambu.text "model" spec;
  parts = Bambu.items "parts" spec;
  rendered = List.map (render bin dir job model (List.len parts == 1)) parts;
  u3 = if List.len rendered == 0 then error "print.json names no parts" else Unit;
  f = footprint rendered;
  w = (f ! 2) - (f ! 0);
  h = (f ! 3) - (f ! 1);
  zone = Bed.region lim filaments;
  u4 = if (not zone.shared) and (w > lim.w or h > lim.d) then
      error "footprint {mm w} x {mm h} mm does not fit the {printer} bed ({mm lim.w} x {mm lim.d} mm)" else Unit;
  given = Bambu.items "position" spec;
  cx = if given == [] then lim.w / 2.0 - ((f ! 0) + (f ! 2)) / 2.0 else unwrap (Bambu.realOf (given ! 0));
  cy = if given == [] then lim.d / 2.0 - ((f ! 1) + (f ! 3)) / 2.0 else unwrap (Bambu.realOf (given ! 1));
  placed = [cx + (f ! 0), cy + (f ! 1), cx + (f ! 2), cy + (f ! 3)];
  place = if zone.shared then "the area both nozzles can reach" else "the bed";
  u4b = if (zone.shared or given != []) and not (Bed.fitsXY (placed ! 0) (placed ! 1) (placed ! 2) (placed ! 3) zone) then
      error "the parts cover x {mm (placed ! 0)}..{mm (placed ! 2)}, y {mm (placed ! 1)}..{mm (placed ! 3)}, outside {place} (x {mm zone.x0}..{mm zone.x1}, y {mm zone.y0}..{mm zone.y1})" else Unit;
  peak = List.fold (fn acc r -> b = r.box; t = (b ! 5) - (b ! 2); if t > acc then t else acc) 0.0 rendered;
  u4c = if Bed.fitsZ peak zone then Unit else error "the part is {mm peak} mm tall, over the {printer}'s printable height of {mm zone.z} mm";
  cutParts = List.filter (fn r -> b = r.box; cutText lim (cx + (b ! 0)) (cy + (b ! 1)) (cx + (b ! 3)) (cy + (b ! 4)) != "") rendered;
  firstCut = if List.len cutParts == 0 then "" else
    p0 = cutParts ! 0; b0 = p0.box; cutText lim (cx + (b0 ! 0)) (cy + (b0 ! 1)) (cx + (b0 ! 3)) (cy + (b0 ! 4));
  u4d = if List.len cutParts == 0 then Unit
    else error "{Str.join ", " (List.map (fn r -> r.name) cutParts)} on the {printer} {firstCut}";
  u5 = print "footprint {mm w} x {mm h} mm, {mm peak} mm tall, placed at {mm cx}, {mm cy}";
  {rendered = rendered, center = (cx, cy), objects = [], box = placed,
   sources = [(model, J.JStr (sha "{dir}/{model}"))], extra = []}.

# ---------------------------------------------------------------- slice
sliceJob root dir argv =
  c = common argv;
  p = Bambu.printer c.printer;
  spec = readJob dir;
  name = Bambu.text "name" spec;
  model = Bambu.text "model" spec;
  assembly = Bambu.text "assembly" spec;
  own = Bambu.get c.printer (Bambu.get "printers" spec);
  u0 = if name == "" or (model == "") == (assembly == "") then error "print.json needs \"name\" and one of \"model\" or \"assembly\""
    else if assembly != "" and Bambu.has "position" spec then error "\"position\" places a \"model\"; an assembly's placements come from coscad next"
    else Unit;
  job = "{dir}/{c.jobName}";
  # A printed job's folder is its record: the package there is the one print-run.json names.
  u1 = if Bambu.pathExists "{job}/print-run.json" then error "{job} was printed (print-run.json): slice into another folder with --job NAME"
    else Bambu.runCmd ["mkdir", "-p", job];
  bin = coscadBin root;
  u2 = print "coscad: {bin} ({Bambu.out [bin, "--version"]})";
  presets = presetDir root c.printer;
  machine0 = unwrap (J.parse (Bambu.readText "{presets}/machine.json"));
  # Job machine settings win, so clearing bed_exclude_area in print.json is the opt-out.
  machine = layer (fieldsOf (Bambu.get "machine" own)) (layer (fieldsOf (Bambu.get "machine" spec)) machine0);
  lim = Bed.limits machine;
  filaments = filamentsFor root dir c.printer (Bambu.argAfter "--colour" argv) spec;
  nFil = List.len (Bambu.items "filaments" spec);
  tags = J.JObj [("dir", J.JStr dir), ("filaments", filaments), ("parts", J.JArr (Bambu.items "parts" spec))];
  plan = if assembly == "" then directPlan bin dir job spec lim c.printer nFil else assemblyPlan bin dir job spec argv lim tags nFil;
  supports = Bambu.text "supports" spec;
  interfaces = Bambu.text "support_interface" spec;
  index key = J.JStr (str (Bambu.filamentIndex tags key));
  support = if List.len (Bambu.items "filaments" spec) < 2 then [] else
    (if supports == "" then [] else [("support_filament", index supports)]) +
    (if interfaces != "" then [("support_interface_filament", index interfaces)] else if supports != "" then [("support_interface_filament", index supports)] else []);
  sets = List.map keyValue (allAfter "--set" argv);
  process = layer sets (layer (fieldsOf (Bambu.get "process" own)) (layer (fieldsOf (Bambu.get "process" spec)) (layer support
    (unwrap (J.parse (Bambu.readText "{presets}/process.json"))))));
  ut = towerClear c.printer process (List.len (Bambu.items "filaments" spec)) plan.box lim;
  analysis = checkAnalysis dir spec filaments process (List.has "--skip-analysis" argv);
  ua = print "analysis: {J.render analysis}";
  analysed = List.map (fn e -> src = Bambu.text "source" e; (src, J.JStr (sha "{dir}/{src}"))) (if Bambu.get "checked" analysis == J.JBool True then Bambu.items "reports" (Bambu.get "analysis" spec) else []);
  u6 = Bambu.putNow "{job}/process.json" (J.pretty process + Bambu.nl);
  u7 = Bambu.putNow "{job}/machine.json" (J.pretty (Bambu.withCooldown p machine (cooldown p argv)) + Bambu.nl);
  mapGiven = Bambu.argAfter "--filament-map" argv;
  fmap = if List.len p.physical < 2 then "" else if mapGiven != "" then mapGiven else liveMap p tags;
  package = "{name}-{c.jobName}";
  result = if assembly == "" then Bambu.slice {dir = job, tags = tags, stls = List.map (fn r -> (r.name, r.stl)) plan.rendered, machine = "{job}/machine.json",
      process = "{job}/process.json", center = plan.center, filamentMap = fmap, name = package}
    else Bambu.sliceList {dir = job, tags = tags, machine = "{job}/machine.json", process = "{job}/process.json", name = package}
      (Bambu.assembleListOf package fmap (List.map (fn o -> {path = o.path, filament = o.filament, x = o.x, y = o.y, index = o.index}) plan.objects));
  layerCheck = Sanity.layerTime "{job}/slice/plate_1.gcode";
  ul = print (Sanity.layerLine layerCheck);
  (centreX, centreY) = plan.center;
  meshes = placedOnce (if assembly == "" then List.map (fn r -> {path = r.stl, x = centreX, y = centreY}) plan.rendered
    else List.map (fn o -> {path = o.path, x = o.x, y = o.y}) plan.objects);
  geometry = Sanity.geometry bin "{job}/slice/plate_1.gcode" meshes;
  ug = print (Sanity.geometryLines geometry);
  checked = if assembly == "" then [] else [("placement_check", checkPlacements job (Bambu.text "package" result) plan.objects)];
  ownBed = Bambu.text "bed" own;
  jobBed = Bambu.text "bed" spec;
  # The record keeps print.json's own preset names, so it holds no path of this machine.
  recorded = J.JArr (List.map (fn pair -> (f, s) = pair; J.set "preset" (Bambu.get "preset" s) f) (List.zip (itemsOf filaments) (Bambu.items "filaments" spec)));
  record = J.JObj ([("name", J.JStr name), ("printer", J.JStr c.printer), ("job", J.JStr c.jobName),
    ("cooldown_min", J.JNum (cooldown p argv)),
    ("package", J.JStr "slice/{package}.gcode.3mf"), ("bed", J.JStr (if ownBed != "" then ownBed else if jobBed != "" then jobBed else "auto")),
    ("filaments", recorded), ("options", J.JObj (fieldsOf (Bambu.get "options" spec))), ("settings", J.JObj (fieldsOf (Bambu.get "process" spec) + fieldsOf (Bambu.get "process" own) + sets)),
    ("sources", J.JObj ([("print.json", J.JStr (sha "{dir}/print.json"))] + plan.sources + analysed)), ("analysis", analysis)] + plan.extra + checked +
    [("checks", J.JObj [("layer_time", layerCheck), ("geometry", geometry)])] +
    [("coscad", J.JStr (Bambu.out [bin, "--version"])), ("sliced_at", J.JStr (Bambu.now Unit)), ("result", J.without "package" result)]);
  u8 = Bambu.putNow "{job}/job.json" (J.pretty record + Bambu.nl);
  print (J.pretty result).

# ---------------------------------------------------------------- send
changed dir kv = (file, was) = kv; sha (Bambu.within dir file) != textOf was.
# "-coolN" in the name the printer reports, so the dashboard at 3dprint.cswine.cloud can count
# the cool-down's N minutes down (fprisc examples/printer-dashboard/printertelemetry.fpr reads it).
coolTag record = case Bambu.get "cooldown_min" record of J.JNum n -> (if n > 0 then "-cool{n}" else "") | _ -> "".
# The printer took the job: take each filament's estimate off its spool and tell the dashboard.
recordFilament root p name grams pl =
  uses = List.map (fn pair -> (r, g) = pair; (r.feed, g)) (List.zip pl.rows grams);
  noted = if List.len grams == List.len pl.rows then Filament.used root p name uses else J.JNull;
  u = print (if noted == J.JNull then "filament: NOT recorded (job.json has {List.len grams} gram estimates for {List.len pl.rows} filaments)"
    else "filament: " + Str.join "; " (List.map Filament.describe (itemsOf noted)));
  u2 = if noted == J.JNull then Unit else print (Filament.push root);
  noted.
sendJob root dir argv =
  c = common argv;
  job = "{dir}/{c.jobName}";
  u0 = if Bambu.pathExists "{job}/job.json" then Unit else error "no {job}/job.json: slice first (sol models/print.sol slice ... --printer {c.printer})";
  record = unwrap (J.parse (Bambu.readText "{job}/job.json"));
  stale = List.map (fn kv -> (file, was) = kv; file) (List.filter (changed dir) (fieldsOf (Bambu.get "sources" record)));
  u1 = if stale == [] then Unit else error "{Str.join ", " stale} changed since {job} was sliced: slice again";
  u2 = if Bambu.text "printer" record == c.printer then Unit else error "{job} was sliced for {Bambu.text "printer" record}, not {c.printer}";
  grams = List.map (fn g -> case Bambu.realOf g of Ok n -> n | Err _ -> 0.0) (Bambu.items "grams" (Bambu.get "result" record));
  remote = "{Bambu.text "name" record}-{c.jobName}{coolTag record}-{Bambu.stamp Unit}.gcode.3mf";
  staleHms = Bambu.argAfter "--accept-stale-hms" argv;
  Bambu.dispatchWith (List.has "--accept-other-preset" argv) (if staleHms == "" then [] else [staleHms]) (fn pl -> noted = recordFilament root (Bambu.printer c.printer) (Str.replace ".gcode.3mf" "" remote) grams pl;
      u = Sanity.noteSent root c.printer (Str.slice job (Str.len root + 1) (Str.len job)) (Str.replace ".gcode.3mf" "" remote) (Bambu.get "checks" record);
      up = print (Sanity.pushChecks root);
      noted) {dir = job, printer = c.printer, package = "{job}/{Bambu.text "package" record}",
      remote = remote,
      filaments = Bambu.filamentsOf (J.set "dir" (J.JStr dir) record), bed = Bambu.text "bed" record,
      options = fieldsOf (Bambu.get "options" record)}
    (List.has "--confirm-bed-clear" argv) (Bambu.argAfter "--note" argv) (List.has "--dry-run" argv).

# ---------------------------------------------------------------- outcomes
# How a sent job turned out, written into its print-run.json as "print_outcome" ("outcome" was
# already used, in other shapes, by four older records). The job is the folder holding it.
results = ["ok", "failed", "poor"].
jobFolder root target =
  cwd = unwrap (IO.cwd Unit);
  tries = if Str.startsWith "/" target then [target] else ["{cwd}/{target}", "{root}/{target}", "{root}/models/{target}"];
  case List.filter (fn d -> Bambu.pathExists "{d}/print-run.json") tries of
    d :: _ -> d
  | [] -> error "no print-run.json for '{target}': an outcome belongs to a job that was sent (looked in {Str.join ", " tries})".
outcome root target argv =
  job = jobFolder root target;
  result = Bambu.argAfter "--result" argv;
  layer = Bambu.argAfter "--layer" argv;
  cause = Bambu.argAfter "--cause" argv;
  u0 = if List.has result results then Unit else error "outcome needs --result ok|failed|poor [--layer N] [--cause TEXT] [--note TEXT]";
  u1 = if layer == "" or Bambu.toInt layer >= 0 then Unit else error "--layer takes a layer number, not '{layer}'";
  u2 = if result == "ok" or cause != "" then Unit else error "a {result} outcome needs --cause TEXT (a few words: what went wrong)";
  ran = unwrap (J.parse (Bambu.readText "{job}/print-run.json"));
  u3 = if Bambu.has "print_outcome" ran then print "replacing: {J.render (Bambu.get "print_outcome" ran)}" else Unit;
  entry = J.JObj ([("result", J.JStr result)] + (if layer == "" then [] else [("layer", J.JNum (Bambu.toInt layer))]) +
    (if cause == "" then [] else [("cause", J.JStr cause)]) +
    (if Bambu.argAfter "--note" argv == "" then [] else [("note", J.JStr (Bambu.argAfter "--note" argv))]) + [("recorded_at", J.JStr (Bambu.now Unit))]);
  u4 = Bambu.putNow "{job}/print-run.json" (J.pretty (J.set "print_outcome" entry ran) + Bambu.nl);
  print "{job}: {J.render entry}".
# Every sent job under models/ with what is known of how it went and its layer-time check
# (from job.json, else worked out from the G-code when it is still there).
# Each mesh once per place it stands on the plate.
placedOnce ms = (kept, _) = List.fold (fn (acc, seen) m -> k = "{m.path}@{Bambu.show m.x},{Bambu.show m.y}";
  if List.has k seen then (acc, seen) else (acc + [m], seen + [k])) ([], []) ms; kept.
hereIn root p = i = Str.indexOf "/models/" p; if i < 0 then p else "{root}{Str.slice p i (Str.len p)}".
# Answers given on the dashboard ("Printed well", "Poor", "Failed" under a printer's Details) are
# written into the job's print-run.json. An answer is for the job the dashboard named: the folder
# must still hold the run of that name. An outcome typed with `outcome` is never replaced; an
# earlier dashboard answer is, by a later one.
pullOutcomes root =
  case Sanity.pullOutcomes Unit of
      Err why -> print "outcomes: the dashboard's answers could not be read ({why})"
    | Ok answers ->
        lines = List.map (fn a ->
          ref = Bambu.text "ref" a; at = Bambu.text "at" a; result = Bambu.text "result" a;
          run = "{root}/{ref}/print-run.json";
          if Str.indexOf "models/" ref != 0 or Str.indexOf ".." ref >= 0 or not (List.has result results) then "skipped (not a job answer): {J.render a}"
          else if not (Bambu.pathExists run) then "skipped ({ref} has no run record here): {result}"
          else
            ran = unwrap (J.parse (Bambu.readText run));
            had = Bambu.get "print_outcome" ran;
            if Bambu.text "remote_name" ran != "{Bambu.text "job" a}.gcode.3mf" then "skipped ({ref} now holds another run than {Bambu.text "job" a}): {result}"
            else if had != J.JNull and not (Bambu.has "dashboard_at" had) then "kept ({ref} already has a typed outcome: {Bambu.text "result" had}); dashboard said {result}"
            else if Bambu.text "dashboard_at" had == at then "already recorded ({ref}: {result})"
            else
              entry = J.JObj ([("result", J.JStr result)] + (if result == "ok" then [] else [("cause", J.JStr "not stated (said on the dashboard)")]) +
                [("note", J.JStr "said on the dashboard"), ("dashboard_at", J.JStr at), ("recorded_at", J.JStr (Bambu.now Unit))]);
              u = Bambu.putNow run (J.pretty (J.set "print_outcome" entry ran) + Bambu.nl);
              "recorded {ref}: {result}") answers;
        print (if lines == [] then "outcomes: no answers on the dashboard yet" else Str.join Bambu.nl lines).
outcomes root argv =
  all = List.has "--all" argv;
  runs = Str.lines (Bambu.out ["sh", "-c", "cd \"$1\" && find models -name print-run.json | sort", "print-outcomes", root]);
  rows = List.fold (fn acc path ->
      job = Str.slice path 0 (Str.len path - Str.len "/print-run.json");
      ran = unwrap (J.parse (Bambu.readText "{root}/{path}"));
      o = Bambu.get "print_outcome" ran;
      if o == J.JNull and not all then acc else
      gcode = "{root}/{job}/slice/plate_1.gcode";
      record = if Bambu.pathExists "{root}/{job}/job.json" then unwrap (J.parse (Bambu.readText "{root}/{job}/job.json")) else J.JNull;
      kept = Bambu.get "layer_time" (Bambu.get "checks" record);
      c = if kept != J.JNull then kept else if Bambu.pathExists gcode then Sanity.layerTime gcode else J.JNull;
      check = if c == J.JNull then "-" else "{Bambu.num "short_layers" c}/{Bambu.num "layers" c} short, ratio {Bambu.show (Bambu.real "ratio" c)}";
      # The meshes the job was sliced from: its assemble list names them, by the path they had then.
      listed = if Bambu.pathExists "{root}/{job}/assemble-list.json" then unwrap (J.parse (Bambu.readText "{root}/{job}/assemble-list.json")) else J.JNull;
      first key ob = case Bambu.items key ob of v :: _ -> (case Bambu.realOf v of Ok x -> x | Err _ -> 0.0) | [] -> 0.0;
      stls = List.filter (fn m -> Bambu.pathExists m.path) (placedOnce (List.map (fn ob -> {path = hereIn root (Bambu.text "path" ob), x = first "pos_x" ob, y = first "pos_y" ob})
        (List.concat (List.map (fn pl -> Bambu.items "objects" pl) (Bambu.items "plates" listed)))));
      gcodeFile = if Bambu.pathExists "{root}/{job}/slice/plate_1.gcode" then "{root}/{job}/slice/plate_1.gcode" else "";
      keptGeo = Bambu.get "geometry" (Bambu.get "checks" record);
      geo = if keptGeo != J.JNull then keptGeo else Sanity.geometry (coscadBin root) gcodeFile stls;
      said = if o == J.JNull then "not recorded" else Bambu.text "result" o + (if Bambu.has "layer" o then " at layer {Bambu.num "layer" o}" else "") + (if Bambu.text "cause" o == "" then "" else ": {Bambu.text "cause" o}");
      acc + ["{job} | {said} | layer time {check} | {Sanity.geometryBrief geo}"]) [] (List.filter (fn l -> l != "") runs);
  print (if List.len rows == 0 then "no outcomes recorded yet: sol models/print.sol outcome JOB-FOLDER --result ok|failed|poor" else Str.join Bambu.nl rows).

# ---------------------------------------------------------------- spools
spools argv = p = Bambu.printer (Bambu.argAfter "--printer" argv);
  code = Bambu.accessCode p;
  u = Bambu.identity p code;
  report = Bambu.status p code;
  u2 = print "state: {J.render (Bambu.summary report)}";
  print (Str.join Bambu.nl (List.map (fn f -> "{Bambu.describe f}, nozzle {Bambu.nozzleOf p report f}") (Bambu.feeds report))).

# ---------------------------------------------------------------- filament mass
mass root argv = target = Bambu.argAfter "--record" argv;
  if target != "" then recordSent root (modelDir root target) argv else
  u = print (Filament.show root (Bambu.argAfter "--printer" argv));
  if List.has "--push" argv then print (Filament.push root) else Unit.
# A job the printer took whose filament was never taken off (sent before the ledger existed, or
# the driver stopped early): record it once, against the spools the job would use as loaded now.
recordSent root dir argv =
  c = common argv;
  job = "{dir}/{c.jobName}";
  u0 = if Bambu.pathExists "{job}/print-run.json" then Unit else error "no {job}/print-run.json: this job was never sent";
  ran = unwrap (J.parse (Bambu.readText "{job}/print-run.json"));
  u1 = if Bambu.has "filament" ran then error "{job} already has its filament recorded" else Unit;
  u2 = if Bambu.has "reply" ran and Bambu.get "reply" ran != J.JNull then Unit else error "{job} was not acknowledged by the printer (phase {Bambu.text "phase" ran})";
  record = unwrap (J.parse (Bambu.readText "{job}/job.json"));
  p = Bambu.printer c.printer;
  code = Bambu.accessCode p;
  u3 = Bambu.identity p code;
  pl = Bambu.plan p (Bambu.status p code) (Bambu.filamentsOf (J.set "dir" (J.JStr dir) record));
  grams = List.map (fn g -> case Bambu.realOf g of Ok n -> n | Err _ -> 0.0) (Bambu.items "grams" (Bambu.get "result" record));
  noted = recordFilament root p (Str.replace ".gcode.3mf" "" (Bambu.text "remote_name" ran)) grams pl;
  if noted == J.JNull then Unit else Bambu.putNow "{job}/print-run.json" (J.pretty (J.set "filament" noted ran) + Bambu.nl).
# The spool's mass now, in grams of filament (a full 1 kg spool is 1000), for one loaded feed.
setmass reload root argv = p = Bambu.printer (Bambu.argAfter "--printer" argv);
  given = Bambu.argAfter "--grams" argv;
  grams = if reload and given == "" then 1000 else case Try.parseInt given of Ok n -> n | Err _ -> 0 - 1;
  external = List.has "--external" argv;
  slot = Bambu.toInt (Bambu.argAfter "--slot" argv);
  ams = if Bambu.argAfter "--ams" argv == "" then 1 else Bambu.toInt (Bambu.argAfter "--ams" argv);
  unit = Bambu.toInt (Bambu.argAfter "--unit" argv);
  named = external or (slot >= 1 and ams >= 1);
  only = reload and not external and Bambu.argAfter "--slot" argv == "";
  ok = grams >= 0 and grams <= 10000 and (named or only);
  code = if ok then Bambu.accessCode p else error "setmass needs --printer, --grams N (0..10000) and --slot N [--ams N] or --external [--unit N]; reload may leave out --grams (1000) and, with one spool loaded, the feed";
  u = Bambu.identity p code;
  loaded = Bambu.feeds (Bambu.status p code);
  fits = if only then loaded else List.filter (fn f -> if external then f.external and (unit < 0 or f.unit == unit) else not f.external and f.unit == ams - 1 and f.slot == slot - 1) loaded;
  f = case fits of
      [x] -> x
    | [] -> error "{p.name} reports no such spool; loaded: {Str.join "; " (List.map Bambu.describe loaded)}"
    | _ -> error "{p.name} has more than one {if only then "spool: add --slot N or --external" else "external spool: add --unit N"}; loaded: {Str.join "; " (List.map Bambu.describe loaded)}";
  e = Filament.setMass root p f (F64.ofInt grams);
  u2 = print "{p.name}  {Filament.describe e}";
  print (Filament.push root).

# ---------------------------------------------------------------- setspool
# Tell a printer what is on its external spool (the printer cannot read a spool without an AMS):
#   sol models/print.sol setspool --printer p1s --material PETG --idx GFG00 --colour "#00AE42" --temp-min 240 --temp-max 270
# Sends ams_filament_setting for the external spool (ams 255, tray 254), then prints the spools
# the printer reports. External spool only; AMS trays report their own RFID spools.
setspool argv = p = Bambu.printer (Bambu.argAfter "--printer" argv);
  material = Bambu.argAfter "--material" argv;
  idx = Bambu.argAfter "--idx" argv;
  colour = Str.upper (Str.replace "#" "" (Bambu.argAfter "--colour" argv));
  tmin = Bambu.toInt (Bambu.argAfter "--temp-min" argv);
  tmax = Bambu.toInt (Bambu.argAfter "--temp-max" argv);
  ok = material != "" and idx != "" and Str.len colour == 6 and tmin > 0 and tmax >= tmin;
  code = if ok then Bambu.accessCode p else error "setspool needs --printer, --material, --idx, --colour #RRGGBB, --temp-min and --temp-max";
  u = Bambu.identity p code;
  cmd = J.JObj [("sequence_id", J.JStr "0"), ("command", J.JStr "ams_filament_setting"), ("ams_id", J.JNum 255), ("tray_id", J.JNum 254),
    ("slot_id", J.JNum 0), ("tray_info_idx", J.JStr idx), ("tray_color", J.JStr "{colour}FF"), ("nozzle_temp_min", J.JNum tmin),
    ("nozzle_temp_max", J.JNum tmax), ("tray_type", J.JStr material)];
  replies = List.filter (fn m -> Bambu.text "command" (Bambu.get "print" m) == "ams_filament_setting")
    (Bambu.exchange p code (J.render (J.JObj [("print", cmd)])) 6 10);
  u2 = print "reply: {Str.join " " (List.map (fn m -> J.render (Bambu.get "print" m)) replies)}";
  spools argv.

# ---------------------------------------------------------------- report, photo, stop
# Full status report as JSON (the pushall reply), for a record of a print's state:
#   sol models/print.sol report --printer x2d --out FILE.json
report argv = p = Bambu.printer (Bambu.argAfter "--printer" argv);
  out = Bambu.argAfter "--out" argv;
  code = if out == "" then error "report needs --printer and --out FILE.json" else Bambu.accessCode p;
  r = Bambu.status p code;
  u = Bambu.putNow out (J.pretty r + Bambu.nl);
  print "state: {J.render (Bambu.summary r)}; full report in {out}".
# One camera frame, with ffmpeg: from the RTSPS stream on port 322 (X1C, X2D), or from the JPEG
# stream on port 6000 (P1S, A1; takes 8 s and keeps the third picture, see Bambu.photo):
#   sol models/print.sol photo --printer x2d --out FILE.jpg
# The access code reaches the shell and ffmpeg on stdin, never a command line or the output. The
# TLS leg runs through a verified OpenSSL 3 client (see Bambu.photo); needs openssl@3, nc and ffmpeg.
photo argv = p = Bambu.printer (Bambu.argAfter "--printer" argv);
  out = Bambu.argAfter "--out" argv;
  code = if out == "" then error "photo needs --printer and --out FILE.jpg" else Bambu.accessCode p;
  msg = Bambu.photo p code out;
  if Bambu.pathExists out then print "photo: {out}" else error "no frame from {p.name}: {msg}".
# Judge one camera frame for print failure ("spaghetti") with the detector on the Mac mini
# (Obico's open failure-detection model behind ~/obico-ml/serve.py there; 2026-12-09):
#   sol models/print.sol detect --printer x2d [--out FILE.jpg]
#   sol models/print.sol detect --photo FILE.jpg
# With --printer the frame is taken as `photo` takes it and kept only when --out names a
# file. The picture is posted to PRINT_DETECT_URL from ~/.config/bambu/dashboard.env (default
# http://100.107.153.43:6740, tailnet only). The reply's verdict is "ok", "suspect" (strongest box
# from 0.25) or "failure" (from 0.50); it reads the picture, nothing else, and changes nothing on
# the printer. Exit code 0 whatever the verdict: this reports, it does not decide.
detect argv =
  given = Bambu.argAfter "--photo" argv;
  name = Bambu.argAfter "--printer" argv;
  out = Bambu.argAfter "--out" argv;
  u0 = if given == "" and name == "" then error "detect needs --printer P or --photo FILE.jpg" else Unit;
  tmp = if given != "" or out != "" then "" else Str.trim (Bambu.out ["mktemp", "-d"]);
  file = if given != "" then given else if out != "" then out else "{tmp}/frame.jpg";
  u1 = if given != "" then (if Bambu.pathExists given then Unit else error "no such picture: {given}") else
    p = Bambu.printer name;
    msg = Bambu.photo p (Bambu.accessCode p) file;
    if Bambu.pathExists file then Unit else error "no frame from {p.name}: {msg}";
  set = Bambu.lookup "PRINT_DETECT_URL" (Bambu.dotenv "{Bambu.envValue "HOME"}/.config/bambu/dashboard.env");
  url = if set == "" then "http://100.107.153.43:6740" else set;
  ProcessResult code reply err = Bambu.runCmd ["curl", "-sS", "-m", "30", "-H", "Content-Type: application/octet-stream", "--data-binary", "@{file}", "{url}/detect"];
  u2 = if tmp == "" then Unit else (v = Bambu.runCmd ["rm", "-rf", tmp]; Unit);
  if code != 0 then error "detector at {url} did not answer: {Str.trim err}" else
  case J.parse reply of
      Err _ -> error "detector at {url} gave no JSON: {Str.trim reply}"
    | Ok r ->
        said = Bambu.text "text" r;
        if said == "" then error "detector refused the picture: {Str.trim reply}" else
        u3 = print "{if name == "" then file else name}: {said}";
        u4 = if given == "" and out != "" then print "photo: {out}" else Unit;
        print "verdict: {J.render (J.JObj [("verdict", Bambu.get "verdict" r), ("score", Bambu.get "score" r), ("detections", Bambu.get "detections" r)])}".
# Stop (cancel) the printer's current job; it cannot be resumed:
#   sol models/print.sol stop --printer x2d --confirm-stop
stop argv = p = Bambu.printer (Bambu.argAfter "--printer" argv);
  code = if List.has "--confirm-stop" argv then Bambu.accessCode p else error "stop cancels the running job and cannot be undone: pass --confirm-stop";
  before = Bambu.status p code;
  u = print "before: {J.render (Bambu.summary before)}";
  cmd = J.JObj [("print", J.JObj [("sequence_id", J.JStr "0"), ("command", J.JStr "stop"), ("param", J.JStr "")])];
  replies = List.filter (fn m -> Bambu.text "command" (Bambu.get "print" m) == "stop") (Bambu.exchange p code (J.render cmd) 6 10);
  u2 = print "reply: {Str.join " " (List.map (fn m -> J.render (Bambu.get "print" m)) replies)}";
  after = Bambu.status p code;
  print "after: {J.render (Bambu.summary after)}".

# Run the cool-down fans at full speed now, for a print that finished without a cool-down:
#   sol models/print.sol cool --printer x2d [--minutes 10]
# One G-code line: fans on, a dwell, fans off, so the printer turns them off by itself. Only on a
# printer that is not printing; it is busy for the length of the dwell.
cool argv = p = Bambu.printer (Bambu.argAfter "--printer" argv);
  given = Bambu.argAfter "--minutes" argv;
  minutes = if given == "" then 10 else unwrap (Try.parseInt given);
  code = Bambu.accessCode p;
  before = Bambu.summary (Bambu.status p code);
  u = print "before: {J.render before}";
  state = Bambu.text "gcode_state" before;
  ok = if p.fans == [] then error "{p.name} has no cool-down fans"
    else if minutes < 1 or minutes > 60 then error "--minutes takes 1 to 60"
    else if List.has state ["FINISH", "IDLE", "FAILED"] then True else error "{p.name} is {state}: cool runs only on a printer that is not printing";
  on = Str.join "" (List.map (fn f -> "M106 {f} S255" + Bambu.nl) p.fans);
  off = Str.join "" (List.map (fn f -> "M106 {f} S0" + Bambu.nl) p.fans);
  line = on + "M400 S{minutes * 60}" + Bambu.nl + off;
  cmd = J.JObj [("print", J.JObj [("sequence_id", J.JStr "0"), ("command", J.JStr "gcode_line"), ("param", J.JStr line)])];
  replies = List.filter (fn m -> Bambu.text "command" (Bambu.get "print" m) == "gcode_line") (Bambu.exchange p code (J.render cmd) 6 10);
  u2 = print "reply: {Str.join " " (List.map (fn m -> J.render (Bambu.get "print" m)) replies)}";
  print "{p.name}: {Str.join " " p.fans} at full speed for {minutes} min".

>! argv = args Unit;
  root = Bambu.repoRoot Unit;
  toSlice = Bambu.argAfter "slice" argv;
  toSend = Bambu.argAfter "send" argv;
  toNote = Bambu.argAfter "outcome" argv;
  if toSlice != "" then sliceJob root (modelDir root toSlice) argv
  else if toNote != "" then outcome root toNote argv
  else if List.has "outcomes" argv then (if List.has "--pull" argv then pullOutcomes root else outcomes root argv)
  else if toSend != "" then sendJob root (modelDir root toSend) argv
  else if List.has "setmass" argv then setmass False root argv
  else if List.has "reload" argv then setmass True root argv
  else if List.has "mass" argv then mass root argv
  else if List.has "setspool" argv then setspool argv
  else if List.has "spools" argv then spools argv
  else if List.has "report" argv then report argv
  else if List.has "detect" argv then detect argv
  else if List.has "photo" argv then photo argv
  else if List.has "stop" argv then stop argv
  else if List.has "cool" argv then cool argv
  else error usage.
