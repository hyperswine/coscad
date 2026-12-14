# Checks on a sliced job that need only its G-code (2026-12-10): docs/2026-12-10-PRINT-CHECKS.md.
#
#   Sanity = use "lib/sanity".
#   Sanity.layerTime "job/slice/plate_1.gcode"     -> JSON: how many layers print faster than the
#                                                    filament's own minimum layer time
#   Sanity.layerLine check                          -> one line for the slice output
#
# Layer time. The slicer slows a short layer down until it takes the filament preset's
# slow_down_layer_time, but never below slow_down_min_speed. A layer that still takes less had too
# little in it to slow: the next layer lands on plastic that has not cooled. Time here is path
# length over feed rate, move by move, with no acceleration: the slicer's own measure when it
# slows a layer, so slowed layers sit at the limit (measured: within about 10 % under it). A layer
# is counted short below `margin` x the limit. Real time is longer (the turbofan: 1.49 x overall).
#
# Geometry. `coscad printcheck` on each mesh a job is sliced from, cut down to what a job record
# needs: the body with the lowest tip index, the largest shallow-start ratio and the flags.
#   Sanity.geometry coscadBin "job/slice/plate_1.gcode" [{path = "job/part.stl", x = 128.0, y = 128.0}]
#                                                  -> JSON array, one entry per mesh; with the G-code ("" for none)
#                                                     the brim and the supports are counted, and each entry carries
#                                                     what could be done about each flag
#   Sanity.geometryLines entries                   -> lines for the slice output
#
# The dashboard (3dprint.cswine.cloud, fprisc examples/printer-dashboard/jobchecks.fpr) shows what
# the checks said about the job last sent to each printer, and takes the owner's answer to how it
# came out. Both travel as files beside the filament ledger on the dashboard host:
#   Sanity.noteSent root "x2d" "models/part/x2d" "part-x2d-...." checks   -> models/printer-checks.json
#   Sanity.pushChecks root                                                -> copies it to the host
#   Sanity.pullOutcomes Unit                                              -> the host's answers, one JSON value a line
J = use "std/jsondoc".
Bambu = use "bambu".

margin = 0.8.

# One line per layer: number, z (mm), seconds, extruding path (mm). Start G-code before the first
# layer and end G-code after the last are left out: the last layer ends at its last "; filament end
# gcode" line (a job with several filaments has one at every change, so only the last one ends it). G2/G3 arcs are measured along the arc.
layerAwk = Str.join Bambu.nl [
  "function flush() \{ if (n > 0) printf \"%d %.3f %.2f %.1f\\n\", n, z, t, path \}",
  "function val(c,   i) \{ for (i = 2; i <= NF; i++) if (substr($i, 1, 1) == c) return substr($i, 2) + 0; return \"\" \}",
  "/^; CHANGE_LAYER/ \{ flush(); n++; t = 0; path = 0; seen = 0; next \}",
  "/^; Z_HEIGHT:/ \{ z = $3 + 0; next \}",
  "/^; filament end gcode/ \{ te = t; pe = path; seen = 1; next \}",
  "/^; MACHINE_END_GCODE_START/ \{ exit \}",
  "END \{ if (seen) \{ t = te; path = pe \} flush() \}",
  "n == 0 \{ if ($1 == \"G1\" || $1 == \"G0\") \{ v = val(\"X\"); if (v != \"\") x = v; v = val(\"Y\"); if (v != \"\") y = v; v = val(\"F\"); if (v != \"\") f = v \} next \}",
  "$1 == \"G4\" \{ v = val(\"S\"); if (v != \"\") t += v; v = val(\"P\"); if (v != \"\") t += v / 1000; next \}",
  "$1 == \"G1\" || $1 == \"G0\" || $1 == \"G2\" || $1 == \"G3\" \{",
  "  nx = x; ny = y; e = 0; dz = 0; ci = 0; cj = 0",
  "  for (i = 2; i <= NF; i++) \{ c = substr($i, 1, 1); w = substr($i, 2) + 0",
  "    if (c == \"X\") nx = w; else if (c == \"Y\") ny = w; else if (c == \"E\") e = w; else if (c == \"F\") f = w",
  "    else if (c == \"Z\") \{ dz = w - zz; zz = w \} else if (c == \"I\") ci = w; else if (c == \"J\") cj = w; else if (c == \";\") break \}",
  "  d = sqrt((nx - x) ^ 2 + (ny - y) ^ 2 + dz ^ 2)",
  "  if (($1 == \"G2\" || $1 == \"G3\") && (ci != 0 || cj != 0)) \{",
  "    r = sqrt(ci * ci + cj * cj); a = atan2(-cj, -ci); b = atan2(ny - y - cj, nx - x - ci)",
  "    s = ($1 == \"G3\") ? b - a : a - b; while (s <= 0) s += 6.283185307179586; d = r * s \}",
  "  if (d == 0) d = (e < 0) ? -e : e",
  "  if (f > 0) t += d * 60 / f",
  "  if (e > 0) path += d",
  "  x = nx; y = ny",
  "\}",
  ""].

parse w = case Try.parseF64 w of Ok x -> x | Err _ -> 0.0.
# [{n, z, seconds, path}]
layers gcode = List.fold (fn acc l -> case Str.words l of
      [n, z, t, path] -> acc + [{n = Bambu.toInt n, z = parse z, seconds = parse t, path = parse path}]
    | _ -> acc) [] (Str.lines (Bambu.out ["awk", layerAwk, gcode])).
# The largest of a per-filament setting ("8" or "4,12") in the G-code's settings block.
setting gcode key = List.fold (fn acc w -> x = parse w; if x > acc then x else acc) 0.0
  (Str.split 44 (Bambu.out ["sh", "-c", "grep -m1 \"^; $1 = \" \"$2\" | sed 's/^[^=]*= //'", "sanity-setting", key, gcode])).

# rows: [{n, z, seconds, path}]; limit: the filament's minimum layer time in seconds.
judge limit rows =
  short = List.filter (fn r -> r.seconds < margin * limit) rows;
  total = List.fold (fn acc r -> acc + r.seconds) 0.0 rows;
  worst = case rows of [] -> {n = 0, z = 0.0, seconds = 0.0, path = 0.0}
    | r :: rest -> List.fold (fn best x -> if x.seconds < best.seconds then x else best) r rest;
  zs = List.map (fn r -> r.z) short;
  lo = List.fold (fn acc z -> if z < acc then z else acc) worst.z zs;
  hi = List.fold (fn acc z -> if z > acc then z else acc) worst.z zs;
  J.JObj ([("limit_s", Bambu.jreal limit), ("counted_short_below_s", Bambu.jreal (Bambu.rounded 100 (margin * limit))),
    ("layers", J.JNum (List.len rows)), ("short_layers", J.JNum (List.len short)),
    ("shortest_s", Bambu.jreal (Bambu.rounded 100 worst.seconds)), ("shortest_layer", J.JNum worst.n), ("shortest_z_mm", Bambu.jreal (Bambu.rounded 1000 worst.z)),
    ("ratio", Bambu.jreal (if limit > 0.0 then Bambu.rounded 100 (worst.seconds / limit) else 0.0)),
    ("moves_hours", Bambu.jreal (Bambu.rounded 100 (total / 3600.0)))] +
    (if List.len short == 0 then [] else [("short_from_z_mm", Bambu.jreal (Bambu.rounded 1000 lo)), ("short_to_z_mm", Bambu.jreal (Bambu.rounded 1000 hi))])).
layerTime gcode = judge (setting gcode "slow_down_layer_time") (layers gcode).
layerLine c = n = Bambu.num "short_layers" c;
  limit = Bambu.show (Bambu.real "limit_s" c);
  if Bambu.num "layers" c < 1 then "layer time: no layers found in the G-code"
  else if Bambu.real "limit_s" c <= 0.0 then "layer time: the G-code names no slow_down_layer_time"
  else if n == 0 then "layer time: ok, every one of {Bambu.num "layers" c} layers takes the filament's {limit} s or is slowed to it (shortest {Bambu.show (Bambu.real "shortest_s" c)} s)"
  else "layer time: {n} of {Bambu.num "layers" c} layers are too short to cool (z {Bambu.show (Bambu.real "short_from_z_mm" c)} to {Bambu.show (Bambu.real "short_to_z_mm" c)} mm; shortest {Bambu.show (Bambu.real "shortest_s" c)} s at z {Bambu.show (Bambu.real "shortest_z_mm" c)} mm against the filament's {limit} s)".

# ---------------------------------------------------------------- geometry
baseName path = List.fold (fn acc piece -> piece) path (Str.split 47 path).
shallowRatio b = c = Bambu.real "contact_mm2" b; if c > 0.0 then Bambu.real "shallow_start_mm2" b / c else 0.0.
sumOf key bodies = List.fold (fn acc b -> v = Bambu.get key b;
  acc + List.fold (fn a band -> x = Bambu.real band v; if x > 0.0 then a + x else a) 0.0 ["0_15_deg", "15_30_deg", "30_45_deg"]) 0.0 bodies.
# Bodies come weakest hold first (with the brim counted when the G-code was read), so the first that stands is the weakest.
condense path report =
  bodies = Bambu.items "bodies" report;
  standing = List.filter (fn b -> Bambu.real "tip_index_mm2" b >= 0.0) bodies;
  shallow = List.fold (fn acc b -> r = shallowRatio b; if r > acc then r else acc) 0.0 standing;
  used = Bambu.get "used" (Bambu.get "gcode" report) == J.JBool True;
  weakest = case standing of [] -> []
    | w :: _ -> brimmed = Bambu.real "tip_index_with_brim_mm2" w;
        [("weakest", J.JObj ([("tip_index_mm2", Bambu.get "tip_index_mm2" w), ("height_mm", Bambu.get "height_mm" w),
          ("contact_mm2", Bambu.get "contact_mm2" w), ("footprint_min_width_mm", Bambu.get "footprint_min_width_mm" w),
          ("hold_index_mm2", if brimmed >= 0.0 then Bambu.jreal brimmed else Bambu.get "tip_index_mm2" w)] +
          (if brimmed >= 0.0 then [("brim_mm2", Bambu.get "brim_mm2" w)] else [])))];
  sliced = if not used then [] else [("overhang_mm2", Bambu.jreal (Bambu.rounded 100 (sumOf "overhang_mm2" bodies))),
    ("overhang_supported_mm2", Bambu.jreal (Bambu.rounded 100 (sumOf "overhang_supported_mm2" bodies)))];
  J.JObj ([("mesh", J.JStr (baseName path)), ("bodies", J.JNum (List.len bodies)), ("off_bed", J.JNum (List.len bodies - List.len standing))] + weakest +
    [("shallow_start_ratio", Bambu.jreal (Bambu.rounded 100 shallow)), ("gcode_used", J.JBool used)] + sliced +
    [("flags", Bambu.get "flags" report),
     ("suggestions", J.JArr (List.map (fn g -> J.JStr "body {Bambu.num "body" g}: {Bambu.text "do" g}") (Bambu.items "suggestions" report)))]).
# placed: [{path, x, y}], each mesh with where its origin is on the plate; gcode "" when there is none to read.
geometry bin gcode placed = J.JArr (List.map (fn m -> condense m.path (unwrap (J.parse (Bambu.out ([bin, "analyze", "printcheck", m.path] +
  (if gcode == "" then [] else ["--gcode", gcode, "--at", Bambu.show m.x, Bambu.show m.y])))))) placed).
texts key e = List.map (fn f -> case J.text f of Ok t -> t | Err _ -> "") (Bambu.items key e).
geometryLine e = w = Bambu.get "weakest" e;
  n = Bambu.num "bodies" e;
  brim = if Bambu.has "brim_mm2" w then "; {Bambu.show (Bambu.real "hold_index_mm2" w)} with its {Bambu.show (Bambu.real "brim_mm2" w)} mm2 brim" else "";
  over = if Bambu.real "overhang_mm2" e > 0.0 then ["geometry: {Bambu.text "mesh" e}: {Bambu.show (Bambu.real "overhang_mm2" e)} mm2 of overhang flatter than 45 degrees, {Bambu.show (Bambu.real "overhang_supported_mm2" e)} mm2 of it with support under it"] else [];
  head = if w == J.JNull then "geometry: {Bambu.text "mesh" e}: nothing stands on the bed"
    else "geometry: {Bambu.text "mesh" e}: {if n == 1 then "it" else "the weakest of {n} bodies"} is {Bambu.show (Bambu.real "height_mm" w)} mm tall on {Bambu.show (Bambu.real "contact_mm2" w)} mm2, {Bambu.show (Bambu.real "footprint_min_width_mm" w)} mm wide (tip index {Bambu.show (Bambu.real "tip_index_mm2" w)} mm2{brim})";
  Str.join Bambu.nl ([head] + over + List.map (fn f -> "geometry: flag: {f}") (texts "flags" e) + List.map (fn f -> "geometry: could: {f}") (texts "suggestions" e)).
geometryLines entries = Str.join Bambu.nl (List.map geometryLine (case J.items entries of Ok xs -> xs | Err _ -> [])).
# The lowest tip index and the largest shallow-start ratio over a job's meshes, as text.
geometryBrief entries = es = case J.items entries of Ok xs -> xs | Err _ -> [];
  tips = List.filter (fn t -> t >= 0.0) (List.map (fn e -> w = Bambu.get "weakest" e; if Bambu.has "hold_index_mm2" w then Bambu.real "hold_index_mm2" w else Bambu.real "tip_index_mm2" w) es);
  shallow = List.fold (fn acc e -> r = Bambu.real "shallow_start_ratio" e; if r > acc then r else acc) 0.0 es;
  nflags = List.fold (fn acc e -> acc + List.len (Bambu.items "flags" e)) 0 es;
  if List.len es == 0 then "-" else
  "tip index {case tips of [] -> "-" | t :: rest -> Bambu.show (List.fold (fn acc x -> if x < acc then x else acc) t rest)}, shallow start {Bambu.show shallow}, {nflags} flags".

# ---------------------------------------------------------------- dashboard
checksPath root = "{root}/models/printer-checks.json".
# What the dashboard shows for a job: the weakest body, the flags with what could be done, and the
# layer-time line. `checks` is job.json's "checks".
sentLines checks =
  geo = List.concat (List.map (fn e -> Str.split 10 (geometryLine e)) (case J.items (Bambu.get "geometry" checks) of Ok xs -> xs | Err _ -> []));
  short = List.map (fn l -> if Str.indexOf "geometry: " l == 0 then Str.slice l 10 (Str.len l) else l) geo;
  layer = if Bambu.get "layer_time" checks == J.JNull then [] else [layerLine (Bambu.get "layer_time" checks)];
  List.take 12 (List.filter (fn l -> l != "") (short + layer)).
noteSent root printer ref job checks =
  path = checksPath root;
  old = if Bambu.pathExists path then unwrap (J.parse (Bambu.readText path)) else J.JNull;
  others = List.filter (fn p -> Bambu.text "id" p != printer) (Bambu.items "printers" old);
  entry = J.JObj [("id", J.JStr printer), ("ref", J.JStr ref), ("job", J.JStr job), ("sent", J.JStr (Bambu.now Unit)),
    ("lines", J.JArr (List.map (fn l -> J.JStr l) (sentLines checks)))];
  Bambu.putNow path (J.pretty (J.JObj [("schema", J.JNum 1), ("updated", J.JStr (Bambu.now Unit)), ("printers", J.JArr (others + [entry]))]) + Bambu.nl).
# The dashboard host keeps its files beside the filament ledger: STORE.filament.json, STORE.checks.json
# and STORE.outcomes.jsonl. Returns (host, path) or ("", why).
beside suffix =
  remote = Bambu.lookup "FILAMENT_LEDGER_REMOTE" (Bambu.dotenv "{Bambu.envValue "HOME"}/.config/bambu/dashboard.env");
  at = Str.find 58 remote;
  cut = Str.indexOf ".filament.json" remote;
  if remote == "" then ("", "no FILAMENT_LEDGER_REMOTE in ~/.config/bambu/dashboard.env")
  else if at < 1 or cut < at then ("", "FILAMENT_LEDGER_REMOTE must be user@host:/path/STORE.filament.json")
  else (Str.slice remote 0 at, Str.slice remote (at + 1) cut + suffix).
# Copy the checks file to the dashboard host. Never fails the caller: the print is already running.
pushChecks root = (host, path) = beside ".checks.json";
  if not (Bambu.pathExists (checksPath root)) then "dashboard: no checks to copy yet"
  else if host == "" then "dashboard: checks not copied ({path})"
  else
    ProcessResult code _ err = Bambu.runCmd ["sh", "-c", "ssh -o BatchMode=yes -o ConnectTimeout=10 \"$1\" \"cat > '$2.tmp' && mv '$2.tmp' '$2'\" < \"$3\"", "checks-push", host, path, checksPath root];
    if code == 0 then "dashboard: checks copied to {host}" else "dashboard: checks NOT copied (ssh {code}: {Str.trim err})".
# The answers given on the dashboard, oldest first; Err with why when the host cannot be read.
pullOutcomes unused = (host, path) = beside ".outcomes.jsonl";
  if host == "" then Err path else
    ProcessResult code text err = Bambu.runCmd ["sh", "-c", "ssh -o BatchMode=yes -o ConnectTimeout=10 \"$1\" \"if [ -f '$2' ]; then cat '$2'; fi\"", "outcomes-pull", host, path];
    if code != 0 then Err "ssh {code}: {Str.trim err}" else
    Ok (List.fold (fn acc line -> case J.parse line of Ok v -> acc + [v] | Err _ -> acc) [] (List.filter (fn l -> Str.trim l != "") (Str.split 10 text))).
