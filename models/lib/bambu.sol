# Bambu Lab printers on the LAN, from Sol (2026-11-28). Replaces the per-job dispatch.py
# scripts, bambu_cooldown.py and the AGVN boat's build.py / dispatch_x2d.py.
#
#   Bambu = use "../../lib/bambu".        (relative to the importing script)
#
# models/print.sol is the driver for a model with a print.json; a model needs no script of its own.
#
# Colour by tags. A model's parts.json says which filament (material + colour) each part
# prints in. `slice` turns that into a Bambu Studio assemble list: every part at the same plate
# position, one filament each, merged into one object, so no hand-made template project is
# needed. `plan` matches every filament to a loaded spool in the printer's live report (same
# material, nearest colour, the preset's tray_info_idx preferred), and from the spool works out
# the nozzle (X2D) and the ams_mapping. `dispatch` refuses to start when the sliced package's
# filament-to-nozzle map no longer matches the spools.
#
# Dispatch: printer idle and fault-free, spools match, FTPS upload read back by SHA-256, one
# project_file, then status until the first layer. print-run.json is written before the upload
# and after every step; if it exists the job is never sent again.
#
# A stale alert (2026-12-06): an HMS entry the printer keeps reporting after the owner has looked
# at the printer and found nothing wrong blocks every send. `dispatchAccepting` takes the codes the
# owner chose to send past ("ATTR:CODE", the printer's decimal numbers). An entry is accepted only
# with exactly that attr and code and only when it was raised at least a day ago (ts_unix against
# the clock 24 h back, so a few hours of time-zone doubt do not matter). Only those occurrences
# are accepted: any other alert, or the same code raised again, still refuses the send and still
# marks the watch "attention". print-run.json records what was accepted.
#
# Address and serial (this repo is public): BAMBU_HOST and BAMBU_SERIAL in
# ~/.config/bambu/<printer>.env, or BAMBU_HOST_<PRINTER> and BAMBU_SERIAL_<PRINTER>.
# Secrets: the access code comes from BAMBU_ACCESS_CODE_<PRINTER>, the printer's keys in
# coscad/.env, BAMBU_ACCESS_CODE in ~/.config/bambu/<printer>.env (mode 600), or BAMBU_ACCESS_CODE. It is never printed, written or put on a command line:
# mosquitto reads its options from a bash process substitution fed on stdin, curl reads its
# `user` line from stdin (-K -). curl checks the printer certificate against bbl-ca.pem with the
# serial number as the host name (--connect-to); that is the identity check before MQTT is used.
J = use "std/jsondoc".
N = use "num".
P = use "sol/lib/proc".
D = use "sol/lib/digest".
T = use "tools".

# ---------------------------------------------------------------- printers
# The address and serial of each printer are not here: see `host` and `serial`.
# physical: slicer extruder k (1-based) runs on physical extruder physical ! k.
printer name = case name of
    "x2d" -> {name = "x2d", hostKey = "IP_ADDR",
              codeKeys = ["X2D_ACCESS_CODE", "ACCESS_CODE"], url = "ftp:///", md5 = True, ams2 = True,
              external = 255, externalOnly = [255], physical = [1, 0], fans = ["P2", "P10", "P3"], camera = "rtsps"}
  | "x1c" -> {name = "x1c", hostKey = "",
              codeKeys = ["X1C_ACCESS_CODE"], url = "file:///sdcard/", md5 = True, ams2 = False,
              external = 254, externalOnly = [], physical = [0], fans = ["P2", "P3"], camera = "rtsps"}
  | "p1s" -> {name = "p1s", hostKey = "",
              codeKeys = ["P1S_ACCESS_CODE"], url = "file:///sdcard/", md5 = False, ams2 = False,
              external = 254, externalOnly = [254], physical = [0], fans = ["P2", "P3"], camera = "jpeg"}
  | "a1" -> {name = "a1", hostKey = "",
              codeKeys = ["A1_ACCESS_CODE"], url = "file:///sdcard/", md5 = True, ams2 = False,
              external = 254, externalOnly = [254], physical = [0], fans = [], camera = "jpeg"}
  | _ -> error "unknown printer '{name}' (x2d, x1c, p1s, a1)".

# ---------------------------------------------------------------- small helpers
nl = Str.fromCode 10.
runCmd argv = unwrap (Proc.query (P.spec argv)).
out argv = Str.trim (unwrap (P.output (Proc.query (P.spec argv)))).
ok argv = ProcessResult code _ _ = runCmd argv; code == 0.
repoRoot unused = out ["git", "rev-parse", "--show-toplevel"].
now unused = out ["date", "+%Y-%m-%dT%H:%M:%S%z"].
stamp unused = out ["date", "+%Y%m%d-%H%M%S"].
pause seconds = runCmd ["sleep", str seconds].
pathExists path = ok ["test", "-e", path].
# Written by an external process, so the file lands now, not at the end of the transaction.
putNow path text = ProcessResult code _ err = unwrap (Proc.query (P.withStdin text (P.spec
    ["sh", "-c", "cat > \"$1.tmp\" && mv \"$1.tmp\" \"$1\"", "bambu-put", path])));
  if code == 0 then Unit else error "cannot write {path}: {err}".
readText path = unwrap (P.output (Proc.query (P.spec ["cat", path]))).
envValue key = case unwrap (Env.get key) of EnvText v -> v | EnvMissing -> "".
unquote s = if Str.len s >= 2 and (Str.startsWith "\"" s and Str.endsWith "\"" s or Str.startsWith "'" s and Str.endsWith "'" s)
  then Str.slice s 1 (Str.len s - 1) else s.
dotenv path = case Try.readPath path of
    Ok text -> List.map (fn line -> i = Str.find 61 line;
        (Str.trim (Str.slice line 0 i), unquote (Str.trim (Str.slice line (i + 1) (Str.len line)))))
      (List.filter (fn line -> Str.contains "=" line and not (Str.startsWith "#" (Str.trim line))) (Str.lines text))
  | Err _ -> [].
lookup key pairs = List.fold (fn acc kv -> (k, v) = kv; if k == key then v else acc) "" pairs.
firstNonEmpty xs = List.fold (fn acc x -> if acc == "" then x else acc) "" xs.
has key j = case J.get key j of Ok _ -> True | Err _ -> False.
get key j = case J.get key j of Ok v -> v | Err _ -> J.JNull.
text key j = case J.get key j |>? J.text of Ok t -> t | Err _ -> "".
num key j = case J.get key j |>? J.num of Ok n -> n | Err _ -> 0 - 1.
# JSON keeps whole numbers as JNum and the rest as JReal text; these read and write either as a float.
realOf : J.Json -> Result F64 String .
realOf j = T.realOf j.
real : String -> J.Json -> F64 .
real key j = case J.get key j |>? realOf of Ok x -> x | Err _ -> 0.0 - 1.0.
jreal : F64 -> J.Json .
jreal x = n = Num.floor x; if F64.ofInt n == x then J.JNum n else J.JReal (N.repr x).
# A float for a message: whole numbers without a point, the rest in full (F64.str cuts digits).
show : F64 -> String .
show x = n = Num.floor x; if F64.ofInt n == x then str n else N.repr x.
# x rounded to `per` parts of one (10: one decimal, 100: two).
rounded : Int -> F64 -> F64 .
rounded per x = F64.ofInt (Num.round (F64.ofInt per * x)) / F64.ofInt per.
items key j = case J.get key j |>? J.items of Ok xs -> xs | Err _ -> [].
toInt s = if s == "" then 0 - 1 else case Try.parseInt s of Ok n -> n | Err _ -> 0 - 1.
# 1-based position of x in xs (0 when absent); `!` itself is 0-based.
listIndex x xs = List.fold (fn acc i -> if acc < 1 and xs ! i == x then i + 1 else acc) 0 (List.range 0 (List.len xs - 1)).

ownEnv p = dotenv "{envValue "HOME"}/.config/bambu/{p.name}.env".
host p = env = dotenv "{repoRoot Unit}/.env";
  found = firstNonEmpty [envValue "BAMBU_HOST_{Str.upper p.name}", if p.hostKey == "" then "" else lookup p.hostKey env, lookup "BAMBU_HOST" (ownEnv p)];
  if found == "" then error "no address for {p.name}: set BAMBU_HOST in ~/.config/bambu/{p.name}.env or BAMBU_HOST_{Str.upper p.name}" else found.
serial p = found = firstNonEmpty [envValue "BAMBU_SERIAL_{Str.upper p.name}", lookup "BAMBU_SERIAL" (ownEnv p)];
  if found == "" then error "no serial for {p.name}: set BAMBU_SERIAL in ~/.config/bambu/{p.name}.env or BAMBU_SERIAL_{Str.upper p.name}" else found.
caFile unused = "{repoRoot Unit}/models/lib/bbl-ca.pem".
accessCode p =
  env = dotenv "{repoRoot Unit}/.env";
  own = ownEnv p;
  code = firstNonEmpty ([envValue "BAMBU_ACCESS_CODE_{Str.upper p.name}"] + List.map (fn k -> lookup k env) p.codeKeys +
    [lookup "BAMBU_ACCESS_CODE" own, envValue "BAMBU_ACCESS_CODE"]);
  if code == "" then error "no access code for {p.name}: set BAMBU_ACCESS_CODE_{Str.upper p.name}, {Str.join "/" p.codeKeys} in coscad/.env, or BAMBU_ACCESS_CODE in ~/.config/bambu/{p.name}.env" else code.

# ---------------------------------------------------------------- MQTT
mqttOptions p code = Str.join nl ["-h {host p}", "-p 8883", "-u bblp", "-P {code}", "--cafile {caFile Unit}", "--insecure", ""].
# $1 serial, $2 message, $3 messages to collect, $4 seconds; options arrive on stdin. jq re-prints
# each payload compact on one line (the X2D pretty-prints its JSON across lines, and process
# captures stop at 1 MiB, which 60 hex-encoded X2D reports overflowed on 2026-11-28).
mqttScript = "o=$(cat; echo .); o=$\{o%.\}; mosquitto_sub -o <(printf '%s' \"$o\") -t \"device/$1/report\" -F %p -C \"$3\" -W \"$4\" | jq -c . & s=$!; sleep 1; mosquitto_pub -o <(printf '%s' \"$o\") -t \"device/$1/request\" -m \"$2\"; wait $s; exit 0".
exchange p code message count seconds =
  argv = ["bash", "-c", mqttScript, "bambu-mqtt", serial p, message, str count, str seconds];
  ProcessResult status stdout err = unwrap (Proc.query (P.withStdin (mqttOptions p code) (P.spec argv)));
  List.fold (fn acc line -> case J.parse line of Ok j -> acc + [j] | Err _ -> acc) [] (Str.lines stdout).
pushall = "\{\"pushing\":\{\"sequence_id\":\"0\",\"command\":\"pushall\",\"version\":1,\"push_target\":1\}\}".
# The full report (the pushall reply carries the AMS block).
status p code =
  fulls = List.filter (fn m -> has "ams" (get "print" m) and has "gcode_state" (get "print" m)) (exchange p code pushall 8 20);
  case fulls of m :: _ -> get "print" m | [] -> error "no full status report from {p.name}".
summary report = J.JObj (List.map (fn k -> (k, get k report))
  ["gcode_state", "mc_percent", "layer_num", "total_layer_num", "mc_remaining_time", "subtask_name", "print_error", "fail_reason", "stg_cur", "hms"]).

# ---------------------------------------------------------------- camera (ffmpeg)
# One frame from the RTSPS stream on port 322 into `out`.
#
# The camera's leaf certificate names the printer serial only in its common name (no subject
# alternative name). OpenSSL 4, which Homebrew's ffmpeg links, no longer matches a host name
# against the common name, so ffmpeg's own `verifyhost <serial>` always fails (exit 251,
# "certificate verify failed"). OpenSSL 3 still does. So the TLS leg runs in an OpenSSL 3
# `s_client` that checks the chain against lib/bbl-camera-ca.pem (the BBL roots plus the device
# intermediate BBL Device CA N6-V2; the camera port sends only its leaf) and the serial, and
# refuses the connection otherwise. ffmpeg speaks plain RTSP to that relay on 127.0.0.1 through
# nc and a fifo. The camera answers an `rtsp://` request URL with 301 to `rtsps://`, so sed
# rewrites the URL at the start of each request line; the digest header keeps ffmpeg's URL, so
# the digest still matches.
#
# The access code reaches the shell on stdin and ffmpeg in an ffconcat script on stdin (printf is
# a shell builtin), so it is on no command line; ffmpeg runs with -loglevel quiet so it cannot
# echo the URL. Set BAMBU_OPENSSL to use another OpenSSL 3 binary. macOS (BSD nc, sed -l).
opensslForCamera unused = case unwrap (Env.get "BAMBU_OPENSSL") of
    EnvText path -> path
  | EnvMissing -> "/opt/homebrew/opt/openssl@3/bin/openssl".
cameraScript = Str.join nl [
  "IFS= read -r code",
  "d=$(mktemp -d) || exit 90",
  "trap 'pkill -P $$ 2>/dev/null; rm -rf \"$d\"' EXIT",
  "mkfifo \"$d/f\" || exit 91",
  "port=$((20000 + $$ % 20000))",
  "nc -l 127.0.0.1 $port < \"$d/f\" | LC_ALL=C sed -l -E \"s|^([A-Z_]+) rtsp://127[.]0[.]0[.]1:$port/|\\1 rtsps://$1:322/|\" | \"$5\" s_client -quiet -connect \"$1:322\" -CAfile \"$3\" -verify_hostname \"$2\" -verify_return_error > \"$d/f\" 2> \"$d/tls\" &",
  "sleep 0.5",
  "printf 'ffconcat version 1.0\\nfile %s\\noption rtsp_transport tcp\\n' \"'rtsp://bblp:$code@127.0.0.1:$port/streaming/live/1'\" | ffmpeg -hide_banner -loglevel quiet -nostats -y -protocol_whitelist pipe,file,rtsp,rtsps,tcp,rtp,udp -f concat -safe 0 -i pipe:0 -map 0:v:0 -frames:v 1 -q:v 2 \"$4\"",
  "rc=$?",
  "if [ $rc -ne 0 ]; then grep -m1 -E 'verify error|errno|refused|unable' \"$d/tls\" >&2; fi",
  "exit $rc", ""].
# The P1 and A1 series have no RTSPS stream: port 322 is closed. They serve JPEGs over TLS on
# port 6000 (2026-12-12): the client sends 80 bytes (the 32-bit words 0x40, 0x3000, 0, 0, little
# endian, then the user "bblp" and the access code, each padded with zeros to 32 bytes), and the
# printer answers with a 16-byte header before each JPEG, about one every 1.5 s. The same OpenSSL 3
# `s_client` checks the chain and the serial. `s_client -quiet` does not stop when its input ends,
# so the script ends it after 8 s. ffmpeg, reading the kept stream as motion JPEG (it finds the
# pictures by their markers, so the headers are skipped), keeps the third picture: the owner has
# seen the P1S hand out one or two old pictures first. Not tried on the A1.
jpegCameraScript = Str.join nl [
  "IFS= read -r code",
  "d=$(mktemp -d) || exit 90",
  "trap 'pkill -P $$ 2>/dev/null; rm -rf \"$d\"' EXIT",
  "if [ $\{#code\} -gt 32 ]; then echo 'access code longer than 32 bytes' >&2; exit 92; fi",
  "\{ printf '\\100\\000\\000\\000\\000\\060\\000\\000\\000\\000\\000\\000\\000\\000\\000\\000bblp'; head -c 28 /dev/zero; printf '%s' \"$code\"; head -c $((32 - $\{#code\})) /dev/zero; exec sleep 30; \} | \"$5\" s_client -quiet -connect \"$1:6000\" -CAfile \"$3\" -verify_hostname \"$2\" -verify_return_error > \"$d/stream\" 2> \"$d/tls\" &",
  "tls=$!",
  "sleep 8",
  "kill $tls 2>/dev/null; pkill -P $$ 2>/dev/null",
  "if [ ! -s \"$d/stream\" ]; then grep -m1 -E 'verify error|errno|refused|unable' \"$d/tls\" >&2; exit 93; fi",
  "ffmpeg -hide_banner -loglevel quiet -nostats -y -f mjpeg -i \"$d/stream\" -vf 'select=gte(n\\,2)' -frames:v 1 -q:v 2 \"$4\"",
  "exit $?", ""].
photo p code out =
  ssl = opensslForCamera Unit;
  u = if not (pathExists ssl) then error "photo needs OpenSSL 3 at {ssl} (brew install openssl@3, or set BAMBU_OPENSSL)" else Unit;
  script = if p.camera == "jpeg" then jpegCameraScript else cameraScript;
  argv = ["sh", "-c", script, "camera", host p, serial p, "{repoRoot Unit}/models/lib/bbl-camera-ca.pem", out, ssl];
  ProcessResult c stdout err = unwrap (Proc.query (P.withStdin (code + nl) (P.spec argv)));
  why = Str.trim err;
  if c == 0 then "" else if why == "" then "ffmpeg exited {c}" else "ffmpeg exited {c}: {why}".

# ---------------------------------------------------------------- FTPS (curl)
curlArgs p = ["curl", "-sS", "-K", "-", "--ssl-reqd", "--cacert", caFile Unit, "--connect-to", "{serial p}:990:{host p}:990", "--max-time", "600"].
curlUser code = "user = \"bblp:{code}\"" + nl.
curl p code extra = unwrap (Proc.query (P.withStdin (curlUser code) (P.spec (curlArgs p + extra)))).
# The listing only works when the certificate chains to the BBL CA and names this serial.
identity p code = ProcessResult c _ err = curl p code ["--list-only", "ftps://{serial p}:990/"];
  if c == 0 then Unit else error "{p.name} at {host p} did not prove it is {serial p}: {err}".
remoteSha p code remote =
  ProcessResult c stdout err = unwrap (Proc.query (P.withStdin (curlUser code) (P.spec
    (["bash", "-c", "\"$@\" -o - | shasum -a 256", "bambu-get"] + curlArgs p + ["ftps://{serial p}:990/{remote}"]))));
  case Str.words stdout of h :: _ -> h | [] -> "".

# ---------------------------------------------------------------- spools and colours
hexDigit c = if c >= 48 and c <= 57 then c - 48 else if c >= 97 and c <= 102 then c - 87 else if c >= 65 and c <= 70 then c - 55 else 0.
byteAt s i = 16 * hexDigit (Str.at s i) + hexDigit (Str.at s (i + 1)).
rgb s = t = if Str.startsWith "#" s then Str.slice s 1 (Str.len s) else s;
  if Str.len t < 6 then error "colour '{s}' is not RRGGBB" else (byteAt t 0, byteAt t 2, byteAt t 4).
distance2 a b = (r1, g1, b1) = rgb a; (r2, g2, b2) = rgb b;
  (r1 - r2) * (r1 - r2) + (g1 - g2) * (g1 - g2) + (b1 - b2) * (b1 - b2).
colourLimit = 6400.

# Every loaded feed: AMS trays, the X2D virtual slots, the older printers' vt_tray.
feeds report =
  units = items "ams" (get "ams" report);
  trays = List.fold (fn acc u -> unit = toInt (text "id" u);
      acc + List.map (fn t -> {unit = unit, slot = toInt (text "id" t), external = False, material = text "tray_type" t,
                               colour = text "tray_color" t, idx = text "tray_info_idx" t}) (items "tray" u)) [] units;
  virtual = List.map (fn v -> {unit = toInt (text "id" v), slot = 0, external = True, material = text "tray_type" v,
                               colour = text "tray_color" v, idx = text "tray_info_idx" v}) (items "vir_slot" report);
  vt = if has "vt_tray" report then [vtFeed (get "vt_tray" report)] else [];
  List.filter (fn f -> f.material != "") (trays + (if virtual == [] then vt else virtual)).
vtFeed v = {unit = 254, slot = 0, external = True, material = text "tray_type" v, colour = text "tray_color" v, idx = text "tray_info_idx" v}.
feedName f = if f.external then "external spool ({f.unit})" else "AMS {f.unit} slot {f.slot + 1}".
describe f = "{feedName f}: {f.material} {f.colour} {f.idx}".
same a b = a.unit == b.unit and a.slot == b.slot.

# Which slicer extruder (1-based) a feed sits on: the nozzle whose `snow` names it, else the
# printer's usual path (X2D: AMS on physical 1, external on physical 0).
nozzleOf p report f =
  code = f.unit * 256 + f.slot;
  info = items "info" (get "extruder" (get "device" report));
  loaded = List.fold (fn acc e -> if num "snow" e == code then num "id" e else acc) (0 - 1) info;
  phys = if loaded >= 0 then loaded else if List.len p.physical == 1 then 0 else if f.external then 0 else 1;
  k = listIndex phys p.physical;
  if k < 1 then error "{p.name}: no slicer extruder for physical nozzle {phys}" else k.

# filament: {key, material, colour ("" = any), idx ("" = any)}
choose avail used f =
  fits = List.filter (fn x -> Str.upper x.material == Str.upper f.material and not (List.any (same x) used)
                              and (f.colour == "" or distance2 x.colour f.colour <= colourLimit)) avail;
  score x = (if f.colour == "" then 0 else distance2 x.colour f.colour) - (if f.idx != "" and x.idx == f.idx then 100000 else 0);
  case fits of
    [] -> error "no loaded spool matches {f.key} ({f.material} {f.colour}); loaded: {Str.join "; " (List.map describe avail)}"
  | x :: rest -> List.fold (fn best y -> if score y < score best then y else best) x rest.
plan p report filaments =
  avail = feeds report;
  picks = List.fold (fn acc f -> acc + [choose avail acc f]) [] filaments;
  rows = List.map (fn pair -> (f, x) = pair;
      {key = f.key, feed = x, nozzle = nozzleOf p report x,
       mapping = if x.external then p.external else x.unit * 4 + x.slot}) (List.zip filaments picks);
  anyAms = List.any (fn r -> not r.feed.external) rows;
  {rows = rows, useAms = p.ams2 or anyAms,
   mapping = if p.ams2 or anyAms then List.map (fn r -> r.mapping) rows else p.externalOnly,
   filamentMap = Str.join " " (List.map (fn r -> str r.nozzle) rows)}.
planJson p pl = J.JObj [("filament_map", J.JStr pl.filamentMap), ("use_ams", J.JBool pl.useAms), ("ams_mapping", J.nums pl.mapping),
  ("spools", J.JArr (List.map (fn r -> J.JObj [("filament", J.JStr r.key), ("feed", J.JStr (describe r.feed)), ("nozzle", J.JNum r.nozzle)]) pl.rows))].
amsMapping2 pl = J.JArr (List.map (fn r -> J.JObj [("ams_id", J.JNum r.feed.unit), ("slot_id", J.JNum r.feed.slot)]) pl.rows).

# ---------------------------------------------------------------- tags (parts.json)
# {"filaments": [{"key", "material", "colour", "idx", "preset"}], "parts": [{"name", "filament"}],
#  "supports": key, "center": [x, y]}
# Presets are relative to the folder holding parts.json (tags carry it as "dir").
filamentsOf tags = List.map (fn f -> {key = text "key" f, material = text "material" f, colour = text "colour" f, idx = text "idx" f,
  preset = within (text "dir" tags) (text "preset" f)}) (items "filaments" tags).
within dir q = if Str.startsWith "/" q then q else "{dir}/{q}".
readTags dir = J.set "dir" (J.JStr dir) (unwrap (J.parse (readText "{dir}/parts.json"))).
partsOf tags = List.map (fn q -> {name = text "name" q, filament = text "filament" q}) (items "parts" tags).
filamentIndex tags key = k = listIndex key (List.map (fn f -> f.key) (filamentsOf tags));
  if k < 1 then error "unknown filament '{key}' in parts.json" else k.

# ---------------------------------------------------------------- cool-down
# Where the fan run goes in a machine's end G-code, after the hotend is off: before the air
# purification on the X1C and X2D; on the P1S (which has none) before the bed is lowered.
anchors = [";=====printer finish air purification=========", "M400 ; wait all motion done" + nl + "M17 S"].
anchorIn end = List.fold (fn acc a -> if acc >= 0 then acc else Str.indexOf a end) (0 - 1) anchors.
cooldownBlock p minutes = on = Str.join "" (List.map (fn f -> "M106 {f} S255" + nl) p.fans);
  off = Str.join "" (List.map (fn f -> "M106 {f} S0" + nl) p.fans);
  ";===== coscad rapid cool-down: {Str.join " " p.fans} at full speed for {minutes} min =====" + nl + on +
  "M400 S{minutes * 60}" + nl + off + ";===== coscad rapid cool-down end =====" + nl + nl.
# A copy of the machine preset whose end G-code runs the fans after the hotends are off.
withCooldown p machine minutes = if minutes <= 0 then machine else
  end = text "machine_end_gcode" machine;
  i = anchorIn end;
  if p.fans == [] then error "{p.name} has no cool-down fans"
  else if i < 0 then error "machine end G-code has none of the known places to anchor the cool-down"
  else J.set "machine_end_gcode" (J.JStr (Str.slice end 0 i + cooldownBlock p minutes + Str.slice end i (Str.len end))) machine.

# ---------------------------------------------------------------- slicing
slicer = "/Applications/BambuStudio.app/Contents/MacOS/BambuStudio".
# One plate of slicer objects. Each object is {path, filament (1-based), x, y, index}: the STL is
# placed with its own coordinates moved by (x, y), and objects that share an index are one assembled
# object (the parts of a multi-material model, kept registered); distinct indices are separate objects.
# Bambu Studio takes the manual nozzle map from plate_params "filament_map" (comma separated).
assembleListOf name filamentMap objects =
  entries = List.map (fn o -> J.JObj [("path", J.JStr o.path), ("count", J.JNum 1), ("subtype", J.JStr "normal_part"),
      ("filaments", J.nums [o.filament]), ("assemble_index", J.nums [o.index]),
      ("pos_x", J.JArr [jreal o.x]), ("pos_y", J.JArr [jreal o.y]), ("pos_z", J.nums [0])]) objects;
  params = J.JObj (if filamentMap == "" then [] else [("filament_map_mode", J.JStr "Manual"), ("filament_maps", J.JStr filamentMap),
      ("filament_map", J.JStr (Str.replace " " "," filamentMap))]);
  J.JObj [("plates", J.JArr [J.JObj [("plate_name", J.JStr name), ("need_arrange", J.JBool False), ("plate_params", params), ("objects", J.JArr entries)]])].
# job: {dir, tags, stls (part name -> STL), machine, process, center (x, y), filamentMap, name}
# Every part of parts.json is one piece of a single assembled object at the plate position center.
assembleList job = (cx, cy) = job.center;
  assembleListOf job.name job.filamentMap (List.map (fn q -> {path = lookup q.name job.stls, filament = filamentIndex job.tags q.filament,
    x = cx, y = cy, index = 1}) (partsOf job.tags)).
slice job = sliceList {dir = job.dir, tags = job.tags, machine = job.machine, process = job.process, name = job.name} (assembleList job).
# Slice one assemble list. job: {dir, tags (for the filament presets), machine, process, name}.
sliceList job list =
  sliceDir = "{job.dir}/slice";
  _ = runCmd ["mkdir", "-p", sliceDir];
  listPath = "{job.dir}/assemble-list.json";
  _ = putNow listPath (J.pretty list + nl);
  presets = Str.join ";" (List.map (fn f -> f.preset) (filamentsOf job.tags));
  ProcessResult code _ err = runCmd ["sh", "-c", "log=$1; shift; exec \"$@\" >\"$log\" 2>&1", "bambu-slice", "{sliceDir}/slicer.log",
      slicer, "--debug", "2", "--load-settings", "{job.machine};{job.process}", "--load-filaments", presets,
      "--load-assemble-list", listPath, "--arrange", "0", "--orient", "0", "--slice", "1",
      "--export-3mf", "{job.name}.gcode.3mf", "--outputdir", sliceDir];
  result = unwrap (J.parse (readText "{sliceDir}/result.json"));
  if code != 0 then error "Bambu Studio exited {code} ({text "error_string" result}); see {sliceDir}/slicer.log" else
  plate = case items "sliced_plates" result of x :: _ -> x | [] -> error "no sliced plate";
  gcode = "{sliceDir}/plate_1.gcode";
  count pattern = toInt (out ["sh", "-c", "grep -c -E \"$1\" \"$2\" || true", "bambu-count", pattern, gcode]);
  setting key = out ["sh", "-c", "grep -m1 \"^; $1 = \" \"$2\" | sed 's/^[^=]*= //'", "bambu-setting", key, gcode];
  J.JObj [("package", J.JStr "{sliceDir}/{job.name}.gcode.3mf"), ("hours", jreal (rounded 100 (real "total_predication" plate / 3600.0))),
    ("grams", J.JArr (List.map (fn f -> jreal (rounded 10 (case J.get "total_used_g" f |>? realOf of Ok g -> g | Err _ -> 0.0))) (items "filaments" plate))),
    ("warning", get "warning_message" plate), ("filament_map", J.JStr (setting "filament_map")),
    ("tool_changes", J.JNum (count "^T[0-9]( |$)")), ("support_paths", J.JNum (count "^; FEATURE: .*[Ss]upport")),
    ("prime_tower_paths", J.JNum (count "^; FEATURE: Prime tower")), ("cooldown", J.JBool (count "coscad rapid cool-down" > 0))].

# ---------------------------------------------------------------- dispatch
pkgSetting package key = out ["sh", "-c", "unzip -p \"$1\" Metadata/plate_1.gcode | grep -m1 \"^; $2 = \" | sed 's/^[^=]*= //'", "bambu-pkg", package, key].
pkgFilaments package = toInt (out ["sh", "-c", "unzip -p \"$1\" Metadata/slice_info.config | grep -c '<filament id' || true", "bambu-pkg", package]).
idle report = idleAccepting [] report.
checkIdle p report = checkIdleAccepting [] p report.
# HMS entries in a report other than the accepted occurrences.
unaccepted accepted report = List.filter (fn e -> not (List.has e accepted)) (items "hms" report).
idleAccepting accepted report = List.has (text "gcode_state" report) ["FINISH", "IDLE", "FAILED"] and num "print_error" report == 0 and unaccepted accepted report == [].
checkIdleAccepting accepted p report = if idleAccepting accepted report then Unit else
  error "{p.name} is not ready: state {text "gcode_state" report}, print_error {num "print_error" report}, hms {J.render (get "hms" report)}".
# The entries of a report that `accept` names and that were raised at least a day ago.
hmsKey e = "{num "attr" e}:{num "code" e}".
staleAlerts accept report = cutoff = toInt (out ["date", "-v-1d", "+%Y%m%d%H%M%S"]);
  raised e = toInt (text "ts_unix" e);
  List.filter (fn e -> List.has (hmsKey e) accept and raised e > 0 and raised e < cutoff) (items "hms" report).
# Same filaments in the same order, and on the X2D the same nozzle for each.
checkPackage p pl package filaments =
  n = pkgFilaments package;
  sliced = Str.replace "," " " (pkgSetting package "filament_map");
  if n != List.len filaments then error "package has {n} filaments, the job names {List.len filaments}"
  else if List.len p.physical > 1 and sliced != pl.filamentMap then
    error "the spools need filament_map '{pl.filamentMap}' but the package was sliced with '{sliced}': re-slice with the current spools"
  else Unit.

# The filament each sliced preset is for (the G-code's filament_ids) against the spool it will
# print from. A spool that reports no id cannot be compared and is left out.
presetMismatches pl package =
  ids = List.map Str.trim (Str.split 59 (Str.replace "," ";" (pkgSetting package "filament_ids")));
  List.fold (fn acc i -> r = pl.rows ! i;
      id = if i < List.len ids then ids ! i else "";
      if id == "" or r.feed.idx == "" or id == r.feed.idx then acc
      else acc + ["{r.key} was sliced with the preset for {id}, and the spool on {feedName r.feed} is {r.feed.idx}"]) [] (List.range 0 (List.len pl.rows - 1)).

uploadFailed record r why =
  u = putNow record (J.pretty (J.set "phase" (J.JStr "upload-failed") (J.set "upload_error" (J.JStr why) r)) + nl);
  error "upload not verified ({why})".
# job: {dir, printer, package, remote, filaments, bed, options : List (String, Json)}
startCommand p job pl remote md5 =
  base = [("sequence_id", J.JStr (out ["date", "+%s"])), ("command", J.JStr "project_file"), ("param", J.JStr "Metadata/plate_1.gcode"),
    ("url", J.JStr (p.url + remote)), ("subtask_name", J.JStr (Str.replace ".gcode.3mf" "" remote)),
    ("project_id", J.JStr "0"), ("profile_id", J.JStr "0"), ("task_id", J.JStr "0"), ("subtask_id", J.JStr "0"),
    ("md5", J.JStr (if p.md5 then md5 else "")), ("bed_type", J.JStr job.bed), ("bed_levelling", J.JBool True), ("timelapse", J.JBool False)]
    + (if p.ams2 then [] else [("flow_cali", J.JBool True), ("vibration_cali", J.JBool True), ("layer_inspect", J.JBool True)])
    + [("use_ams", J.JBool pl.useAms), ("ams_mapping", J.nums pl.mapping)]
    + (if p.ams2 then [("ams_mapping2", amsMapping2 pl)] else []);
  List.fold (fn acc kv -> (k, v) = kv; J.set k v acc) (J.JObj base) job.options.

dispatch job confirmed note dryRun = dispatchThen (fn pl -> J.JNull) job confirmed note dryRun.
# `started` runs once, with the spool plan, when the printer has acknowledged the start; what it
# returns is kept in print-run.json as "filament" (models/print.sol records the filament used).
dispatchThen started job confirmed note dryRun = dispatchAccepting [] started job confirmed note dryRun.
dispatchAccepting accept started job confirmed note dryRun = dispatchWith False accept started job confirmed note dryRun.
# otherPreset: the owner chose to print with a preset made for another filament than the spool's.
dispatchWith otherPreset accept started job confirmed note dryRun =
  p = printer job.printer;
  record = "{job.dir}/print-run.json";
  _ = if pathExists record and not dryRun then error "{record} pathExists: this job was dispatched; check the printer instead of resending" else Unit;
  _ = if pathExists job.package then Unit else error "no package at {job.package}";
  code = accessCode p;
  _ = identity p code;
  report = status p code;
  accepted = staleAlerts accept report;
  _ = if accept == [] then Unit else print "accepting stale alerts: {J.render (J.JArr accepted)} (asked for {Str.join ", " accept})";
  _ = if dryRun then print "state: {J.render (summary report)}" else checkIdleAccepting accepted p report;
  pl = plan p report job.filaments;
  _ = checkPackage p pl job.package job.filaments;
  _ = print "spools: {J.render (planJson p pl)}";
  wrong = presetMismatches pl job.package;
  _ = if List.len wrong == 0 then Unit
    else if otherPreset then print "preset: accepted by the owner: {Str.join "; " wrong}"
    else error "wrong preset for the spool: {Str.join "; " wrong}. Slice again with the spool's preset, or pass --accept-other-preset when the owner chooses to print with this one";
  if dryRun then print "dry run: spools and package match; {p.name} is {text "gcode_state" report}; would send {J.render (startCommand p job pl job.remote (out ["md5", "-q", job.package]))}; nothing sent" else
  _ = if confirmed then Unit else error "pass --confirm-bed-clear after the owner confirms the bed is clear";
  sha = unwrap (D.sha256File job.package);
  md5 = out ["md5", "-q", job.package];
  remote = job.remote;
  rec0 = J.JObj ([("printer", J.JStr p.name), ("serial", J.JStr (serial p)), ("package", J.JStr job.package), ("package_sha256", J.JStr sha),
    ("package_md5", J.JStr md5), ("remote_name", J.JStr remote), ("bed_clear_owner_confirmed", J.JBool True), ("authorization_note", J.JStr note),
    ("before", summary report), ("plan", planJson p pl), ("phase", J.JStr "preflight"), ("dispatch_attempted", J.JBool False),
    ("events", J.JArr []), ("created_at", J.JStr (now Unit))] + (if accepted == [] then [] else [("accepted_stale_hms", J.JArr accepted)]) +
    (if List.len wrong == 0 then [] else [("accepted_other_preset", J.JArr (List.map (fn w -> J.JStr w) wrong))]));
  save r = putNow record (J.pretty r + nl);
  _ = save rec0;
  ProcessResult upc _ uperr = curl p code ["-T", job.package, "ftps://{serial p}:990/{remote}"];
  back = remoteSha p code remote;
  _ = if back == sha then Unit else uploadFailed record rec0 "curl {upc}: {uperr}";
  rec1 = J.set "phase" (J.JStr "uploaded-verified") (J.set "remote_content_sha256" (J.JStr back) rec0);
  _ = save rec1;
  again = status p code;
  _ = checkIdleAccepting accepted p again;
  cmd = startCommand p job pl remote md5;
  rec2 = J.set "command" cmd (J.set "dispatch_attempted" (J.JBool True) (J.set "phase" (J.JStr "start-intent") rec1));
  _ = save rec2;
  replies = List.filter (fn m -> text "command" (get "print" m) == "project_file") (exchange p code (J.render (J.JObj [("print", cmd)])) 25 30);
  reply = case replies of m :: _ -> get "print" m | [] -> J.JNull;
  rec3 = J.set "reply" reply (J.set "phase" (J.JStr (if replies == [] then "no-acknowledgement" else "acknowledged")) rec2);
  _ = save rec3;
  _ = print "reply: {J.render reply}";
  refused = replies == [] or Str.contains "fail" (Str.lower (text "result" reply));
  rec4 = if refused then rec3 else J.set "filament" (started pl) rec3;
  _ = save rec4;
  subtask = Str.replace ".gcode.3mf" "" remote;
  final = List.fold (fn acc i -> (r, done) = acc;
      if done then acc else
      _ = pause 15;
      s = status p code;
      sm = summary s;
      ours = text "subtask_name" s == subtask;
      events = J.JArr (items "events" r + [J.JObj [("at", J.JStr (now Unit)), ("status", sm)]]);
      bad = num "print_error" s != 0 or unaccepted accepted s != [] or (ours and List.has (text "gcode_state" s) ["FAILED", "PAUSE"]);
      first = ours and num "layer_num" s >= 1;
      r2 = J.set "events" events (if bad then J.set "phase" (J.JStr "attention") r else if first then J.set "phase" (J.JStr "first-layer") r else r);
      _ = save r2;
      _ = print (J.render sm);
      (r2, bad or first)) (rec4, False) (List.range 1 60);
  (r, _) = final;
  print "phase: {text "phase" r}".

# Command line for a job script: [--dry-run] [--confirm-bed-clear --note TEXT]
argAfter flag argv = List.fold (fn acc i -> if argv ! i == flag then argv ! (i + 1) else acc) "" (List.range 0 (List.len argv - 2)).
main job = argv = args Unit;
  dispatch job (List.has "--confirm-bed-clear" argv) (argAfter "--note" argv) (List.has "--dry-run" argv).
