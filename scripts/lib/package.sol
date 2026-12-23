# The prepared-package reader for scripts/verify-prepared.sol (formerly
# scripts/prepared_package_host.py): checks the slicer result, streams plate_1.gcode
# into toolpath facts (settings, features, layers, extrusion bounds, hull bounds and
# bridges), measures mesh volumes as trimesh did, checks the 3MF package, fills the
# printer model ID in Metadata/slice_info.config without touching the G-code, writes
# package-validation.json and keeps the model's packages.json index.
J = use "std/jsondoc".
M = use "std/sortedmap".
O = use "std/order".
L = use "std/list".
P = use "sol/lib/proc".
D = use "sol/lib/digest".
N = use "../../models/lib/num".
X = use "project3mf".
S = use "stl".
T = use "../../models/lib/tools".

check : Bool -> String -> Unit .
check ok why = if ok then Unit else error why.
query argv = T.query argv.
ran : List String -> Unit .
ran argv = case Proc.streamNow (P.spec argv) of
    Ok 0 -> Unit
  | Ok code -> error "{String.join " " argv} exited {code}"
  | Err why -> error (str why).
digest : String -> String .
digest path = unwrap (D.sha256File path).
field = X.field.
items : J.Json -> List J.Json .
items j = unwrap (J.items j).
first : String -> J.Json -> J.Json .
first key obj = case items (field key obj) of x :: rest -> x | [] -> error "empty {key}".
textOf : J.Json -> String .
textOf j = case j of J.JStr t -> t | other -> error "expected text, found {X.compact other}".
realOf : J.Json -> F64 .
realOf j = T.real j.
has : String -> J.Json -> Bool .
has key obj = case J.get key obj of Ok v -> True | Err e -> False.
reals : List F64 -> J.Json .
reals xs = J.JArr (List.map X.jfloat xs).
layoutVolume = ["bolted-glider","bolted-glider-balanced","orbit-tower-v2"].
hashed = ["bolted-glider-balanced","orbit-tower-v2"].
baseName : String -> String .
baseName path = case List.rev (String.split 47 path) of last :: rest -> last | [] -> path.

# ---------------------------------------------------------------- Python numbers
# Python's sum() over floats: Neumaier-compensated after the first term.
pySum : List F64 -> F64 .
pySum xs = case xs of
    [] -> 0.0
  | x :: rest ->
    (f, c) = List.fold (fn st y -> (s, comp) = st; t = s + y;
        (t, comp + (if N.abs s >= N.abs y then (s - t) + y else (y - t) + s))) (x, 0.0) rest;
    if c != 0.0 then f + c else f.
# float() of a regex match (-?\d*\.?\d+): a point needs a digit on both sides for Try.parseF64.
decode : String -> F64 .
decode r =
  n = String.len r;
  body = if n > 0 and String.at r 0 == 46 then "0" + r
         else if n > 1 and String.at r 0 == 45 and String.at r 1 == 46 then "-0" + String.slice r 1 n else r;
  case Try.parseF64 body of Ok v -> v | Err e -> error "could not convert string to float: '{r}'".
# Python's x % y for y > 0 and |x| < 2y (atan2 differences): fmod is exact there, then the
# result takes the divisor's sign.
pyMod : F64 -> F64 -> F64 .
pyMod x y =
  _ = check (N.abs x < 2.0 * y) "angle difference out of range";
  r = if N.abs x < y then x else if x > 0.0 then x - y else x + y;
  if r == 0.0 then 0.0 else if r < 0.0 then r + y else r.
# Exact product as a double-length pair (Dekker's split; what fma gives CPython's dl_mul).
split : F64 -> (F64, F64) .
split a = c = 134217729.0 * a; hi = c - (c - a); (hi, a - hi).
dlMul : F64 -> F64 -> (F64, F64) .
dlMul a b =
  p = a * b;
  (ah, al) = split a;
  (bh, bl) = split b;
  (p, ((ah * bh - p) + ah * bl + al * bh) + al * bl).
dlSum : F64 -> F64 -> (F64, F64) .
dlSum a b = h = a + b; (h, (a - h) + b).
# 2^-e for big = m 2^e, 0.5 <= m < 1 (frexp), from the exponent bits of a normal value.
powerScale : F64 -> F64 .
powerScale big = e = Num.bits big / 4503599627370496 - 1022; 2.0 ^ F64.ofInt (0 - e).
normStep : F64 -> (F64, F64, F64) -> F64 -> (F64, F64, F64) .
normStep scale st v =
  (csum, f1, f2) = st;
  x = v * scale;
  (ph, pl) = dlMul x x;
  (sh, sl) = dlSum csum ph;
  (sh, f1 + pl, f2 + sl).
# math.hypot of two finite values, as CPython 3.12+ computes it (vector_norm).
hypot : F64 -> F64 -> F64 .
hypot a b =
  ax = N.abs a;
  bx = N.abs b;
  big = if bx > ax then bx else ax;
  if big == 0.0 then 0.0 else if Num.bits big < 4503599627370496 then Num.sqrt (a * a + b * b) else
    scale = powerScale big;
    (c1, g1, g2) = normStep scale (normStep scale (1.0, 0.0, 0.0) ax) bx;
    h = Num.sqrt (c1 - 1.0 + (g1 + g2));
    (ph, pl) = dlMul (X.neg h) h;
    (sh, sl) = dlSum c1 ph;
    x = sh - 1.0 + ((g1 + pl) + (g2 + sl));
    (h + x / (2.0 * h)) / scale.
# numpy.linspace(start, stop, n): i * step + start, the last one stop itself.
linspace : F64 -> F64 -> Int -> List F64 .
linspace start stop n =
  step = (stop - start) / F64.ofInt (n - 1);
  List.map (fn i -> if i == n - 1 then stop else F64.ofInt i * step + start) (List.range 0 (n - 1)).

# ---------------------------------------------------------------- G-code lines
isDigit : Int -> Bool .
isDigit c = c >= 48 and c <= 57.
digitsEnd : String -> Int -> (rem : Int | measure rem) -> Int .
digitsEnd s i rem | rem <= 0 = i.
digitsEnd s i rem = if i >= String.len s then i else if isDigit (String.at s i) then digitsEnd s (i + 1) (rem - 1) else i.
# The end of a match of -?\d*\.?\d+ starting at k, or -1.
numberEnd : String -> Int -> Int .
numberEnd s k =
  n = String.len s;
  start = if k < n then (if String.at s k == 45 then k + 1 else k) else k;
  d1 = digitsEnd s start (n - start);
  fraction = if d1 + 1 < n then String.at s d1 == 46 and isDigit (String.at s (d1 + 1)) else False;
  if fraction then digitsEnd s (d1 + 1) (n - d1 - 1) else if d1 > start then d1 else 0 - 1.
# re.findall(r'([LETTERS])(-?\d*\.?\d+)', s) as (letter, float) pairs in order.
findAll : List Int -> String -> Int -> List (Int, F64) .
findAll letters s i0 =
  n = String.len s;
  (_, rev) = Sys.loop (i0, []) (fn st ->
    (i, acc) = st;
    if i >= n then (False, (i, acc)) else
      c = String.at s i;
      if not (List.has c letters) then (True, (i + 1, acc)) else
        e = numberEnd s (i + 1);
        if e < 0 then (True, (i + 1, acc)) else (True, (e, (c, decode (String.slice s (i + 1) e)) :: acc)));
  List.rev rev.
# Python's str.split() separators among ASCII bytes: \t \n \v \f \r, \x1c-\x1f and space.
pySpace : Int -> Bool .
pySpace c = c == 32 or (c >= 9 and c <= 13) or (c >= 28 and c <= 31).
spaceAt : String -> Int -> Bool .
spaceAt w i = i < String.len w and pySpace (String.at w i).
# str.split() of a trimmed G-code text. Slicer lines separate words with single spaces, so a
# byte split does it (Str.words is ten times slower). Only the command can come out unlike
# Python's split, and only when another separator sits before it or where a 2- or 3-letter
# command ends; then the text is split on every separator. (Unicode spaces such as U+00A0,
# which Python also splits on, are not separators here.)
fields : String -> List String .
fields text =
  ws = List.filter (fn w -> w != "") (String.split 32 text);
  case ws of
    w :: rest -> if spaceAt w 0 or spaceAt w 2 or spaceAt w 3 then
        List.filter (fn v -> v != "") (String.split 32 (String.mapCodes (fn c -> if pySpace c then 32 else c) text))
      else ws
  | [] -> [].
# The number after a word's letter when the rest is one whole match of -?\d*\.?\d+: a digit,
# point, or minus then digit or point first (parseF64 also skips leading spaces), no letters
# (Str.lower = Str.upper, ruling out parseF64's hex, exponent and named forms), and parseF64
# accepting it (it refuses "1.", "+1", "1..2", "1-2" and trailing spaces). This agrees with
# the regex on every one- and two-symbol variant of the edge cases over all bytes.
leadOK : Int -> Bool .
leadOK c = c == 46 or isDigit c.
wholeNumber : String -> Result F64 Unit .
wholeNumber t =
  n = String.len t;
  c0 = if n > 0 then String.at t 0 else 0;
  shaped = leadOK c0 or (c0 == 45 and n > 1 and leadOK (String.at t 1));
  if not shaped or String.lower t != String.upper t then Err Unit else
    case Try.parseF64 t of Ok v -> Ok v | Err e -> Err Unit.
# The same pairs from the words of a move (after its command): a word that is a letter and a
# whole number is its one match, a word without those letters has none; any other shape
# scans the line with findAll.
wordPairs : List Int -> String -> List String -> List (Int, F64) .
wordPairs letters text words =
  marks = List.map String.fromCode letters;
  quick = List.fold (fn acc w -> case acc of
      Err u -> acc
    | Ok rev ->
      c = String.at w 0;
      if List.has c letters then (case wholeNumber (String.slice w 1 (String.len w)) of Ok v -> Ok ((c, v) :: rev) | Err u -> Err Unit)
      else if List.any (fn k -> String.contains k w) marks then Err Unit else acc) (Ok []) words;
  case quick of Ok rev -> List.rev rev | Err u -> findAll letters text 0.
# dict(...)[letter] with the later match winning, else the fallback.
valueOr : Int -> F64 -> List (Int, F64) -> F64 .
valueOr letter fallback pairs = List.fold (fn acc p -> (c, v) = p; if c == letter then v else acc) fallback pairs.
present : Int -> List (Int, F64) -> Bool .
present letter pairs = List.any (fn p -> (c, v) = p; c == letter) pairs.
# One line as Python's text-mode iteration and rstrip('\r\n') leave it.
cleanLine : String -> String .
cleanLine l = if String.endsWith "\r" l then String.slice l 0 (String.len l - 1) else l.
codeText : String -> String .
codeText line = at = String.indexOf ";" line; String.trim (if at < 0 then line else String.slice line 0 at).
afterColon : String -> String .
afterColon line = case String.split 58 line of a :: b :: rest -> b | _ -> error "no ':' in {line}".
settingOf : String -> (String, String) .
settingOf line = body = String.slice line 2 (String.len line); at = String.indexOf " = " body;
  (String.slice body 0 at, String.slice body (at + 3) (String.len body)).
isSetting : String -> Bool .
isSetting line = String.startsWith "; " line and String.contains " = " line.
fcmp : F64 -> F64 -> O.Ordering .
fcmp a b = if a < b then O.Less else if a > b then O.Greater else O.Equal.
# Shared header state: settings, feature counts (first-counted order), layer heights,
# feature, active, and the current feature's run of counted segments, which joins the counts
# when the feature changes or a reader looks (one map update a run, not one a segment).
startHeader : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) .
startHeader = (M.empty O.string, M.empty O.string, [], M.empty fcmp, "", False, 0).
flush : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) -> (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) .
flush st =
  (settings, counts, order, layers, feature, active, run) = st;
  if run == 0 then st else
    seen = M.member feature counts;
    (settings, M.insert feature (M.getOr 0 feature counts + run) counts, if seen then order else feature :: order, layers, feature, active, 0).
header : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) -> String -> (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) .
header st line = if not (String.startsWith "; " line) then st else
  (settings, counts, order, layers, feature, active, run) = st;
  s1 = if isSetting line then (k, v) = settingOf line; M.insert k v settings else settings;
  a1 = active or String.startsWith "; CHANGE_LAYER" line;
  l1 = if String.startsWith "; Z_HEIGHT:" line then M.insert (decode (String.trim (afterColon line))) 1 layers else layers;
  if String.startsWith "; FEATURE:" line then
    (s2, c2, o2, l2, f2, a2, r2) = flush (s1, counts, order, l1, feature, a1, run);
    (s2, c2, o2, l2, String.trim (afterColon line), a2, r2)
  else (s1, counts, order, l1, feature, a1, run).
counted : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) -> (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) .
counted st = (settings, counts, order, layers, feature, active, run) = st; (settings, counts, order, layers, feature, active, run + 1).
featureJson : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) -> J.Json .
featureJson st = (settings, counts, order, layers, feature, active, run) = flush st;
  J.JObj (List.map (fn f -> (f, J.JNum (M.getOr 0 f counts))) (List.rev order)).
featureNames : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) -> List String .
featureNames st = (settings, counts, order, layers, feature, active, run) = flush st; List.rev order.
featureCount : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) -> String -> Int .
featureCount st f = (settings, counts, order, layers, feature, active, run) = flush st; M.getOr 0 f counts.
settingsOf : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) -> M.SortedMap String String .
settingsOf st = (settings, counts, order, layers, feature, active, run) = st; settings.
layerCount : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) -> Int .
layerCount st = (settings, counts, order, layers, feature, active, run) = st; M.size layers.
featureOf : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) -> String .
featureOf st = (settings, counts, order, layers, feature, active, run) = st; feature.
activeOf : (M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int) -> Bool .
activeOf st = (settings, counts, order, layers, feature, active, run) = st; active.
firstWord : List String -> String .
firstWord ws = case ws of w :: rest -> w | [] -> "".
# One G-code line as far as it can be read on its own, so pieces of the file can be read on
# all cores: (kind, line, values). Kind 1 is a "; " comment, kept for the header; 2 is G0 or
# G1, 3 G2, 4 G3, 5 G90, 6 G91, 7 M82, 8 M83, 9 G92, 0 anything else. A move or G92 carries
# the last X, Y, Z, I, J and E matches as dict() keeps them: a mask of the letters present
# (1 X, 2 Y, 4 Z, 8 I, 16 J, 32 E) and the six values, 0.0 where absent. (Matching more
# letters than a reader needs leaves its own letters' matches unchanged: a number never
# contains a letter.)
allLetters : List Int .
allLetters = [88,89,90,73,74,69].
commandKind : String -> Int .
commandKind cmd = case cmd of
    "G0" -> 2 | "G1" -> 2 | "G2" -> 3 | "G3" -> 4 | "G90" -> 5 | "G91" -> 6
  | "M82" -> 7 | "M83" -> 8 | "G92" -> 9 | _ -> 0.
noValues : (Int, F64, F64, F64, F64, F64, F64) .
noValues = (0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0).
keep : (Int, F64, F64, F64, F64, F64, F64) -> (Int, F64) -> (Int, F64, F64, F64, F64, F64, F64) .
keep acc p =
  (m, x, y, z, i, j, e) = acc;
  (c, v) = p;
  case c of
      88 -> (bor m 1, v, y, z, i, j, e)
    | 89 -> (bor m 2, x, v, z, i, j, e)
    | 90 -> (bor m 4, x, y, v, i, j, e)
    | 73 -> (bor m 8, x, y, z, v, j, e)
    | 74 -> (bor m 16, x, y, z, i, v, e)
    | _ -> (bor m 32, x, y, z, i, j, v).
parseLine : String -> (Int, String, (Int, F64, F64, F64, F64, F64, F64)) .
parseLine raw =
  line = cleanLine raw;
  if String.startsWith "; " line then (1, line, noValues) else
    text = codeText line;
    c0 = if text == "" then 0 else String.at text 0;
    if c0 != 71 and c0 != 77 and not (pySpace c0) then (0, "", noValues) else
      ws = fields text;
      kind = commandKind (firstWord ws);
      if kind >= 2 and kind <= 4 then (kind, "", List.fold keep noValues (wordPairs allLetters text (List.drop 1 ws)))
      else if kind == 9 then (9, "", List.fold keep noValues (findAll allLetters text 0))
      else (kind, "", noValues).
# Python's lines of a file (text mode: "\r\n" ends a line too; a lone "\r" does not here),
# read a quarter megabyte at a time, since a whole G-code file as one String costs the VM
# about 100 bytes a byte. Each piece's whole lines are parsed on all cores (List.parMap, in
# order), then folded in order. A last line without a newline counts; a final newline makes
# no empty line.
chunkBytes : Int .
chunkBytes = 262144.
# Whole lines and the unfinished rest. Str.split drops one empty piece after a final
# separator, so text ending in a newline is all whole lines.
wholeLines : String -> (List String, String) .
wholeLines text =
  pieces = String.split 10 text;
  if String.endsWith "\n" text then (pieces, "") else
    case List.rev pieces of last :: rest -> (List.rev rest, last) | [] -> ([], "").
gcodeChunk : (b -> (Int, String, (Int, F64, F64, F64, F64, F64, F64)) -> b) -> (Bytes, String, b) -> Bytes -> (Bytes, String, b) .
gcodeChunk step st chunk =
  (pending, carry, acc) = st;
  (text, left) = unwrap (Utf8.decodeChunk pending chunk False);
  (body, rest) = wholeLines (carry + text);
  (left, rest, List.fold step acc (L.parMap parseLine body)).
foldGcode : (b -> (Int, String, (Int, F64, F64, F64, F64, F64, F64)) -> b) -> b -> String -> b .
foldGcode step z path =
  reader = unwrap (Stream.openRead path chunkBytes);
  (got, reader2) = Stream.foldChunks (gcodeChunk step) (unwrap (Bytes.fromList []), "", z) reader;
  _ = unwrap (Stream.closeRead reader2);
  (pending, carry, acc) = unwrap got;
  (tail, left) = unwrap (Utf8.decodeChunk pending (unwrap (Bytes.fromList [])) True);
  last = carry + tail;
  if last == "" then acc else List.fold step acc (List.map parseLine (String.split 10 last)).
bit : Int -> Int -> Bool .
bit m b = band m b != 0.

# measure_paths: model extrusion with the extruder offset, its XY bounds and the excluded corner.
pathStep : (F64, F64) -> Bool -> ((M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int), F64, F64, (F64, F64, F64, F64), (Int, Int, Int)) -> (Int, String, (Int, F64, F64, F64, F64, F64, F64)) -> ((M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int), F64, F64, (F64, F64, F64, F64), (Int, Int, Int)) .
pathStep offset exclude st parsed =
  (kind, line, values) = parsed;
  (h, x, y, box, tallies) = st;
  if kind == 1 then (header h line, x, y, box, tallies)
  else if kind < 2 or kind > 4 then st else
    (m, vx, vy, vz, vi, vj, ve) = values;
    nx = if bit m 1 then vx else x;
    ny = if bit m 2 then vy else y;
    feature = featureOf h;
    take = activeOf h and ve > 0.0 and (nx != x or ny != y) and not (feature == "Custom" or feature == "Skirt");
    if not take then (h, nx, ny, box, tallies) else
      (ox, oy) = offset;
      (count, support, corner) = tallies;
      (lo0, lo1, hi0, hi1) = box;
      (ax, ay, bx, by) = (x + ox, y + oy, nx + ox, ny + oy);
      grown = (S.fmin (S.fmin lo0 ax) bx, S.fmin (S.fmin lo1 ay) by, S.fmax (S.fmax hi0 ax) bx, S.fmax (S.fmax hi1 ay) by);
      hits = if not exclude then 0 else (if ax < 18.0 and ay < 28.0 then 1 else 0) + (if bx < 18.0 and by < 28.0 then 1 else 0);
      (counted h, nx, ny, grown, (count + 1, support + (if String.startsWith "Support" feature then 1 else 0), corner + hits)).
inf : F64 .
inf = 2.0 ^ 1000.0.
measurePaths : String -> (F64, F64) -> Bool -> ((M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int), F64, F64, (F64, F64, F64, F64), (Int, Int, Int)) .
measurePaths path offset exclude =
  done = foldGcode (pathStep offset exclude) (startHeader, 0.0, 0.0, (inf, inf, X.neg inf, X.neg inf), (0, 0, 0)) path;
  (h, x, y, box, tallies) = done;
  (count, support, corner) = tallies;
  _ = check (count > 0) "No extrusion segments";
  done.

# boat_paths: absolute/relative modes, arcs sampled at 0.1 mm, 3D bounds about the model centre.
arcPoints : (F64, F64) -> Bool -> (F64, F64, F64) -> (F64, F64, F64) -> (F64, F64) -> List (F64, F64, F64) .
arcPoints centre ccw from to offsets =
  (c0, c1) = centre;
  (x, y, z) = from;
  (nx, ny, nz) = to;
  (oi, oj) = offsets;
  cx = x + oi;
  cy = y + oj;
  radius = hypot (x - cx) (y - cy);
  a = Num.atan2 (y - cy) (x - cx);
  b = Num.atan2 (ny - cy) (nx - cx);
  tau = 2.0 * N.pi;
  delta = if ccw then pyMod (b - a) tau else X.neg (pyMod (a - b) tau);
  n = (fn k -> if k > 2 then k else 2) (0 - Num.floor (X.neg (N.abs delta * radius / 0.1)) + 1);
  angles = linspace a (a + delta) n;
  zs = linspace z nz n;
  List.map (fn p -> (t, zz) = p; ((cx + radius * Num.cos t) - c0, (cy + radius * Num.sin t) - c1, zz)) (List.zip angles zs).
boatStep : (F64, F64) -> ((M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int), (F64, F64, F64, F64), (Bool, Bool), F64, (F64, F64, F64, F64, F64, F64)) -> (Int, String, (Int, F64, F64, F64, F64, F64, F64)) -> ((M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int), (F64, F64, F64, F64), (Bool, Bool), F64, (F64, F64, F64, F64, F64, F64)) .
boatStep centre st parsed =
  (kind, line, values) = parsed;
  (h, pos, modes, bridge, box) = st;
  if kind == 1 then (header h line, pos, modes, bridge, box)
  else if kind == 0 then st else
    (m, vx, vy, vz, vi, vj, ve) = values;
    (absolute0, relative0) = modes;
    (x, y, z, e0) = pos;
    absolute = if kind == 5 then True else if kind == 6 then False else absolute0;
    relative = if kind == 8 then True else if kind == 7 then False else relative0;
    e = if kind == 9 and bit m 32 then ve else e0;
    if kind > 4 then (h, (x, y, z, e), (absolute, relative), bridge, box) else
      nx = if absolute then (if bit m 1 then vx else x) else x + vx;
      ny = if absolute then (if bit m 2 then vy else y) else y + vy;
      nz = if absolute then (if bit m 4 then vz else z) else z + vz;
      de = if relative then ve else (if bit m 32 then ve else e) - e;
      e2 = if bit m 32 then ve else e;
      feature = featureOf h;
      take = activeOf h and de > 0.0 and (nx != x or ny != y) and not (feature == "Custom" or feature == "Brim" or feature == "Skirt");
      if not take then (h, (nx, ny, nz, e2), (absolute, relative), bridge, box) else
        (c0, c1) = centre;
        pts = if kind == 3 or kind == 4 then arcPoints centre (kind == 4) (x, y, z) (nx, ny, nz) (vi, vj)
              else [(x - c0, y - c1, z), (nx - c0, ny - c1, nz)];
        grown = List.fold (fn b p -> (l0, l1, l2, u0, u1, u2) = b; (px, py, pz) = p;
            (S.fmin l0 px, S.fmin l1 py, S.fmin l2 pz, S.fmax u0 px, S.fmax u1 py, S.fmax u2 pz)) box pts;
        b2 = if feature == "Bridge" then S.fmax bridge (hypot (nx - x) (ny - y)) else bridge;
        (counted h, (nx, ny, nz, e2), (absolute, relative), b2, grown).
boatPaths : String -> (F64, F64) -> ((M.SortedMap String String, M.SortedMap String Int, List String, M.SortedMap F64 Int, String, Bool, Int), (F64, F64, F64, F64), (Bool, Bool), F64, (F64, F64, F64, F64, F64, F64)) .
boatPaths path centre =
  done = foldGcode (boatStep centre) (startHeader, (0.0, 0.0, 0.0, 0.0), (True, True), 0.0,
    (inf, inf, inf, X.neg inf, X.neg inf, X.neg inf)) path;
  (h, pos, modes, bridge, box) = done;
  _ = check (featureNames h != []) "No hull extrusion segments";
  done.

# ---------------------------------------------------------------- slice result and package
successfulPlate : String -> J.Json .
successfulPlate sliced =
  result = X.readJson "{sliced}/result.json";
  plates = items (field "sliced_plates" result);
  _ = check (field "return_code" result == J.JNum 0 and field "error_string" result == J.JStr "Success." and List.len plates == 1)
        "Slicer did not produce one successful plate";
  plate = plates ! 0;
  warning = field "warning_message" plate;
  _ = check (warning == J.JStr "" or warning == J.JNull) (X.compact warning);
  plate.
entry : String -> String -> String .
entry archive name = query ["unzip","-p",archive,name].
entryHash : String -> String -> String .
entryHash archive name = String.trim (query ["sh","-c","unzip -p \"$1\" \"$2\" | shasum -a 256 | cut -d ' ' -f 1","package-entry",archive,name]).
entryMd5 : String -> String -> String .
entryMd5 archive name = String.trim (query ["sh","-c","unzip -p \"$1\" \"$2\" | /sbin/md5 -q","package-entry",archive,name]).
# XML found by text, as the globe's finalize.sol does: the tag carrying key="NAME" and an attribute in it.
tagWithKey : String -> String -> (Int, Int) .
tagWithKey xml key =
  at = String.indexOf "key=\"{key}\"" xml;
  start = if at < 0 then 0 - 1 else List.fold (fn acc i -> if String.at xml i == 60 then i else acc) (0 - 1) (List.range 0 at);
  stop = if at < 0 then 0 - 1 else at + String.indexOf ">" (String.slice xml at (String.len xml));
  (start, stop + 1).
attr : String -> String -> Result String String .
attr name tag = at = String.indexOf " {name}=\"" tag;
  if at < 0 then Err name else
  rest = String.slice tag (at + String.len name + 3) (String.len tag);
  Ok (String.slice rest 0 (String.indexOf (String.fromCode 34) rest)).
# The printer_model_id value, an error when the element or its value is missing.
modelIdOf : String -> Result String String .
modelIdOf xml = (start, stop) = tagWithKey xml "printer_model_id";
  if start < 0 then Err "printer_model_id" else attr "value" (String.slice xml start stop).
valueAttr : String -> String .
valueAttr v = " value=\"{v}\"".
withModelId : String -> String -> String .
withModelId xml id = (start, stop) = tagWithKey xml "printer_model_id";
  tag = String.slice xml start stop;
  old = case attr "value" tag of Ok v -> valueAttr v | Err e -> error "printer_model_id has no value";
  String.slice xml 0 start + String.replace old (valueAttr id) tag + String.slice xml stop (String.len xml).
# package_settings: an intact archive whose embedded G-code is the plate's, and its project settings.
packageSettings : String -> String -> String -> J.Json .
packageSettings path codeHash modelId =
  ProcessResult tested out err = unwrap (Proc.query (P.spec ["unzip","-tq",path]));
  _ = check (tested == 0) "Corrupt 3MF";
  cfg = case J.parse (entry path "Metadata/project_settings.config") of Ok j -> j | Err why -> error "project_settings.config: {why}";
  _ = check (entryHash path "Metadata/plate_1.gcode" == codeHash) "Package G-code differs from plate";
  _ = check (entryMd5 path "Metadata/plate_1.gcode" == String.lower (String.trim (entry path "Metadata/plate_1.gcode.md5"))) "Package G-code MD5 differs";
  current = modelIdOf (entry path "Metadata/slice_info.config");
  _ = check (case current of Ok v -> v == "" or v == modelId | Err e -> False) "Wrong printer model ID";
  cfg.
offsetOf : String -> (F64, F64) .
offsetOf folder = case List.map decode (String.split 120 (textOf (first "extruder_offset" (X.readJson "{folder}/presets/machine.json")))) of
    [a, b] -> (a, b)
  | _ -> error "Expected XY extruder offset".
cfgFirst : String -> J.Json -> J.Json .
cfgFirst key cfg = first key cfg.
bedTemperature : J.Json -> J.Json .
bedTemperature cfg = if has "textured_plate_temp" cfg then cfgFirst "textured_plate_temp" cfg else J.JStr "".
subset : List String -> (String -> Result J.Json String) -> J.Json .
subset keys look = J.JObj (List.concat (List.map (fn k -> case look k of Ok v -> [(k, v)] | Err e -> []) keys)).
fromMap : M.SortedMap String String -> String -> Result J.Json String .
fromMap m k = if M.member k m then Ok (J.JStr (M.getOr "" k m)) else Err k.
fromJson : J.Json -> String -> Result J.Json String .
fromJson obj k = case J.get k obj of Ok v -> Ok v | Err e -> Err k.

# ---------------------------------------------------------------- receipts
# check_inputs for the hash-receipted models, written by the Python helpers or by the Sol scripts.
retired : String -> String -> Bool .
retired root name = String.endsWith ".py" name and not (exists "{root}/{name}").
rows : String -> List (String, J.Json) .
rows path = X.fields (X.readJson path).
keysOf : List (String, J.Json) -> List String .
keysOf rs = List.map (fn r -> (k, v) = r; k) rs.
checkInputs : String -> String -> Unit .
checkInputs root job =
  model = baseName root;
  geometry = rows "{root}/meshes.json";
  prepared = rows "{root}/{job}/prepared-inputs.json";
  sliced = rows "{root}/{job}/slice/input-hashes.json";
  presets = List.map (fn n -> "{job}/presets/{n}.json") ["filament","machine","process","project"];
  base = presets + ["{job}/glider-project.3mf"];
  pKeys = keysOf prepared;
  gKeys = keysOf geometry;
  pythonEra = List.has "prepare_slice.py" pKeys;
  geometryKeys = if model == "bolted-glider-balanced" then
      sources = List.filter (String.endsWith ".coscad") (ls root);
      [if List.has "design.py" gKeys then "design.py" else "design.sol","design.json"] +
        List.concat (List.map (fn s -> [s, String.slice s 0 (String.len s - 7) + ".stl"]) sources)
    else
      parts = ["axle","base","cap","rotor","satellite"];
      ["orbit-tower.assemble","../bolted-glider/prepare_slice.py","prepare_print.py"] +
        List.concat (List.map (fn p -> [p + ".coscad","orbit-tower_next_{p}{if List.has p ["axle","rotor","satellite"] then "1" else ""}_bot.stl"]) parts);
  extras = if model != "bolted-glider-balanced" then geometryKeys
    else if pythonEra then ["meshes.json","prepare_slice.py","{job}/layout.json"] +
      (if job == "p1s-tail" then ["prepare_tail_p1s.py"] else if job == "p1s-wing-right" then ["prepare_right_p1s.py"] else [])
    else ["meshes.json","../../scripts/prepare-projects.sol","provenance.sol","{job}/layout.json"];
  _ = check (List.all (fn k -> List.has k gKeys) geometryKeys) "Incomplete geometry receipt";
  _ = check (List.all (fn k -> List.has k pKeys) (base + extras)) "Incomplete prepared-input receipt";
  _ = check (List.all (fn r -> (k, v) = r; List.any (fn s -> (k2, v2) = s; k2 == k and v2 == v) sliced) prepared) "Slice receipt differs from preparation";
  sKeys = keysOf sliced;
  _ = check (List.has "{job}/slice/plate_1.gcode" sKeys) "Missing G-code hash in slice receipt";
  _ = check (List.has "slice.sol" sKeys or List.has "slice.py" sKeys) "Missing slicer driver hash";
  _ = List.map (fn r -> (name, expected) = r;
      if retired root name then Unit
      else check (exists "{root}/{name}" and J.JStr (digest "{root}/{name}") == expected) "Stale input: {name}") (geometry + sliced);
  Unit.

# ---------------------------------------------------------------- measurements
# trimesh.load_mesh(path).volume: vertices merged, faces in file order.
stlVolume : String -> F64 .
stlVolume path = (vs, faces) = X.merged (S.load path); X.meshVolume (X.facetsOf vs faces).
# measure: the report (package-validation.json before stamping) and the facts the model checks.
measure : String -> String -> String -> String -> String -> (J.Json, J.Json) .
measure root job stem device modelId =
  model = baseName root;
  _ = if List.has model hashed then checkInputs root job else Unit;
  folder = "{root}/{job}";
  sliced = "{folder}/slice";
  plate = successfulPlate sliced;
  layout = items (X.readJson "{folder}/layout.json");
  offset = offsetOf folder;
  path = "{sliced}/{stem}.gcode.3mf";
  codeHash = digest "{sliced}/plate_1.gcode";
  packageHash = digest path;
  exclude = not (List.has model layoutVolume) or device != "A1";
  (h, x, y, box, tallies) = measurePaths "{sliced}/plate_1.gcode" offset exclude;
  (lo0, lo1, hi0, hi1) = box;
  (count, support, corner) = tallies;
  names = List.map (fn part -> textOf (field "part" part)) layout;
  table = if List.has model layoutVolume then M.empty O.string
    else List.fold (fn m name -> if M.member name m then m else M.insert name (stlVolume "{root}/stl/{name}.stl") m) (M.empty O.string) names;
  volumes = if List.has model layoutVolume then List.map (fn part -> realOf (field "mesh_volume_mm3" part)) layout
    else List.map (fn name -> M.getOr 0.0 name table) names;
  # sum() compensates only exact floats: layout volumes (from JSON) are, trimesh volumes
  # (numpy float64) are summed plainly, left to right.
  solid = (if List.has model layoutVolume then pySum volumes else List.fold (fn acc v -> acc + v) 0.0 volumes) * 1.24 / 1000.0;
  cfg = packageSettings path codeHash modelId;
  weight = field "total_used_g" (first "filaments" plate);
  settings = settingsOf h;
  report = J.JObj [("printer",J.JStr device),("material",J.JStr "PLA"),("filament",cfgFirst "filament_settings_id" cfg),
    ("process",J.JStr (M.getOr "" "print_settings_id" settings)),("nozzle_temperature",cfgFirst "nozzle_temperature" cfg),
    ("bed_temperature",bedTemperature cfg),("model_id",J.JStr modelId),("package",J.JStr "{job}/slice/{stem}.gcode.3mf"),
    ("package_sha256",J.JStr packageHash),("gcode_sha256",J.JStr codeHash),("objects",J.JNum (List.len layout)),
    ("layers",J.JNum (layerCount h)),("model_path_segments",J.JNum count),("support_segments",J.JNum support),
    ("segments_in_exclusion_corner",J.JNum corner),("extrusion_bounds_xy_mm",J.JArr [reals [lo0, lo1], reals [hi0, hi1]]),
    ("features",featureJson h),("estimated_hours",X.jfloat (realOf (field "total_predication" plate) / 3600.0)),
    ("estimated_grams",weight),("solid_parts_grams",X.jfloat solid),("passed",J.JBool True)];
  facts = J.JObj [
    ("settings",subset ["wall_loops","sparse_infill_density","enable_support","layer_height","brim_type"] (fromMap settings)),
    ("config",subset ["printer_model","enable_support","curr_bed_type"] (fn k -> Ok (field k cfg))),
    ("material",J.JStr (String.upper (textOf (cfgFirst "filament_type" cfg)))),
    ("solid",X.jfloat solid),("weight",weight),("segments",J.JNum count),("support",J.JNum support),("in_corner",J.JNum corner),
    ("on_plate",J.JBool (lo0 >= 0.0 and lo1 >= 0.0 and hi0 <= 256.0 and hi1 <= 256.0)),
    ("has_brim",J.JBool (List.any (String.startsWith "Brim") (featureNames h)))];
  (report, facts).
# measure_boat: the hull's report and facts (twin trials record the extruder offset instead of material).
measureBoat : String -> String -> String -> String -> String -> String -> (J.Json, J.Json) .
measureBoat root job stem device modelId material =
  model = baseName root;
  twin = model == "twin-boat-trials";
  folder = "{root}/{job}";
  sliced = "{folder}/slice";
  plate = successfulPlate sliced;
  (ox, oy) = offsetOf folder;
  _ = if twin then
      profile = X.readJson "/Applications/BambuStudio.app/Contents/Resources/profiles/BBL/machine/Bambu Lab {device}.json";
      check (field "model_id" profile == J.JStr modelId) "Printer profile differs"
    else Unit;
  (cx, cy) = if twin or device == "A1" then (128.0, 128.0) else (if model == "beach-outrigger" then 134.0 else 128.0, 136.0);
  path = "{sliced}/{stem}.gcode.3mf";
  codeHash = digest "{sliced}/plate_1.gcode";
  (h, pos, modes, bridge, box) = boatPaths "{sliced}/plate_1.gcode" (cx - ox, cy - oy);
  (l0, l1, l2, u0, u1, u2) = box;
  (vs, faces) = X.merged (S.load "{root}/{stem}.stl");
  mb = X.boundsOf vs;
  solid = X.meshVolume (X.facetsOf vs faces) * (if material == "PLA" then 1.24 else 1.27) / 1000.0;
  cfg = packageSettings path codeHash modelId;
  weight = field "total_used_g" (first "filaments" plate);
  segments = List.fold (fn acc f -> acc + featureCount h f) 0 (featureNames h);
  support = List.fold (fn acc f -> if String.startsWith "Support" f then acc + featureCount h f else acc) 0 (featureNames h);
  seconds = field "total_predication" plate;
  report = J.JObj ([("printer",J.JStr device)] +
    (if twin then [] else [("material",J.JStr material),("filament",cfgFirst "filament_settings_id" cfg),
                           ("nozzle_temperature",cfgFirst "nozzle_temperature" cfg),("bed_temperature",bedTemperature cfg)]) +
    [("model_id",J.JStr modelId),("package",J.JStr "{job}/slice/{stem}.gcode.3mf"),("package_sha256",J.JStr (digest path)),
     ("gcode_sha256",J.JStr codeHash),("layers",J.JNum (layerCount h)),("model_path_segments",J.JNum segments),
     ("support_segments",J.JNum support)] +
    (if twin then [] else [("longest_bridge_segment_mm",X.jfloat bridge)]) +
    [("path_bounds_relative_to_model_mm",J.JArr [reals [l0, l1, l2], reals [u0, u1, u2]])] +
    (if twin then [("machine_extruder_offset_mm",reals [ox, oy])] else []) +
    [("features",featureJson h),("estimated_seconds",seconds)] +
    (if twin then [] else [("estimated_hours",X.jfloat (realOf seconds / 3600.0))]) +
    [("estimated_grams",weight),("solid_geometry_grams",X.jfloat solid)] +
    (if twin then [("model_id_metadata_filled_without_changing_gcode",J.JBool True)] else []) +
    [("passed",J.JBool True)]);
  settings = settingsOf h;
  facts = J.JObj [
    ("settings",subset ["wall_loops","enable_support","sparse_infill_density","sparse_infill_pattern","layer_height"] (fromMap settings)),
    ("config",subset ["printer_model","enable_support","curr_bed_type","wall_loops"] (fromJson cfg)),
    ("material",if twin then J.JNull else J.JStr (String.upper (textOf (cfgFirst "filament_type" cfg)))),
    ("temperature",if twin then J.JNull else cfgFirst "nozzle_temperature" cfg),
    ("solid",X.jfloat solid),("weight",weight),("layers",J.JNum (layerCount h)),("segments",J.JNum segments),
    ("support",J.JNum support),
    ("inside_mesh_bounds",J.JBool (l0 >= (mb ! 0) - 0.75 and l1 >= (mb ! 1) - 0.75 and l2 >= (mb ! 2) - 0.75 and
                                   u0 <= (mb ! 3) + 0.75 and u1 <= (mb ! 4) + 0.75 and u2 <= (mb ! 5) + 0.75))];
  (report, facts).

# ---------------------------------------------------------------- publication
writeJson : String -> J.Json -> Unit .
writeJson path j = X.put path (X.indented 2 j + "\n").
unchanged : String -> String -> String -> String -> Unit .
unchanged sliced path archiveHash codeHash =
  _ = check (digest path == archiveHash) "Package changed during verification";
  check (digest "{sliced}/plate_1.gcode" == codeHash) "Plate G-code changed during verification".
# Fill printer_model_id in a staged copy (only that archive entry is rewritten), check it and
# replace the package. A package that already carries the ID is left as it is.
stamp : String -> String -> String -> String -> String .
stamp path modelId archiveHash codeHash =
  sliced = String.join "/" (List.rev (List.drop 1 (List.rev (String.split 47 path))));
  key = "Metadata/slice_info.config";
  xml = entry path key;
  if modelIdOf xml == Ok modelId then (_ = unchanged sliced path archiveHash codeHash; digest path) else
    work = tempDir "coscad-stamp";
    staged = "{path}.stamp";
    _ = ran ["mkdir","-p","{work}/Metadata"];
    _ = ran ["cp","-p",path,staged];
    _ = X.put "{work}/{key}" (withModelId xml modelId);
    _ = ran ["sh","-c","cd \"$1\" && zip -q -X \"$2\" \"$3\"","package-stamp",work,staged,key];
    _ = ran ["unzip","-tq",staged];
    _ = check (entryHash staged "Metadata/plate_1.gcode" == codeHash) "G-code changed while stamping package";
    _ = check (modelIdOf (entry staged key) == Ok modelId) "Incorrect stamped model ID";
    _ = unchanged sliced path archiveHash codeHash;
    _ = ran ["mv","-f",staged,path];
    digest path.
fixed : Int -> F64 -> String .
fixed n x = N.fixed n x.
publish : String -> String -> J.Json -> String -> Unit .
publish root job report modelId =
  model = baseName root;
  path = "{root}/{textOf (field "package" report)}";
  sliced = "{root}/{job}/slice";
  archiveHash = textOf (field "package_sha256" report);
  codeHash = textOf (field "gcode_sha256" report);
  _ = check (digest path == archiveHash) "Package changed during verification";
  _ = check (digest "{sliced}/plate_1.gcode" == codeHash) "G-code changed during verification";
  _ = if List.has model hashed then checkInputs root job else Unit;
  stamped = stamp path modelId archiveHash codeHash;
  final = X.set "package_sha256" (J.JStr stamped) report;
  _ = writeJson "{root}/{job}/package-validation.json" final;
  num = fn k -> realOf (field k final);
  if model == "twin-boat-trials" then Unit
  else if has "longest_bridge_segment_mm" final then
    print "{job} {fixed 1 (num "estimated_hours")} h, {fixed 0 (num "estimated_grams")} g (solid {fixed 0 (num "solid_geometry_grams")} g), {X.compact (field "layers" final)} layers, bridge <= {fixed 1 (num "longest_bridge_segment_mm")} mm"
  else
    bounds = items (field "extrusion_bounds_xy_mm" final);
    lo = List.map realOf (items (bounds ! 0));
    hi = List.map realOf (items (bounds ! 1));
    print "{job} {fixed 1 (num "estimated_hours")} h, {fixed 0 (num "estimated_grams")} g (solid parts {fixed 0 (num "solid_parts_grams")} g), {X.compact (field "layers" final)} layers, plate x {fixed 0 (lo ! 0)}..{fixed 0 (hi ! 0)}, y {fixed 0 (lo ! 1)}..{fixed 0 (hi ! 1)}".

# ---------------------------------------------------------------- the index
# The index is read and rewritten in the same statement, so read it (and the reports written
# moments earlier) with readNow: a snapshot read of a file the statement replaces with
# different content conflicts at commit.
jsonNow : String -> J.Json .
jsonNow path = case J.parse (readNow path) of Ok j -> j | Err why -> error "{path}: {why}".
currentIndex : String -> String -> J.Json .
currentIndex root mode =
  index = "{root}/packages.json";
  reports = if mode == "merge" and exists index then jsonNow index else J.JObj [];
  case reports of J.JObj kvs -> reports | _ -> error "Expected a package index object".
updateIndex : String -> String -> List String -> Unit .
updateIndex root mode jobs =
  reports = X.update (currentIndex root mode) (List.map (fn job -> (job, jsonNow "{root}/{job}/package-validation.json")) jobs);
  _ = if baseName root == "twin-boat-trials" then print (X.indented 2 reports) else Unit;
  writeJson "{root}/packages.json" reports.
