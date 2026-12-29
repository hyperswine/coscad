# Toolpath checks for the globe builds (2026-12-06), in place of the deleted verify_toolpaths.py
# (A1 globe), p1s/verify_toolpaths.py, v2-threaded/verify_toolpaths.py and support_roots.py.
# Writes toolpath-validation.json in their format.
#
#   sol toolpaths.sol DIR a1        DIR is the A1 model directory (slice/globe-a1.gcode.3mf)
#   sol toolpaths.sol DIR p1s       DIR is p1s (slice/globe-p1s.gcode.3mf)
#   sol toolpaths.sol DIR threaded  DIR is v2-threaded (slice/globe-v2-p1s.gcode.3mf)
#
# The G-code is read out of the sliced package (`unzip -p`, Metadata/plate_1.gcode); when the
# slicer's loose slice/plate_1.gcode is there too it must be the same file. Every extruding
# move after the first layer change (G1 lines and G2/G3 arcs, sampled every 0.05 mm as numpy's
# linspace sampled them; Custom moves skipped) is measured by its radial distance from the
# globe's axis, widened by half the line width:
#   - support: no support inside 5.35 mm of the axis at or below the top bearing (the moving
#     bearing region), at least one support segment in the blocker's height band;
#   - bearing gap: no model path crossing the gap between 2.6 and 3.0 mm in the mid band;
#   - the first rotor layer starts within 0.4 mm of the rotor's lowest point.
# The axis is the bed centre on the A1; on the P1S it is moved by the machine's extruder offset
# (presets/machine.json), and the threaded globe's gimbal sits at its layout centre
# (design.json). threaded also checks the slicer settings the plan relies on (bed-only tree
# supports, six walls), keeps support out of the threaded socket and away from the base's male
# thread, and follows every support component down to the bed on a 0.5 mm raster (support_roots:
# a component must lie within 1 mm of support in one of the three layers below it, unless it
# starts on the bed), then records passed and the G-code's SHA-256.
#
# Each move's nearest and farthest samples are found from the geometry (the nearest point of a
# line, the angles of an arc that face the axis) and those samples alone are evaluated; support
# raster checks sample every point. Words are read as Bambu Studio writes them, one axis letter
# and its number to a word. Sines, cosines and arctangents are Sol's, within an ulp of libm,
# so a recorded distance can differ in its last digit.
#
# Not ported: toolpath-check.png (matplotlib); the tracked images stay as they were.
J = use "std/jsondoc".
L = use "std/list".
O = use "std/order".
P = use "sol/lib/proc".
D = use "sol/lib/digest".
N = use "../lib/num".
Py = use "pyjson".
W = use "workflow".

twoPi = 6.283185307179586.
cells = 520.
plane = 270400.
fmin : F64 -> F64 -> F64 .
fmin a b = N.fmin a b.
fmax : F64 -> F64 -> F64 .
fmax a b = N.fmax a b.
ceil : F64 -> Int .
ceil x = 0 - Num.floor (0.0 - x).
real : F64 -> J.Json .
real x = J.JReal (N.repr x).
# Python's round(x, 3): the exact value rounded half to even, then the nearest double.
round3 : F64 -> F64 .
round3 x = k = F64.ofInt (N.roundScaled 3 (N.abs x)) / 1000.0; if x < 0.0 then 0.0 - k else k.
# Python's x % m for |x| < 2m, m > 0 (fmod, then the divisor's sign).
pymod : F64 -> F64 -> F64 .
pymod x m =
  f = if x >= m then x - m else if x <= 0.0 - m then x + m else x;
  if f < 0.0 then f + m else if f > 0.0 then f else 0.0.

# ---------------------------------------------------------------- G-code words
# A command's axis words; Python's dict keeps the last of a letter.
noWords = {x = None, y = None, z = None, i = None, j = None, e = None}.
# The regular expression -?\d*\.?\d+ at the start of s: the end of the match, or -1.
digitsEnd : String -> Int -> (rem : Int | measure rem) -> Int .
digitsEnd s k rem | rem <= 0 = k.
digitsEnd s k rem = if k < String.len s and String.at s k >= 48 and String.at s k <= 57 then digitsEnd s (k + 1) (rem - 1) else k.
numberEnd : String -> Int .
numberEnd s =
  n = String.len s;
  k0 = if n > 0 and String.at s 0 == 45 then 1 else 0;
  k1 = digitsEnd s k0 (n - k0);
  if k1 < n and String.at s k1 == 46 and digitsEnd s (k1 + 1) (n - k1 - 1) > k1 + 1 then digitsEnd s (k1 + 1) (n - k1 - 1)
  else if k1 > k0 then k1 else 0 - 1.
setWord : {x : Option F64, y : Option F64, z : Option F64, i : Option F64, j : Option F64, e : Option F64} -> Int -> F64 -> {x : Option F64, y : Option F64, z : Option F64, i : Option F64, j : Option F64, e : Option F64} .
setWord v c f = if c == 88 then { v | x = Some f } else if c == 89 then { v | y = Some f } else if c == 90 then { v | z = Some f }
  else if c == 73 then { v | i = Some f } else if c == 74 then { v | j = Some f } else { v | e = Some f }.
isAxis : Int -> Bool .
isAxis c = c == 88 or c == 89 or c == 90 or c == 73 or c == 74 or c == 69.
word : {x : Option F64, y : Option F64, z : Option F64, i : Option F64, j : Option F64, e : Option F64} -> String -> {x : Option F64, y : Option F64, z : Option F64, i : Option F64, j : Option F64, e : Option F64} .
word v w =
  n = String.len w;
  if n < 2 or not (isAxis (String.at w 0)) then v else
  rest = String.slice w 1 n;
  stop = numberEnd rest;
  if stop < 0 then v else
  case Try.parseF64 (String.slice rest 0 stop) of Ok f -> setWord v (String.at w 0) f | Err why -> v.
eWord v = v.e.
getOr : F64 -> Option F64 -> F64 .
getOr d o = case o of Some f -> f | None -> d.
# The text after "KEY:" up to the next colon, as line.split(':')[1].
afterColon : String -> String .
afterColon line = rest = String.slice line (String.indexOf ":" line + 1) (String.len line);
  stop = String.indexOf ":" rest; if stop < 0 then rest else String.slice rest 0 stop.
number : String -> F64 .
number text = case Try.parseF64 (String.trim text) of Ok f -> f | Err why -> error "toolpaths.sol: not a number: {text}".

# ---------------------------------------------------------------- one move's samples
# max(2, ceil(length / 0.05) + 1) samples.
samplesFor : F64 -> Int .
samplesFor len = k = ceil (len / 0.05) + 1; if k > 2 then k else 2.
# numpy.linspace(start, stop, n)[i].
spaced : F64 -> F64 -> Int -> Int -> F64 .
spaced start stop n i = if i == n - 1 then stop else F64.ofInt i * ((stop - start) / F64.ofInt (n - 1)) + start.
# A move: line (x0, y0) -> (x1, y1), or an arc about (cx, cy) of radius r from angle a to a + delta.
pointAt : {arc : Bool, x0 : F64, y0 : F64, x1 : F64, y1 : F64, cx : F64, cy : F64, r : F64, a : F64, stop : F64, n : Int} -> Int -> (F64, F64) .
pointAt s i = if s.arc then arcPoint s.cx s.cy s.r (spaced s.a s.stop s.n i) else (spaced s.x0 s.x1 s.n i, spaced s.y0 s.y1 s.n i).
arcPoint : F64 -> F64 -> F64 -> F64 -> (F64, F64) .
arcPoint cx cy r t = (cx + r * Num.cos t, cy + r * Num.sin t).
radiusAt : F64 -> F64 -> (F64, F64) -> F64 .
radiusAt ox oy p = (px, py) = p; dx = px - ox; dy = py - oy; Num.sqrt (dx * dx + dy * dy).
window : Int -> F64 -> List Int .
window n k = if k < 0.0 - 2.0 or k > F64.ofInt (n + 1) then [] else
  f = Num.floor k; List.filter (fn i -> i >= 0 and i < n) [f - 1, f, f + 1, f + 2].
# The sample indices that can hold the nearest and farthest point from (ox, oy).
candidates : {arc : Bool, x0 : F64, y0 : F64, x1 : F64, y1 : F64, cx : F64, cy : F64, r : F64, a : F64, stop : F64, n : Int} -> F64 -> F64 -> List Int .
candidates s ox oy =
  n = s.n;
  ends = [0, n - 1];
  if n <= 16 then List.range 0 (n - 1)
  else if s.arc then
    dx = s.cx - ox; dy = s.cy - oy;
    step = (s.stop - s.a) / F64.ofInt (n - 1);
    # Nearly concentric: every sample is about as far as the next.
    if Num.sqrt (dx * dx + dy * dy) < 0.000001 or step == 0.0 then List.range 0 (n - 1) else
    phi = Num.atan2 dy dx;
    near = List.fold (fn acc tau -> acc + List.fold (fn acc2 m -> acc2 + window n ((tau + twoPi * F64.ofInt m - s.a) / step)) [] [0 - 2, 0 - 1, 0, 1, 2]) [] [phi, phi + 3.141592653589793];
    ends + near
  else
    ux = s.x1 - s.x0; uy = s.y1 - s.y0;
    t = ((ox - s.x0) * ux + (oy - s.y0) * uy) / (ux * ux + uy * uy);
    ends + window n (fmin 1.0 (fmax 0.0 t) * F64.ofInt (n - 1)).
# (nearest, farthest) radius of the move's samples from (ox, oy).
extent : {arc : Bool, x0 : F64, y0 : F64, x1 : F64, y1 : F64, cx : F64, cy : F64, r : F64, a : F64, stop : F64, n : Int} -> F64 -> F64 -> (F64, F64) .
extent s ox oy =
  rs = List.map (fn i -> radiusAt ox oy (pointAt s i)) (candidates s ox oy);
  (List.fold fmin (rs ! 0) rs, List.fold fmax (rs ! 0) rs).
extentOf : F64 -> F64 -> List (F64, F64) -> (F64, F64) .
extentOf ox oy pts = rs = List.map (radiusAt ox oy) pts; (List.fold fmin (rs ! 0) rs, List.fold fmax (rs ! 0) rs).

# ---------------------------------------------------------------- support roots (threaded)
# One vector, four planes of the 520 x 520 raster: marked this layer, in this layer's mask (the
# marks dilated 3 x 3), visited while labelling, and the last layer whose mask held the cell.
marks = 0.
masks = 270400.
seen = 540800.
lastMask = 811200.
around3 = [(0 - 1, 0 - 1), (0 - 1, 0), (0 - 1, 1), (0, 0 - 1), (0, 0), (0, 1), (1, 0 - 1), (1, 0), (1, 1)].
around5 = List.fold (fn acc dx -> acc + List.map (fn dy -> (dx, dy)) [0 - 2, 0 - 1, 0, 1, 2]) [] [0 - 2, 0 - 1, 0, 1, 2].
neighbour : Int -> (Int, Int) -> Int .
neighbour cell d = (dx, dy) = d; ix = cell / cells + dx; iy = cell % cells + dy;
  if ix < 0 or ix >= cells or iy < 0 or iy >= cells then 0 - 1 else ix * cells + iy.
# Mark the samples of one support move in the current layer.
markPoints : Int -> (List Int, Vector 1 Int) -> List (F64, F64) -> (List Int, Vector 1 Int) .
markPoints layer state pts =
  (marked0, vec0) = state;
  (out, last, vec) = List.fold (fn acc p -> (marked, prev, v) = acc; (px, py) = p;
      ix = Num.round (px / 0.5); iy = Num.round (py / 0.5);
      _ = if ix < 0 or ix >= cells or iy < 0 or iy >= cells then error "toolpaths.sol: support leaves the nominal P1S bed at {F64.str px}, {F64.str py}" else Unit;
      cell = ix * cells + iy;
      if cell == prev then (marked, prev, v) else
      (stamp, v1) = Vector.Lin.get (marks + cell) v;
      if stamp == layer then (marked, cell, v1) else (cell :: marked, cell, Vector.Lin.set (marks + cell) layer v1))
    (marked0, 0 - 1, vec0) pts;
  (out, vec).
fstOf p = (a, b) = p; a.
sndOf p = (a, b) = p; b.
# The mask: every marked cell's 3 x 3 neighbourhood, once each.
dilate : Int -> List Int -> Vector 1 Int -> (List Int, Vector 1 Int) .
dilate layer marked vec = List.fold (fn acc cell -> List.fold (fn acc2 d -> (out, v) = acc2; c = neighbour cell d;
    if c < 0 then (out, v) else
    (stamp, v1) = Vector.Lin.get (masks + c) v;
    if stamp == layer then (out, v1) else (c :: out, Vector.Lin.set (masks + c) layer v1)) acc around3) ([], vec) marked.
# The 8-connected component of the mask cells on `stack`, all marked seen.
fill : Int -> List Int -> List Int -> Vector 1 Int -> (List Int, Vector 1 Int) .
fill layer stack0 comp0 vec0 =
  (_, comp, vec) = Sys.loop (stack0, comp0, vec0) (fn st ->
    (stack, comp, vec) = st;
    case stack of
        [] -> (False, ([], comp, vec))
      | cell :: rest ->
          (next, v2) = List.fold (fn acc d -> (s, v) = acc; c = neighbour cell d;
              if c < 0 then (s, v) else
              (inMask, v1) = Vector.Lin.get (masks + c) v;
              if inMask != layer then (s, v1) else
              (was, v3) = Vector.Lin.get (seen + c) v1;
              if was == layer then (s, v3) else (c :: s, Vector.Lin.set (seen + c) layer v3)) (rest, vec) around3;
          (True, (next, cell :: comp, v2)));
  (comp, vec).
# Some cell of the component lies within 2 cells of a mask of the three layers below.
touchesBelow : Int -> (comp : List Int | measure comp) -> Vector 1 Int -> (Bool, Vector 1 Int) .
touchesBelow layer comp vec = case comp of
    [] -> (False, vec)
  | cell :: rest ->
      (hit, v2) = List.fold (fn acc d -> (found, v) = acc; c = neighbour cell d;
          if found or c < 0 then (found, v) else
          (stamp, v1) = Vector.Lin.get (lastMask + c) v;
          (stamp >= layer - 3, v1)) (False, vec) around5;
      if hit then (True, v2) else touchesBelow layer rest v2.
anomalyJson : (Int, F64, F64, F64, Int) -> J.Json .
anomalyJson a = (first, z, mx, my, pixels) = a;
  J.JObj [("z_mm", real z), ("xy_mm", J.JArr [real mx, real my]), ("pixels", J.JNum pixels)].
# Close the current layer (support_roots.finish_layer).
finishLayer : {layer : Int, height : F64, started : Bool, marked : List Int, layers : Int, components : Int, bed : Int, anomalies : List (Int, F64, F64, F64, Int)} -> Vector 1 Int -> ({layer : Int, height : F64, started : Bool, marked : List Int, layers : Int, components : Int, bed : Int, anomalies : List (Int, F64, F64, F64, Int)}, Vector 1 Int) .
finishLayer rs vec =
  layer = rs.layer;
  (mask, v1) = dilate layer rs.marked vec;
  # label the mask: (components, anomalies found, vector)
  (count, found, v2) = List.fold (fn acc cell -> (k, bad, v) = acc;
      (was, va) = Vector.Lin.get (seen + cell) v;
      if was == layer then (k, bad, va) else
      (comp, vb) = fill layer [cell] [] (Vector.Lin.set (seen + cell) layer va);
      if rs.height <= 0.21 then (k + 1, bad, vb) else
      (ok, vc) = touchesBelow layer comp vb;
      if ok then (k + 1, bad, vc) else
      pixels = List.len comp;
      sx = List.fold (fn s c -> s + c / cells) 0 comp; sy = List.fold (fn s c -> s + c % cells) 0 comp;
      first = List.fold (fn m c -> if c < m then c else m) (comp ! 0) comp;
      (k + 1, (first, rs.height, F64.ofInt sx / F64.ofInt pixels * 0.5, F64.ofInt sy / F64.ofInt pixels * 0.5, pixels) :: bad, vc))
    (0, [], v1) mask;
  v3 = List.fold (fn v c -> Vector.Lin.set (lastMask + c) layer v) v2 mask;
  ordered = L.sortBy O.int (fn a -> (first, z, mx, my, p) = a; first) found;
  ({ rs | layer = layer + 1, marked = [], layers = rs.layers + (if count > 0 then 1 else 0), components = rs.components + count,
     bed = rs.bed + (if count > 0 and rs.height <= 0.21 then count else 0), anomalies = rs.anomalies + ordered }, v3).
rootsReport : {layer : Int, height : F64, started : Bool, marked : List Int, layers : Int, components : Int, bed : Int, anomalies : List (Int, F64, F64, F64, Int)} -> J.Json .
rootsReport rs = J.JObj [("raster_mm", J.JReal "0.5"), ("lateral_allowance_mm", J.JNum 1), ("previous_layers_considered", J.JNum 3),
  ("support_layers", J.JNum rs.layers), ("support_components_checked", J.JNum rs.components), ("bed_components", J.JNum rs.bed),
  ("components_without_prior_support", J.JArr (List.map anomalyJson rs.anomalies)),
  ("limitation", J.JStr "Sampled continuity, not exact extrusion topology or physical support strength")].

# ---------------------------------------------------------------- the pass over the G-code
startMachine = {x = 0.0, y = 0.0, z = 0.0, e = 0.0, height = 0.0, width = 0.42, feature = "", support = False, active = False, absolute = True, relE = True}.
startResults = {count = 0, smin = 1000000000.0, near = [], gaps = [], first = 0.0, hasFirst = False, layers = [], socket = [], base = [],
  buildPlate = "", supportType = "", walls = ""}.
startRoots = {layer = 1, height = 0.0, started = False, marked = [], layers = 0, components = 0, bed = 0, anomalies = []}.

# Add a feature to the near-start layer at key k (insertion order kept, each feature once).
addLayer : F64 -> String -> List (F64, List String) -> List (F64, List String) .
addLayer k f layers =
  if List.any (fn kv -> (key, fs) = kv; key == k) layers then
    List.map (fn kv -> (key, fs) = kv; if key == k and not (List.has f fs) then (key, fs + [f]) else (key, fs)) layers
  else layers + [(k, [f])].

# One extruding move: the checks, and (threaded) the support raster.
extrude cfg m r rs vec s =
  h = m.height; w2 = m.width / 2.0;
  (cx0, cy0) = cfg.center;
  sampled = cfg.roots and m.support;
  pts = if sampled then List.map (pointAt s) (List.range 0 (s.n - 1)) else [];
  (near, far) = if sampled then extentOf cx0 cy0 pts else extent s cx0 cy0;
  lo = near - w2; hi = far + w2;
  (marked, vec2) = if sampled then markPoints rs.layer (rs.marked, vec) pts else (rs.marked, vec);
  socketR = if h <= 13.0 then 13.1 else fmax 0.0 (25.4 - h);
  (bx, by) = cfg.base;
  baseNear = if sampled and h >= 7.0 and h <= 20.0 then fstOf (extentOf bx by pts) else 1000000000.0;
  inBand = m.support and h >= cfg.supportLo and h <= cfg.supportHi;
  r2 = { r |
    count = if inBand then r.count + 1 else r.count,
    smin = if inBand then fmin r.smin lo else r.smin,
    near = if inBand and lo < 5.35 then (h, m.feature, round3 lo, round3 hi) :: r.near else r.near,
    gaps = if h >= cfg.gapLo and h <= cfg.gapHi and not m.support and lo < 3.0 and hi > 2.6 then (h, m.feature, lo, hi) :: r.gaps else r.gaps,
    first = if not r.hasFirst and not m.support and h >= cfg.rotorZ and lo > 5.0 and lo < 10.0 and hi < 15.0 then h else r.first,
    hasFirst = r.hasFirst or (not m.support and h >= cfg.rotorZ and lo > 5.0 and lo < 10.0 and hi < 15.0),
    layers = if h >= cfg.layerLo and h <= cfg.layerHi then addLayer (round3 h) m.feature r.layers else r.layers,
    socket = if sampled and h <= 25.4 and lo < socketR then (h, lo) :: r.socket else r.socket,
    base = if sampled and h >= 7.0 and h <= 20.0 and baseNear - w2 < 13.0 then (h, baseNear) :: r.base else r.base };
  (r2, { rs | marked = marked }, vec2).

move cfg m r rs vec cmd v =
  nx = if m.absolute then getOr m.x v.x else m.x + getOr 0.0 v.x;
  ny = if m.absolute then getOr m.y v.y else m.y + getOr 0.0 v.y;
  nz = if m.absolute then getOr m.z v.z else m.z + getOr 0.0 v.z;
  de = if m.relE then getOr 0.0 v.e else getOr m.e v.e - m.e;
  e2 = getOr m.e v.e;
  m2 = { m | x = nx, y = ny, z = nz, e = e2 };
  if not (m.active and de > 0.0 and (nx != m.x or ny != m.y) and m.feature != "Custom") then (m2, r, rs, vec) else
  arc = cmd == "G2" or cmd == "G3";
  cx = m.x + getOr 0.0 v.i; cy = m.y + getOr 0.0 v.j;
  ddx = m.x - cx; ddy = m.y - cy;
  radius = Num.sqrt (ddx * ddx + ddy * ddy);
  a = Num.atan2 (m.y - cy) (m.x - cx); b = Num.atan2 (ny - cy) (nx - cx);
  delta = if cmd == "G3" then pymod (b - a) twoPi else 0.0 - pymod (a - b) twoPi;
  lx = nx - m.x; ly = ny - m.y;
  n = if arc then samplesFor (N.abs delta * fmax radius 1.0) else samplesFor (Num.sqrt (lx * lx + ly * ly));
  s = {arc = arc, x0 = m.x, y0 = m.y, x1 = nx, y1 = ny, cx = cx, cy = cy, r = radius, a = a, stop = a + delta, n = n};
  (r2, rs2, vec2) = extrude cfg m r rs vec s;
  (m2, r2, rs2, vec2).

# A comment line: layer changes, heights (each closes a support raster layer), features,
# widths and, for threaded, the settings block's "; key = value" lines.
comment cfg m r rs vec line =
  if String.startsWith "; CHANGE_LAYER" line then ({ m | active = True }, r, rs, vec)
  else if String.startsWith "; Z_HEIGHT:" line then
    h = number (afterColon line);
    (rs2, vec2) = if cfg.roots and rs.started then finishLayer rs vec else (rs, vec);
    ({ m | height = h }, r, { rs2 | height = h, started = True }, vec2)
  else if String.startsWith "; FEATURE:" line then
    f = String.trim (afterColon line);
    ({ m | feature = f, support = String.startsWith "Support" f }, r, rs, vec)
  else if String.startsWith "; LINE_WIDTH:" line then ({ m | width = number (afterColon line) }, r, rs, vec)
  else if cfg.roots and String.startsWith "; " line and String.contains " = " line then
    at = String.indexOf " = " line;
    key = String.slice line 2 at; value = String.slice line (at + 3) (String.len line);
    r2 = if key == "support_on_build_plate_only" then { r | buildPlate = value }
      else if key == "support_type" then { r | supportType = value }
      else if key == "wall_loops" then { r | walls = value } else r;
    (m, r2, rs, vec)
  else (m, r, rs, vec).

command cfg m r rs vec line =
  cut = String.indexOf ";" line;
  code = String.trim (if cut >= 0 then String.slice line 0 cut else line);
  words = List.filter (fn w -> w != "") (String.split 32 code);
  case words of
      [] -> (m, r, rs, vec)
    | cmd :: rest ->
        if cmd == "G90" then ({ m | absolute = True }, r, rs, vec)
        else if cmd == "G91" then ({ m | absolute = False }, r, rs, vec)
        else if cmd == "M83" then ({ m | relE = True }, r, rs, vec)
        else if cmd == "M82" then ({ m | relE = False }, r, rs, vec)
        else if cmd == "G92" then ({ m | e = getOr m.e (eWord (List.fold word noWords rest)) }, r, rs, vec)
        else if cmd == "G0" or cmd == "G1" or cmd == "G2" or cmd == "G3" then move cfg m r rs vec cmd (List.fold word noWords rest)
        else (m, r, rs, vec).

step cfg acc line =
  (m, r, rs, vec) = acc;
  if String.len line == 0 then (m, r, rs, vec) else
  c = String.at line 0;
  if c == 59 then comment cfg m r rs vec line
  else if c == 71 or c == 77 or c == 32 or c == 9 then command cfg m r rs vec line
  else (m, r, rs, vec).

# ---------------------------------------------------------------- report
jnum : J.Json -> F64 .
jnum v = case v of J.JNum n -> F64.ofInt n | J.JReal t -> number t | _ -> error "toolpaths.sol: expected a number".
# extruder_offset[0], "XxY".
extruderOffset : String -> List F64 .
extruderOffset dir =
  machine = unwrap (J.parse (readPath "{dir}/presets/machine.json"));
  case J.get "extruder_offset" machine of
      Ok (J.JArr (J.JStr first :: more)) -> List.map number (String.split 120 first)
    | _ -> error "toolpaths.sol: {dir}/presets/machine.json has no extruder_offset".
layoutCentre : String -> String -> List F64 -> (F64, F64) .
layoutCentre dir part offset =
  design = unwrap (J.parse (readPath "{dir}/design.json"));
  case J.path ["layout_centers_mm", part] design of
      Ok (J.JArr [px, py]) -> (jnum px - (offset ! 0), jnum py - (offset ! 1))
    | _ -> error "toolpaths.sol: {dir}/design.json has no layout centre for {part}".
config dir mode =
  a1 = {package = "globe-a1.gcode.3mf", center = (128.0, 128.0), base = (0.0, 0.0), offset = [0.0, 0.0],
    supportLo = 20.5, supportHi = 89.5, gapLo = 40.0, gapHi = 70.0, rotorZ = 23.2, layerLo = 22.7, layerHi = 23.5,
    bearingMax = 86.6, rotorMax = 23.6, roots = False};
  if mode == "a1" then a1
  else if mode == "p1s" then
    offset = extruderOffset dir;
    { a1 | package = "globe-p1s.gcode.3mf", offset = offset, center = (128.0 - (offset ! 0), 128.0 - (offset ! 1)) }
  else if mode == "threaded" then
    offset = extruderOffset dir;
    { a1 | package = "globe-v2-p1s.gcode.3mf", offset = offset, center = layoutCentre dir "gimbal" offset, base = layoutCentre dir "base" offset,
      supportLo = 30.5, supportHi = 99.5, gapLo = 50.0, gapHi = 80.0, rotorZ = 33.2, layerLo = 32.7, layerHi = 33.5,
      bearingMax = 96.6, rotorMax = 33.6, roots = True }
  else error "usage: toolpaths.sol DIR a1|p1s|threaded".

nearJson : (F64, String, F64, F64) -> J.Json .
nearJson q = (h, f, lo, hi) = q; J.JArr [real h, J.JStr f, real lo, real hi].
pairJson : (F64, F64) -> J.Json .
pairJson p = (a, b) = p; J.JArr [real a, real b].
# The first k by rounded nearest radius, ties in the order found (Python's stable sort).
closest : Int -> List (F64, String, F64, F64) -> List (F64, String, F64, F64) .
closest k qs =
  indexed = List.zip (List.range 0 (List.len qs - 1)) qs;
  better = fn a b -> (ia, qa) = a; (ib, qb) = b; (ha, fa, la, xa) = qa; (hb, fb, lb, xb) = qb; la < lb or (la == lb and ia < ib);
  picked = List.fold (fn acc n -> rest = List.filter (fn c -> (i, q) = c; not (List.has i (List.map fstOf acc))) indexed;
      case rest of [] -> acc | c :: cs -> acc + [List.fold (fn best x -> if better x best then x else best) c cs]) [] (List.range 1 k);
  List.map sndOf picked.
# Distinct values, ascending.
ascending : List F64 -> List F64 .
ascending xs = List.fold (fn sorted x -> if List.any (fn y -> y == x) sorted then sorted
    else List.filter (fn y -> y < x) sorted + [x] + List.filter (fn y -> y > x) sorted) [] xs.
isEmpty : List a -> Bool .
isEmpty xs = case xs of [] -> True | _ -> False.
fle : F64 -> F64 -> Bool .
fle a b = a <= b.
flt : F64 -> F64 -> Bool .
flt a b = a < b.
fail : String -> Unit .
fail why = error "toolpaths.sol: {why}".

# Report the first violation. Later scans run only after earlier checks pass.
supportCheck ok why = if ok then Ok Unit else Err why.

checkAll cfg r rs =
  near = List.rev r.near;
  checks = supportCheck (r.count > 0) "no support segment in the blocker height band"
    |>? (fn _ -> supportCheck (not cfg.roots or rs.bed != 0) "no support component starts on the bed")
    |>? (fn _ -> supportCheck (not cfg.roots or isEmpty rs.anomalies) "a sampled support component has no connection toward the bed")
    |>? (fn _ -> supportCheck (not (List.any (fn q -> (h, f, lo, hi) = q; fle h cfg.bearingMax) near)) "support intrudes into the moving bearing region")
    |>? (fn _ -> case List.rev r.gaps of
          [] -> Ok Unit
        | (h, f, lo, hi) :: more -> Err "{List.len r.gaps} model paths cross the bearing gap, first at Z {F64.str h} ({f})")
    |>? (fn _ -> supportCheck (r.hasFirst and flt r.first cfg.rotorMax) "the first rotor layer is missing or above Z {F64.str cfg.rotorMax}");
  case checks of Ok _ -> Unit | Err why -> fail why.

run : String -> String -> Unit .
run dir mode =
  cfg = config dir mode;
  package = "{dir}/slice/{cfg.package}";
  scratch = tempDir "globe-gcode";
  gcode = "{scratch}/plate_1.gcode";
  extract = PipelineSpec [P.spec ["unzip", "-p", package, "Metadata/plate_1.gcode"]] (PipeBytes (Bytes.empty Unit)) (PipeFileNew gcode) PipeOutputInherit 0 PipeFail;
  _ = case Proc.pipeline extract of Ok (PipelineResult 0 _ _ _) -> Unit | other -> fail "could not read Metadata/plate_1.gcode from {package}: {other}";
  sha = case D.sha256File gcode of Ok h -> h | Err why -> fail "{gcode}: {why}" >> "";
  loose = "{dir}/slice/plate_1.gcode";
  _ = if exists loose then (case D.sha256File loose of Ok h -> (if h == sha then Unit else fail "{loose} is not the G-code inside {package}") | Err why -> fail "{loose}: {why}") else Unit;
  vec0 = if cfg.roots then Vector.Lin.fromList (List.map (fn i -> if i >= lastMask then 0 - 100 else 0) (List.range 0 (4 * plane - 1))) else Vector.Lin.fromList [0];
  (m, r, rs, vec) = List.fold (step cfg) (startMachine, startResults, startRoots, vec0) (String.lines (readPath gcode));
  (roots, vecF) = if cfg.roots and rs.started then finishLayer rs vec else (rs, vec);
  Vector.Lin.free vecF;
  near = List.rev r.near;
  (ox, oy) = cfg.center;
  where = [("machine_extruder_offset_mm", J.JArr (List.map real cfg.offset)), ("toolpath_center_mm", J.JArr [real ox, real oy])];
  common = [("support_segments_checked", J.JNum r.count),
    ("minimum_support_footprint_radius_mm_in_blocker_height", real r.smin),
    ("bearing_gap_crossing_segments", J.JNum (List.len r.gaps)),
    ("inspected_lower_rotor_layer_z_mm", if r.hasFirst then real r.first else J.JNull),
    ("near_start_layers", J.JObj (List.map (fn kv -> (k, fs) = kv; (N.repr k, J.JArr (List.map J.JStr (L.sortBy O.string (fn s -> s) fs)))) r.layers)),
    ("arc_sampling_mm", J.JReal "0.05"),
    ("near_support_layers", J.JArr (List.map real (ascending (List.map (fn q -> (h, f, lo, hi) = q; h) near)))),
    ("closest_support", J.JArr (List.map nearJson (closest 8 near)))];
  bearing = [("bearing_region_support", J.JArr (List.map nearJson (List.filter (fn q -> (h, f, lo, hi) = q; fle h cfg.bearingMax) near)))];
  if mode == "threaded" then
    _ = if r.buildPlate == "1" then Unit else fail "support_on_build_plate_only is {r.buildPlate}, not 1";
    _ = if r.supportType == "tree(auto)" then Unit else fail "support_type is {r.supportType}, not tree(auto)";
    _ = if r.walls == "6" then Unit else fail "wall_loops is {r.walls}, not 6";
    _ = if isEmpty r.socket then Unit else fail "{List.len r.socket} support segments inside the threaded socket";
    _ = if isEmpty r.base then Unit else fail "{List.len r.base} support segments at the base's male thread";
    checkAll cfg r roots;
    report = J.JObj ([("support_roots", rootsReport roots), ("effective_support_on_build_plate_only", J.JStr r.buildPlate),
      ("effective_wall_loops", J.JStr r.walls), ("socket_support_intrusions", J.JArr (List.map pairJson (List.rev r.socket))),
      ("male_thread_support_intrusions", J.JArr (List.map pairJson (List.rev r.base)))] + where + common + bearing +
      [("passed", J.JBool True), ("gcode_sha256", J.JStr sha)]);
    text = Py.indented 2 report;
    writeNow "{dir}/toolpath-validation.json" (text + "\n");
    print text
  else
    # The A1 and P1S checks wrote their report before asserting, as here.
    report = J.JObj (if mode == "p1s" then where + common + bearing else common);
    text = Py.indented 2 report;
    writeNow "{dir}/toolpath-validation.json" (text + "\n") >>
    print text >>
    checkAll cfg r roots.

>! case args Unit of
    [dir, mode] -> run dir mode
  | _ -> error "usage: toolpaths.sol DIR a1|p1s|threaded".
