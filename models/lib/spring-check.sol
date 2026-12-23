# Check extrusion coverage of a captive-spring spiral centreline.
# Both captive-spring-demo checkers call `run` with their own scale and directory.
#
#   C = use "../lib/spring-check".
#   C.check {model = "models/captive-spring-demo", marker = "check-spring.sol",
#          spiralX = 36.0, spiralR0 = 3.0, spiralGrow = 7.0, anchorX = 11.0,
#          anchorBore = 1.55, hubTestX = 39.0, anchorTestX = 23.2}
#
# Each extruding G-code move is a capsule: the segment buffered by half its
# line width plus 0.03 mm. A point is covered by a layer's union when it lies
# within the radius of some capsule; the hub and anchor eye are connected when
# their capsules join one union-find set, where two capsules are joined when
# their segments lie within the sum of their radii (sweep and prune on x
# within 2 mm bands of y).
# shapely, used before, drew the caps with 16 chords per quarter circle inside
# these exact capsules, so the two agree except within 0.001 mm of a boundary.
L = use "std/list".
O = use "std/order".
N = use "num".
R = use "root".

# Python float() accepts ".4", "-.8" and "1."; pad those before parsing.
pnum : String -> F64 .
pnum s =
  n = String.len s;
  c0 = String.at s 0;
  # (and/or evaluate both arguments, so guard the second index with if.)
  minusPoint = if and (c0 == 45) (n > 1) then String.at s 1 == 46 else False;
  t0 = if c0 == 46 then "0" + s else if minusPoint then "-0" + N.drop 1 s else s;
  t = if String.at s (n - 1) == 46 then t0 + "0" else t0;
  unwrap (Try.parseF64 t).

# Centre the plate's xy bounding box on the 256 mm bed, as the slicer did.
mid : List F64 -> F64 .
mid vs = (List.fold N.fmin (vs ! 0) vs + List.fold N.fmax (vs ! 0) vs) / 2.0.
plateOffset : String -> (F64, F64) .
plateOffset stl =
  verts = List.filter (fn ws -> case ws of w :: _ -> w == "vertex" | _ -> False) (List.map String.words (String.lines stl));
  xs = List.map (fn ws -> pnum (ws ! 1)) verts;
  ys = List.map (fn ws -> pnum (ws ! 2)) verts;
  (128.0 - mid xs, 128.0 - mid ys).

# Capsule: (xl, xh, yl, yh, x1, y1, x2, y2, r), its box grown by r.
capsule : F64 -> F64 -> F64 -> F64 -> F64 -> (F64, F64, F64, F64, F64, F64, F64, F64, F64) .
capsule x1 y1 x2 y2 r = (N.fmin x1 x2 - r, N.fmax x1 x2 + r, N.fmin y1 y2 - r, N.fmax y1 y2 + r, x1, y1, x2, y2, r).
moveFields : String -> (F64, F64, F64, F64) -> (F64, F64, F64, F64) .
moveFields code st = List.fold (fn acc w ->
    (a, b, c, e) = acc;
    k = String.at w 0;
    if k == 88 then (pnum (N.drop 1 w), b, c, e)
    else if k == 89 then (a, pnum (N.drop 1 w), c, e)
    else if k == 90 then (a, b, pnum (N.drop 1 w), e)
    else if k == 69 then (a, b, c, pnum (N.drop 1 w)) else acc) st (List.drop 1 (String.words code)).
gmove : String -> (F64, F64, F64, F64, List (Int, (F64, F64, F64, F64, F64, F64, F64, F64, F64))) -> (F64, F64, F64, F64, List (Int, (F64, F64, F64, F64, F64, F64, F64, F64, F64))) .
gmove line st =
  (x, y, z, width, segs) = st;
  if or (String.startsWith "G0 " line) (String.startsWith "G1 " line) then
    cut = String.indexOf ";" line;
    code = if cut < 0 then line else N.take cut line;
    (a, b, c, e) = moveFields code (x, y, z, 0.0);
    keep = and (e > 0.0) (and (or (a != x) (b != y)) (and (c >= 0.19) (c <= 1.21)));
    segs2 = if keep then (Num.round (c * 100.0), capsule x y a b (width / 2.0 + 0.03)) :: segs else segs;
    (a, b, c, width, segs2)
  else st.
# Extruding moves between z 0.19 and 1.21, as (layer z in hundredths, capsule).
extrusions : String -> List (Int, (F64, F64, F64, F64, F64, F64, F64, F64, F64)) .
extrusions gcode =
  (x, y, z, width, segs) = List.fold (fn st line ->
      (x, y, z, width, segs) = st;
      c0 = if String.len line > 2 then String.at line 0 else 0;
      if c0 == 71 then gmove line st else if c0 != 59 then st
      else if String.startsWith "; LINE_WIDTH:" line then (x, y, z, pnum (String.trim (String.split 58 line ! 1)), segs)
      else st) (0.0, 0.0, 0.0, 0.42, []) (String.lines gcode);
  segs.

# Squared distance from a point to a segment.
pointSeg2 : F64 -> F64 -> F64 -> F64 -> F64 -> F64 -> F64 .
pointSeg2 px py x1 y1 x2 y2 =
  dx = x2 - x1; dy = y2 - y1;
  t = N.clamp 0.0 1.0 (((px - x1) * dx + (py - y1) * dy) / (dx * dx + dy * dy));
  ex = px - (x1 + t * dx); ey = py - (y1 + t * dy);
  ex * ex + ey * ey.
covers : (F64, F64, F64, F64, F64, F64, F64, F64, F64) -> F64 -> F64 -> Bool .
covers c px py = (xl, xh, yl, yh, x1, y1, x2, y2, r) = c;
  if and (and (px >= xl) (px <= xh)) (and (py >= yl) (py <= yh)) then pointSeg2 px py x1 y1 x2 y2 <= r * r else False.
cross : F64 -> F64 -> F64 -> F64 -> F64 -> F64 -> F64 .
cross ax ay bx by cx cy = (bx - ax) * (cy - ay) - (by - ay) * (cx - ax).
# Within the sum of the radii: an endpoint near the other segment, else a crossing.
touches : (F64, F64, F64, F64, F64, F64, F64, F64, F64) -> (F64, F64, F64, F64, F64, F64, F64, F64, F64) -> Bool .
touches c d =
  (axl, axh, ayl, ayh, a1, b1, a2, b2, ar) = c;
  (bxl, bxh, byl, byh, c1, d1, c2, d2, br) = d;
  rr = (ar + br) * (ar + br);
  if pointSeg2 c1 d1 a1 b1 a2 b2 <= rr then True
  else if pointSeg2 c2 d2 a1 b1 a2 b2 <= rr then True
  else if pointSeg2 a1 b1 c1 d1 c2 d2 <= rr then True
  else if pointSeg2 a2 b2 c1 d1 c2 d2 <= rr then True
  else and (cross a1 b1 a2 b2 c1 d1 * cross a1 b1 a2 b2 c2 d2 < 0.0) (cross c1 d1 c2 d2 a1 b1 * cross c1 d1 c2 d2 a2 b2 < 0.0).

# Sweep entries (key, band, xl, xh, yl, yh, capsule, index): one per 2 mm
# band of y the capsule's box overlaps, sorted by band and then by the box's
# low x (the key folds both into one number for the sort).
bandMm = 2.0.
entryOrder : (F64, Int, F64, F64, F64, F64, (F64, F64, F64, F64, F64, F64, F64, F64, F64), Int) -> (F64, Int, F64, F64, F64, F64, (F64, F64, F64, F64, F64, F64, F64, F64, F64), Int) -> O.Ordering .
entryOrder e f = (k, b, xl, xh, yl, yh, c, i) = e; (k2, b2, xl2, xh2, yl2, yh2, c2, i2) = f; if k < k2 then O.Less else if k > k2 then O.Greater else O.Equal.

find : Int -> Vector 1 Int -> (Int, Vector 1 Int).
find i v = Sys.loop (i, v) (fn st ->
  (cur, vec) = st;
  (p, v1) = Vector.Lin.get cur vec;
  if p == cur then (False, (cur, v1)) else
    (gp, v2) = Vector.Lin.get p v1;
    (True, (gp, Vector.Lin.set cur gp v2))).
# Join capsule c (band b, box right edge xh, box rows yl..yh, set root ra)
# with every later entry in its band whose box starts before c's ends. The
# distance test is skipped when both are already in one set, which on a dense
# layer is most of the time; linking c's root under the other keeps ra current.
scan : Int -> F64 -> F64 -> F64 -> (F64, F64, F64, F64, F64, F64, F64, F64, F64) -> Int -> (rest : List (F64, Int, F64, F64, F64, F64, (F64, F64, F64, F64, F64, F64, F64, F64, F64), Int) | measure rest) -> Vector 1 Int -> Vector 1 Int.
scan b xh yl yh c ra rest v = case rest of
    [] -> v
  | e :: t ->
      (k2, b2, xl2, xh2, yl2, yh2, c2, j) = e;
      if or (b2 != b) (xl2 > xh) then v
      else if or (yl2 > yh) (yl > yh2) then scan b xh yl yh c ra t v
      else
        (rb, v2) = find j v;
        if ra == rb then scan b xh yl yh c ra t v2
        else if touches c c2 then scan b xh yl yh c rb t (Vector.Lin.set ra rb v2)
        else scan b xh yl yh c ra t v2.
sweep : (xs : List (F64, Int, F64, F64, F64, F64, (F64, F64, F64, F64, F64, F64, F64, F64, F64), Int) | measure xs) -> Vector 1 Int -> Vector 1 Int.
sweep xs v = case xs of
    [] -> v
  | h :: t -> (k, b, xl, xh, yl, yh, c, i) = h; (ra, v2) = find i v; sweep t (scan b xh yl yh c ra t v2).
firstCovering : F64 -> F64 -> List ((F64, F64, F64, F64, F64, F64, F64, F64, F64), Int) -> Int .
firstCovering px py indexed = List.fold (fn acc ci -> (c, i) = ci; if and (acc < 0) (covers c px py) then i else acc) (0 - 1) indexed.
# (List.concat is quadratic in the number of lists, so prepend instead.)
bandEntries : List (F64, Int, F64, F64, F64, F64, (F64, F64, F64, F64, F64, F64, F64, F64, F64), Int) -> ((F64, F64, F64, F64, F64, F64, F64, F64, F64), Int) -> List (F64, Int, F64, F64, F64, F64, (F64, F64, F64, F64, F64, F64, F64, F64, F64), Int) .
bandEntries acc ci = (c, i) = ci; (xl, xh, yl, yh, x1, y1, x2, y2, r) = c;
  List.fold (fn es b -> (F64.ofInt (b * 10000) + xl, b, xl, xh, yl, yh, c, i) :: es) acc (List.range (Num.floor (yl / bandMm)) (Num.floor (yh / bandMm))).
# Are the capsules under the two points in one connected piece of the union?
connectedAt : List (F64, F64, F64, F64, F64, F64, F64, F64, F64) -> F64 -> F64 -> F64 -> F64 -> Bool.
connectedAt caps ax ay bx by =
  n = List.len caps;
  indexed = List.zip caps (List.range 0 (n - 1));
  ia = firstCovering ax ay indexed;
  ib = firstCovering bx by indexed;
  if or (ia < 0) (ib < 0) then False else
    v = sweep (L.sortWith entryOrder (List.fold bandEntries [] indexed)) (Vector.Lin.fromList (List.range 0 (n - 1)));
    (ra, v2) = find ia v;
    (rb, v3) = find ib v2;
    _ = Vector.Lin.free v3;
    ra == rb.

# First capsule covering a point, trying the previous sample's capsule first.
firstHit : F64 -> F64 -> (cs : List (F64, F64, F64, F64, F64, F64, F64, F64, F64) | measure cs) -> List (F64, F64, F64, F64, F64, F64, F64, F64, F64).
firstHit px py cs = case cs of
    [] -> []
  | c :: t -> if covers c px py then [c] else firstHit px py t.

layerReport segs ox oy key g =
  caps = List.map (fn kc -> (k, c) = kc; c) (List.filter (fn kc -> (k, c) = kc; k == key) segs);
  cx = g.spiralX + ox;
  reach = g.spiralR0 + g.spiralGrow + 1.0;
  near = List.filter (fn c -> (xl, xh, yl, yh, x1, y1, x2, y2, r) = c;
      and (and (xl <= cx + reach) (xh >= cx - reach)) (and (yl <= oy + reach) (yh >= oy - reach))) caps;
  (tested, missing, last) = List.fold (fn st i ->
      (tested, missing, last) = st;
      t = (3.0 * N.pi * F64.ofInt i) / 1000.0; r = g.spiralR0 + (g.spiralGrow * F64.ofInt i) / 1000.0;
      # Anchor bore and perimeter transition.
      if N.hypot (r * N.cos t + g.anchorX) (r * N.sin t) < g.anchorBore then st else
        px = cx + r * N.cos t; py = oy + r * N.sin t;
        hit = if List.any (fn c -> covers c px py) last then last else firstHit px py near;
        (tested + 1, if List.len hit == 0 then missing + 1 else missing, hit)) (0, 0, []) (List.range 0 1000);
  connected = connectedAt caps (ox + g.hubTestX) oy (ox + g.anchorTestX) oy;
  z = F64.ofInt key / 100.0;
  _ = if connected then Unit else error "AssertionError: {N.repr z}";
  (z, connected, tested, missing).

entryJson : (F64, Bool, Int, Int) -> String .
entryJson e = (z, connected, tested, missing) = e;
  "  \{\n    \"layer_z_mm\": " + N.repr z + ",\n    \"hub_to_anchor_connected\": " + (if connected then "true" else "false")
  + ",\n    \"centreline_samples\": " + str tested + ",\n    \"uncovered_samples\": " + str missing + "\n  \}".

check g =
  root = R.modelDir g.model g.marker;
  (ox, oy) = plateOffset (readPath "{root}/plate.stl");
  segs = extrusions (readPath "{root}/a1-wing-right/slice/plate_1.gcode");
  report = List.map (fn key -> layerReport segs ox oy key g) [20, 40, 60, 80, 100, 120];
  text = "[\n" + String.join ",\n" (List.map entryJson report) + "\n]";
  _ = print text;
  _ = writePath "{root}/spiral-coverage.json" text;
  # Like the Python original, keep the report even when the check fails.
  if List.all (fn e -> (z, c, t, m) = e; m == 0) report then Unit
  else _ = unwrap (IO.stderrText "AssertionError: uncovered centreline samples\n"); Script.exit 1.
