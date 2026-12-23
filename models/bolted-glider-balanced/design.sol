# Zero-ballast bolted glider revision. Generates CoScad, never contacts printers.
# Five parts: swept wing panels, fuselage, ribbed stabilizer and lightweight fin.
# Four steel M5x12 wing screws/nuts and two steel M3x10 tail screws/nuts.
# Wing incidence +2.5 degrees; integral tail saddle defaults to -5.5 degrees.
# Use --tail-incidence to regenerate a different trim datum, then rebuild and reslice.
# Frames: x right, y aft, z up; wing root leading edge y=0, fuselage keel z=0.
# The original design and packages remain in ../bolted-glider.
#
#   sol models/bolted-glider-balanced/design.sol [--tail-incidence DEGREES]
#
# Run from the CoScad root or this directory. Writes the part and ear sources and
# design.json beside this file. build.sol calls
# `generate` on its scratch copy instead. Arithmetic follows the Python generator this
# replaces operation for operation, so the files are byte-identical to its output.
N = use "../lib/num".
J = use "std/jsondoc".
C = use "sol/lib/cli".
L = use "std/list".
O = use "std/order".
R = use "../lib/root".

# ---- wing ------------------------------------------------------------------
sweepTip = 172.0.                # aft sweep beyond the fixed root saddle, mm at tip
c0 = 120.0.                      # root chord
c1 = 66.0.                       # (unrounded) tip chord
t0 = 0.085.                      # thickness / chord at root
t1 = 0.07.                       # and at the tip
rootGap = 2.0.                   # each root edge 2 mm from the centreline (the roots lean in with dihedral)
flange = 28.0.                   # saddle flange width from the centreline
rootFlat = 31.0.                 # constant root chord over the saddle: flange + 3
tipRound = 30.0.                 # elliptical tip over the last 30 mm
dihedral = 6.0.                  # degrees, each side
incidence = 2.5.                 # wing chord to fuselage datum (the stab sits at 0)
screwS = 13.0.                   # screw station along the panel from its root edge
screwU = [0.22, 0.62].           # screw positions as fractions of the root chord
cbFloor = 4.0.                   # counterbore floor height above the panel's flat bottom
holeD = 5.5.                     # M5 clearance
cbD = 10.5.                      # button-head counterbore
minTe = 0.9.                     # thinnest trailing edge that prints (two lines)

# Clark Y, percent of chord, bottom flat from 30% chord aft (classic table).
cyU = [0.0, 1.25, 2.5, 5.0, 7.5, 10.0, 15.0, 20.0, 30.0, 40.0, 50.0, 60.0, 70.0, 80.0, 90.0, 95.0, 100.0].
cyUp = [3.50, 5.45, 6.50, 7.90, 8.85, 9.60, 10.69, 11.36, 11.70, 11.40, 10.52, 9.15, 7.35, 5.22, 2.80, 1.49, 0.12].
cyLo0 = 3.50.

# ---- fuselage --------------------------------------------------------------
podW = 14.0.                     # slab width (x) at the pod
boomW = 9.0.                     # and at the boom
zs = 44.0.                       # top of the wing saddle on the centreline
ft = 7.0.                        # saddle flange thickness
nutAf = 8.0.                     # M5 hex nut across flats
noseY = -119.0.                  # keel 316 mm; with the tail platform, 323 mm: a plate diagonal
tailY = 197.0.
zt = 19.0.                       # tail platform top (stab underside)
pt = 6.0.                        # tail platform thickness
pw = 18.0.                       # and width
noseW = 24.0.                    # existing broad grip/nose profile; no ballast cavities

# ---- tail ------------------------------------------------------------------
sb = 230.0.                      # stab span
cs0 = 72.0.                      # stab root chord
cs1 = 50.0.                      # stab tip chord
ts = 0.07.                       # stab thickness / chord
ys0 = 161.0.                     # stab root leading edge (its trailing edge overhangs the tail)
footW = 16.0.                    # fin foot width
footH = 2.0.                     # and height
cf0 = 64.0.                      # fin root chord
cf1 = 38.0.                      # fin tip chord
hf = 95.0.                       # fin height
sweepF = 28.0.                   # fin leading-edge sweep
finT = 2.2.
tailScrews = [(4.5, 10.0), (-4.5, -10.0)].   # (x, y from the tail platform's centre)
earR = 6.0.

# A JSON number keeps the Python generator's int/float distinction (20 vs 20.0).
V = Type (I Int | F F64).
val : V -> F64 .
val v = case v of I k -> F64.ofInt k | F x -> x.
jv : V -> J.Json .
jv v = case v of I k -> J.JNum k | F x -> J.JReal (N.repr x).
jf : F64 -> J.Json .
jf x = J.JReal (N.repr x).
jfs : List F64 -> J.Json .
jfs xs = J.JArr (List.map jf xs).
jpair : (F64, F64) -> J.Json .
jpair p = (x, y) = p; J.JArr [jf x, jf y].

fst p = (a, b) = p; a.
snd p = (a, b) = p; b.
fmax : F64 -> F64 -> F64 .
fmax a b = N.fmaxFirst a b.
fmin : F64 -> F64 -> F64 .
fmin a b = N.fminFirst a b.
maxOf : List F64 -> F64 .
maxOf xs = case xs of x :: rest -> List.fold fmax x rest | [] -> error "empty list".
minOf : List F64 -> F64 .
minOf xs = case xs of x :: rest -> List.fold fmin x rest | [] -> error "empty list".

# Python's f'{v:.4f}'.rstrip('0').rstrip('.') if abs(v) > 1e-9 else '0'.
n : F64 -> String .
n v = if N.abs v > 0.000000001 then N.stripZeros (N.fixed 4 v) else "0".

# ---- exact arithmetic helpers ---------------------------------------------------
# math.radians: one multiply by pi/180.
rad : F64 -> F64 .
rad d = d * (N.pi / 180.0).
twoSum : F64 -> F64 -> (F64, F64) .
twoSum a b = s = a + b; bb = s - a; (s, (a - (s - bb)) + (b - bb)).
quick : F64 -> F64 -> (F64, F64) .
quick a b = s = a + b; (s, b - (s - a)).
ddAdd : (F64, F64) -> (F64, F64) -> (F64, F64) .
ddAdd x y = (ah, al) = x; (bh, bl) = y; (s, e) = twoSum ah bh; quick s ((e + al) + bl).
ddMul : (F64, F64) -> (F64, F64) -> (F64, F64) .
ddMul x y = (ah, al) = x; (bh, bl) = y; (p, e) = N.twoProd ah bh; quick p (e + (ah * bl + al * bh)).
ddDivI : (F64, F64) -> Int -> (F64, F64) .
ddDivI x k = (ah, al) = x; d = F64.ofInt k; q1 = ah / d; (p, e) = N.twoProd q1 d; quick q1 ((((ah - p) - e) + al) / d).
ddNeg : (F64, F64) -> (F64, F64) .
ddNeg x = (h, l) = x; (0.0 - h, 0.0 - l).
# Taylor series of sin and cos on a double-double argument with |x| <= pi/4.
ddSinCos : (F64, F64) -> ((F64, F64), (F64, F64)) .
ddSinCos x =
  x2 = ddMul x x;
  (s, st) = List.fold (fn acc k -> (sum, term) = acc; t2 = ddDivI (ddMul term x2) ((2 * k) * (2 * k + 1));
    (ddAdd sum (if k % 2 == 1 then ddNeg t2 else t2), t2)) (x, x) (List.range 1 16);
  (c, ct) = List.fold (fn acc k -> (sum, term) = acc; t2 = ddDivI (ddMul term x2) ((2 * k - 1) * (2 * k));
    (ddAdd sum (if k % 2 == 1 then ddNeg t2 else t2), t2)) ((1.0, 0.0), (1.0, 0.0)) (List.range 1 16);
  (s, c).
# Correctly rounded (cos r, sin r) for 0 <= r <= pi/2. The platform libm the Python
# generator used is off by one ulp at 86 of the 900 fit angles (not at the chosen one);
# that could only change which rotation wins a tie.
cosSin : F64 -> (F64, F64) .
cosSin r =
  if r <= 0.7853981633974483 then (s, c) = ddSinCos (r, 0.0); (fst c, fst s)
  else (s, c) = ddSinCos (ddAdd (1.5707963267948966, 6.123233995736766e-17) (0.0 - r, 0.0)); (fst s, fst c).
# math.hypot, correctly rounded: the square root of a double-double sum of squares.
hypot : F64 -> F64 -> F64 .
hypot a b =
  (sh, sl) = ddAdd (N.twoProd a a) (N.twoProd b b);
  r = Num.sqrt sh;
  (p, e) = N.twoProd r r;
  r + (((sh - p) - e) + sl) / (2.0 * r).

# ---- wing ------------------------------------------------------------------
# Flat-bottomed Clark Y outline scaled to chord c and thickness ratio t, in (X aft, Y up),
# counter-clockwise from the leading edge along the flat bottom. Printing flat: the bottom
# is truly flat back to a 45 degree chamfer under the nose.
section : F64 -> F64 -> List (F64, F64) .
section c t =
  k = t / 0.117;
  le = ((cyLo0 / 100.0) * c) * k;
  # a linear ramp keeps the TE printable, no collinear runs
  up = List.map (fn uy -> (u, y) = uy; x = (u / 100.0) * c; (x, ((y / 100.0) * c) * k + (minTe * x) / c)) (List.zip cyU cyUp);
  # LE once, TE bottom and top
  [(0.0, le), (le, 0.0), (c, 0.0)] + List.take (List.len up - 1) (List.rev up).

chord : F64 -> F64 -> F64 .
chord s lp =
  lin = if s <= rootFlat then c0 else c0 + ((c1 - c0) * (s - rootFlat)) / (lp - rootFlat);
  r = s - (lp - tipRound);
  q = r / tipRound;
  if r > 0.0 then lin * fmax 0.25 (Num.sqrt (fmax 0.0 (1.0 - q * q))) else lin.

stations : F64 -> List F64 .
stations lp = [0.0, rootFlat, lp - tipRound, lp - 18.0, lp - 9.0, lp - 3.0, lp].

sweep : F64 -> F64 -> F64 .
sweep s lp = (sweepTip * fmax 0.0 (s - rootFlat)) / (lp - rootFlat).

# Wing panel footprint in its print frame: x = chordwise, y = -span.
planform : F64 -> List (F64, F64) .
planform lp =
  edges = List.map (fn s -> c = chord s lp; x0 = 0.25 * (c0 - c) + sweep s lp; ((x0, 0.0 - s), (x0 + c, 0.0 - s))) (stations lp);
  List.map fst edges + List.rev (List.map snd edges).

# cos and sin of every tenth of a degree from 0 to 89.9.
fitAngles : Unit -> List (Int, F64, F64) .
fitAngles u = List.map (fn a10 -> (c, s) = cosSin (rad (F64.ofInt a10 / 10.0)); (a10, c, s)) (List.range 0 899).

# Best rotation of a convex footprint inside the 256 mm plate, 7 mm from the edges:
# (found, slack, angle in tenths of a degree, centre x, centre y).
fits : List (Int, F64, F64) -> List (F64, F64) -> (Bool, F64, Int, F64, F64) .
fits angles poly = List.fold (fn best t ->
    (a10, ca, sa) = t;
    pts = List.map (fn p -> (x, y) = p; (x * ca - y * sa, x * sa + y * ca)) poly;
    xs = List.map fst pts;
    ys = List.map snd pts;
    w = maxOf xs - minOf xs;
    h = maxOf ys - minOf ys;
    room = 256.0 - 14.0;
    (found, top, ta, tx, ty) = best;
    if and (w <= room) (h <= room) then
      slack = fmin (room - w) (room - h);
      if or (not found) (slack > top) then (True, slack, a10, 128.0 - (maxOf xs + minOf xs) / 2.0, 128.0 - (maxOf ys + minOf ys) / 2.0) else best
    else best) (False, 0.0, 0, 0.0, 0.0) angles.

# plus a tip ear pad
footprint : F64 -> List (F64, F64) .
footprint lp = planform lp + [(0.25 * c0 + sweepTip, (0.0 - lp) - 8.0)].
fitsAt : List (Int, F64, F64) -> F64 -> Bool .
fitsAt angles lp = (found, slack, a10, cx, cy) = fits angles (footprint lp); found.
# Longest panel that fits a plate diagonal (with room for ear pads), in 1 mm steps.
longest : List (Int, F64, F64) -> F64 -> F64 .
longest angles lp = Sys.loop lp (fn cur -> if fitsAt angles (cur + 1.0) then (True, cur + 1.0) else (False, cur)).

wingRight : F64 -> String .
wingRight lp =
  profs = List.map (fn s ->
      c = chord s lp;
      t = t0 + ((t1 - t0) * s) / lp;
      x0 = 0.25 * (c0 - c) + sweep s lp;
      pts = String.join " " (List.map (fn p -> (x, y) = p; "{n (x0 + x)} {n y}") (section c t));
      "{n s} (poly {pts})") (stations lp);
  # Loft along z = span, profile in (X chord, Y thickness); theta 90 lays it flat: x chord,
  # y = -span, z = thickness (flat bottom on the plate).
  loft = "(θ 90 (loft " + String.join " " profs + "))";
  holes = List.concat (List.map (fn u -> x = u * c0;
      ["(zcyl {n (holeD / 2.0)} 40 |> move {n x} {n (0.0 - screwS)} 0)",
       "(⚓ bot (zcyl {n (cbD / 2.0)} 20) |> move {n x} {n (0.0 - screwS)} {n cbFloor})"]) screwU);
  loft + " ⊖ (" + String.join " ⊕ " holes + ")".

fcmp : F64 -> F64 -> O.Ordering .
fcmp a b = if a < b then O.Less else if a == b then O.Equal else O.Greater.
# Height of the root section's upper surface at chord fraction u.
rootThickness : F64 -> F64 .
rootThickness u =
  top = L.sortWith (O.thenBy (O.by snd fcmp) (O.by fst fcmp)) (List.filter (fn p -> (x, y) = p; or (y > 0.01) (x == 0.0)) (section c0 t0));
  q = u * c0;
  hits = List.concat (List.map (fn ab -> ((xa, ya), (xb, yb)) = ab;
      if and (xa <= q) (q <= xb) then [ya + ((yb - ya) * (q - xa)) / (xb - xa)] else [])
    (List.zip top (List.drop 1 top)));
  case hits of y :: others -> y | [] -> error "screw station outside the root section".

# ---- fuselage ----------------------------------------------------------------
hw = 7.0.                        # podW / 2
station : F64 -> F64 -> F64 -> String .
station y h w = "(box {n w} 0.5 {n h} |> move 0 {n y} {n (h / 2.0)})".
# Broad nose/grip and narrow aft boom; continuous keel for support-free printing
# (the keel runs under the whole tail platform).
side : Unit -> List (V, V, V) .
side u = [(F noseY, I 20, F noseW), (F (noseY + 6.0), I 30, F noseW), (I (-78), I 36, F noseW), (I (-48), I 39, I 18),
  (I (-20), F (zs - 3.0), F podW), (F (c0 + 4.0), F ((zs - 4.0) - (c0 + 4.0) * Num.tan (rad incidence)), F podW),
  (F (c0 + 30.0), I 26, F 11.5), (F (ys0 - 2.0), F (zt - 5.0), F boomW), (F (tailY + 7.0), F (zt - 5.0), F boomW)].
sideF : Unit -> List (F64, F64, F64) .
sideF u = List.map (fn r -> (a, b, c) = r; (val a, val b, val c)) (side Unit).
pod : Unit -> String .
pod u =
  rows = sideF Unit;
  String.join " ⊕ " (List.map (fn ab -> ((ya, ha, wa), (yb, hb, wb)) = ab; "({station ya ha wa} ⇓ {station yb hb wb})")
    (List.zip rows (List.drop 1 rows))).

# Wing frame (x along the right panel from the centreline, y aft, z up from the saddle
# surface) to use frame: dihedral, then incidence, then up to the saddle top.
toUse : String -> String .
toUse shape = "(ζ {n zs} (θ {n (0.0 - incidence)} (ϕ {n (0.0 - dihedral)} {shape})))".

saddleSide : Unit -> String .
saddleSide u =
  y0 = 3.0;
  len = (c0 - 6.0) - y0;
  # Both halves start 3 mm past the centreline so the mirrored pair overlaps (not a line contact).
  flangeBox = "(box {n (flange + 3.0)} {n len} {n ft} |> move {n ((flange - 3.0) / 2.0)} {n (y0 + len / 2.0)} {n ((0.0 - ft) / 2.0)})";
  drop = flange - hw;
  root = "(box {n (hw + 3.0)} {n len} {n drop} |> move {n ((hw - 3.0) / 2.0)} {n (y0 + len / 2.0)} {n ((0.0 - ft) - drop / 2.0)})";
  nuts = List.concat (List.map (fn u -> x = rootGap + screwS; y = u * c0;
      # hex channel from below, its top 3 mm under the flange surface
      ["(zcyl {n 2.75} 30 |> move {n x} {n y} 0)",
       "((⎏ 6 {n ((nutAf + 0.3) / Num.sqrt 3.0)} 40) |> move {n x} {n y} {n (-3.0 - 40.0)})"]) screwU);
  "(({flangeBox} ⇓ {root}) ⊖ ({String.join " ⊕ " nuts}))".

saddle : Unit -> String .
saddle u = r = toUse (saddleSide Unit); "({r} ⊕ (⇋ 1 0 0 {r}))".

# Tail platform with 45 degree gussets, and side-entry nut slots.
platY0 = 164.0.                  # ys0 + 3
platY1 = 204.0.                  # tailY + 7
platLen = 40.0.
platMid = 184.0.
tailCuts : Unit -> List String .
tailCuts u = List.concat (List.map (fn xd -> (x, dy) = xd;
    y = platMid + dy;
    sgn = if x > 0.0 then 1.0 else -1.0;
    slotX0 = N.abs x - 3.0;
    slotLen = (pw / 2.0 + 2.0) - slotX0;
    # clearance below the M3 nut for the protruding screw end
    ["(zcyl 1.7 {n (pt + 8.0)} |> move {n x} {n y} {n ((zt - pt / 2.0) - 3.0)})",
     "(box {n slotLen} {n 5.9} {n 2.8} |> move {n (sgn * (slotX0 + slotLen / 2.0))} {n y} {n (zt - pt / 2.0)})"]) tailScrews).
tail : Unit -> String .
tail u =
  plat = "(box {n pw} {n platLen} {n pt} |> move 0 {n (platY0 + platLen / 2.0)} {n (zt - pt / 2.0)})";
  gDrop = (pw - boomW) / 2.0;
  platRoot = "(box {n boomW} {n platLen} {n gDrop} |> move 0 {n (platY0 + platLen / 2.0)} {n ((zt - pt) - gDrop / 2.0)})";
  "(({plat} ⇓ {platRoot}) ⊖ ({String.join " ⊕ " (tailCuts Unit)}))".
tailToUse : F64 -> String -> String .
tailToUse tailInc shape =
  "(ψ {n platMid} (ζ {n zt} (θ {n (0.0 - tailInc)} (ψ {n (0.0 - platMid)} (ζ {n (0.0 - zt)} {shape})))))".
fuselage : F64 -> String .
fuselage tailInc =
  solid = "(({pod Unit}) ⊕ {saddle Unit} ⊕ {tailToUse tailInc (tail Unit)}) ⊖ ({tailToUse tailInc ("(" + String.join " ⊕ " (tailCuts Unit) + ")")})";
  # no ballast cavities or added nose weights
  "({solid})".

# ---- stab and fin --------------------------------------------------------------
stabPlate = 0.4.
stabSparH = 2.4.
stabRimH = 1.4.
stabRibH = 1.8.
ribW = 0.9.
hs = 115.0.                      # sb / 2
stabChord : F64 -> F64 .
stabChord y =
  r = N.abs y;
  lin = cs0 + ((cs1 - cs0) * r) / hs;
  q = r - (hs - 16.0);
  qq = q / 16.0;
  if q > 0.0 then lin * fmax 0.3 (Num.sqrt (fmax 0.0 (1.0 - qq * qq))) else lin.
stabLe : F64 -> F64 .
stabLe y = 0.25 * (cs0 - stabChord y).
# A polyline thickened to width w, as a closed polygon (x, y) list.
strip : List (F64, F64) -> F64 -> List (F64, F64) .
strip pts w =
  last = List.len pts - 1;
  sides = List.map (fn i ->
      (x, y) = pts ! i;
      (ax, ay) = pts ! (if i - 1 > 0 then i - 1 else 0);
      (bx, by) = pts ! (if i + 1 < last then i + 1 else last);
      dx = bx - ax;
      dy = by - ay;
      len = hypot dx dy;
      nx = (((0.0 - dy) / len) * w) / 2.0;
      ny = ((dx / len) * w) / 2.0;
      ((x + nx, y + ny), (x - nx, y - ny))) (List.range 0 last);
  List.map fst sides + List.rev (List.map snd sides).
poly : List (F64, F64) -> String .
poly pts = "(poly " + String.join " " (List.map (fn p -> (x, y) = p; "{n x} {n y}") pts) + ")".
scaleIn : F64 -> List (F64, F64) -> List (F64, F64) -> List (F64, F64) .
scaleIn d te le =
  List.map (fn p -> (x, y) = p; (x - d, (y * (hs - d)) / hs)) te + List.map (fn p -> (x, y) = p; (x + d, (y * (hs - d)) / hs)) (List.rev le).
# A light ribbed plate (flat plates make fine tails): a 0.4 mm skin with a spar at 30%
# chord, rims along both edges and Warren-truss diagonals on top, all clipped to the
# tapered, round-tipped planform. Print frame: x chord, y span, flat skin on the plate.
stab : Unit -> String .
stab u =
  ys = [0.0 - hs, (0.0 - hs) + 4.0, (0.0 - hs) + 10.0, (0.0 - hs) + 16.0, 0.0, hs - 16.0, hs - 10.0, hs - 4.0, hs];
  te = List.map (fn y -> (stabLe y + stabChord y, y)) ys;
  le = List.map (fn y -> (stabLe y, y)) ys;
  outline = te + List.rev le;      # counter-clockwise
  inner = scaleIn 1.2 te le;
  plate = "(⮕ {n stabPlate} {poly outline})";
  rim = "((⮕ {n stabRimH} {poly outline}) ⊖ (ζ -1 (⮕ 10 {poly inner})))";
  sy = List.take (List.len ys - 2) (List.drop 1 ys);
  spar = "(⮕ {n stabSparH} {poly (strip (List.map (fn y -> (stabLe y + 0.3 * stabChord y, y)) ([(0.0 - hs) + 3.0] + sy + [hs - 3.0])) ribW)})";
  yk = List.map (fn i -> ((0.0 - hs) + 14.0) + (F64.ofInt i * (sb - 28.0)) / 8.0) (List.range 0 8);
  diag = List.map (fn i ->
      a = yk ! i;
      b = yk ! (i + 1);
      p0 = if i % 2 == 0 then (stabLe a + 1.0, a) else ((stabLe a + stabChord a) - 1.0, a);
      p1 = if i % 2 == 0 then ((stabLe b + stabChord b) - 1.0, b) else (stabLe b + 1.0, b);
      "(⮕ {n stabRibH} {poly (strip [p0, p1] ribW)})") (List.range 0 7);
  block = "(box {n 34.0} {n footW} {n stabSparH} |> move {n (platMid - ys0)} 0 {n (stabSparH / 2.0)})";
  mid = scaleIn 0.6 te le;
  clip = "(ζ -1 (⮕ 12 {poly mid}))";          # ribs end inside the rim, never on the outline
  holes = String.join " ⊕ " (List.map (fn xd -> (x, dy) = xd; "(zcyl 1.7 30 |> move {n ((platMid + dy) - ys0)} {n (0.0 - x)} 0)") tailScrews);
  body = "({plate} ⊕ {rim} ⊕ (({spar} ⊕ {String.join " ⊕ " diag} ⊕ {block}) ∩ {clip}))";
  "{body} ⊖ ({holes})".

finFootL = 66.0.                 # cs0 - 6
finY0 = 3.0.                     # (finFootL - cf0) / 2 + 2
post : F64 -> F64 -> F64 -> String .
post y z r = "(zcyl {n r} 0.4 |> move 0 {n y} {n z})".
# Blade tapers from 1.6 to 0.8 mm at the root, with a short 34 mm foot.
# Blade and foot both touch the bed; no floating blade or supports.
fin : Unit -> String .
fin u =
  foot = "(box {n footW} 34 {n footH} |> move 0 {n ((platMid - ys0) - 3.0)} {n (footH / 2.0)})";
  y0 = finY0;
  blade = "({post (y0 + 0.8) 0.2 0.8} ⇓ {post ((y0 + cf0) - 0.4) 0.2 0.4} ⇓ " +
          "{post ((y0 + sweepF) + 0.6) hf 0.6} ⇓ {post (((y0 + sweepF) + cf1) - 0.4) hf 0.4})";
  holes = String.join " ⊕ " (List.map (fn xd -> (x, dy) = xd; "(zcyl 1.7 30 |> move {n x} {n (((platMid + dy) - ys0) - 3.0)} 0)") tailScrews);
  "({foot} ⊕ {blade}) ⊖ ({holes})".

# Width of the fuselage side profile at y.
sideWidth : F64 -> F64 .
sideWidth y =
  rows = sideF Unit;
  hits = List.concat (List.map (fn ab -> ((ya, ha, wa), (yb, hb, wb)) = ab;
      if and (ya <= y) (y <= yb) then [wa + ((wb - wa) * (y - ya)) / (yb - ya)] else []) (List.zip rows (List.drop 1 rows)));
  case hits of w :: others -> w | [] -> error "no fuselage station at {N.repr y}".

# ---- mouse-ear pads (print frame): 0.2 mm discs at corners that tend to lift ---------
# Modelled, not slicer brims: Bambu's CLI keeps native brim-ear settings but slices no ears.
ears : List (V, V) -> String .
ears points = String.join " ⊕ " (List.map (fn p -> (x, y) = p; "(⚓ bot (◎ {n earR} 0.2) |> move {n (val x)} {n (val y)} 0)") points).
earPoints : F64 -> List (String, List (V, V)) .
earPoints lp =
  tipC = chord lp lp;
  tipX = (0.25 * (c0 - tipC) + tipC / 2.0) + sweepTip;
  midS = ((rootFlat + lp) - tipRound) / 2.0;
  midTe = (0.25 * (c0 - chord midS lp) + chord midS lp) + sweep midS lp;
  right = [(F (c0 - 2.0), I (-2)), (F tipX, F ((0.0 - lp) + 2.0)), (F (midTe - 2.0), F (0.0 - midS))];
  body = [(I 0, F (noseY + 4.0)), (I 0, F (tailY + 3.0))] +
    List.concat (List.map (fn y -> List.map (fn sx -> (F ((sx * sideWidth (F64.ofInt y)) / 2.0), I y)) [1.0, -1.0]) [-60, 60, 150, 200]);
  stabEars = List.map (fn sy -> (F (stabLe hs + stabChord hs / 2.0), F (sy * (hs - 2.0)))) [1.0, -1.0];
  finEars = List.concat (List.map (fn sx -> List.map (fn y -> (F (sx * (footW / 2.0 - 2.0)), F y))
    [((platMid - ys0) - 3.0) - 15.0, ((platMid - ys0) - 3.0) + 15.0]) [1.0, -1.0]);
  flip = fn v -> case v of I k -> I (0 - k) | F x -> F (0.0 - x);
  left = List.map (fn p -> (x, y) = p; (x, flip y)) right;
  [("wing-right", right), ("fuselage", body), ("stab", stabEars), ("fin", finEars), ("wing-left", left)].

# ---- design.json ---------------------------------------------------------------
fitJson : (Bool, F64, Int, F64, F64) -> J.Json .
fitJson fit = (found, slack, a10, cx, cy) = fit;
  if found then J.JArr [jf slack, jf (F64.ofInt a10 / 10.0), jpair (cx, cy)] else J.JNull.
fitText : (Bool, F64, Int, F64, F64) -> String .
fitText fit = (found, slack, a10, cx, cy) = fit;
  if found then "({N.repr slack}, {N.repr (F64.ofInt a10 / 10.0)}, ({N.repr cx}, {N.repr cy}))" else "None".
info : F64 -> F64 -> (Bool, F64, Int, F64, F64) -> List (String, List (V, V)) -> J.Json .
info tailInc lp fit earList =
  sts = stations lp;
  wing = J.JObj [("panel_length",jf lp),("root_chord",jf c0),("tip_chord_unrounded",jf c1),("thickness_root",jf t0),("thickness_tip",jf t1),
    ("sweep_tip_mm",jf sweepTip),("sweep_offsets",jfs (List.map (fn s -> sweep s lp) sts)),("root_gap",jf rootGap),
    ("dihedral_deg",jf dihedral),("incidence_deg",jf incidence),("stations",jfs sts),
    ("chords",jfs (List.map (fn s -> chord s lp) sts)),("screw_station",jf screwS),("screw_u",jfs screwU),
    ("counterbore_floor",jf cbFloor),("root_thickness_at_screws",jfs (List.map rootThickness screwU)),
    ("print_fit",fitJson fit)];
  saddleJ = J.JObj [("top_z",jf zs),("flange_width",jf flange),("flange_thickness",jf ft),("y",jfs [3.0, c0 - 6.0])];
  fuselageJ = J.JObj [("nose_y",jf noseY),("tail_y",jf tailY),("pod_width",jf podW),("boom_width",jf boomW),
    ("side",J.JArr (List.map (fn r -> (a, b, c) = r; J.JArr [jv a, jv b, jv c]) (side Unit))),
    ("nose_width",jf noseW),("ballast_pockets",J.JArr [])];
  finJ = J.JObj [("foot",jfs [footW, 34.0, footH]),("foot_centre_y",jf ((platMid - ys0) - 3.0)),("root_chord",jf cf0),
    ("tip_chord",jf cf1),("height",jf hf),("sweep",jf sweepF),("thickness",jf finT),("blade_y0_in_foot",jf finY0)];
  tailJ = J.JObj [("incidence_deg",jf tailInc),("platform_top_z",jf zt),("platform_thickness",jf pt),("platform_width",jf pw),
    ("stab_le_y",jf ys0),("stab_span",jf sb),("stab_root_chord",jf cs0),("stab_tip_chord",jf cs1),("stab_thickness",jf ts),
    ("stab_block_top",jf stabSparH),("fin",finJ),("screws",J.JArr (List.map jpair tailScrews)),
    ("platform_y",jfs [platY0, platY1]),("screw_y_ref",jf platMid)];
  hardware = J.JObj [("wing",J.JStr "4 x M5 x 12 button head + 4 M5 nuts"),("tail",J.JStr "2 x steel M3 x 10 button head + 2 M3 nuts; no washers")];
  earsJ = J.JObj (List.map (fn pe -> (part, pts) = pe; (part, J.JArr (List.map (fn p -> (x, y) = p; J.JArr [jv x, jv y]) pts))) earList);
  J.JObj [("revision",J.JStr "balanced-v2"),("units",J.JStr "mm"),("frames",J.JStr "use: x right, y aft, z up, keel z = 0, wing root LE y = 0"),
    ("wing",wing),("saddle",saddleJ),("fuselage",fuselageJ),("tail",tailJ),("hardware",hardware),("ear_radius",jf earR),("ears",earsJ)].

# ---- generate ------------------------------------------------------------------
hdr = "// Bolted glider, mm. Print frame: flat face on the plate at z = 0. See design.py.\n".
# Every generated file as (name, contents), and the two summary lines the generator prints.
generate : F64 -> (List (String, String), List String) .
generate tailInc =
  _ = if or (tailInc < -9.0) (tailInc > -2.0) then error "supported trim range: -9..-2 degrees" else Unit;
  angles = fitAngles Unit;
  lp = longest angles 200.0;
  fit = fits angles (footprint lp);
  wr = wingRight lp;
  earList = earPoints lp;
  parts = [("wing-right.coscad", hdr + "main = {wr}\n"), ("wing-left.coscad", hdr + "main = ⇋ 0 1 0 (" + wr + ")\n"),
    ("fuselage.coscad", hdr + "main = {fuselage tailInc}\n"), ("stab.coscad", hdr + "main = {stab Unit}\n"),
    ("fin.coscad", hdr + "main = {fin Unit}\n")];
  earFiles = List.map (fn pe -> (part, pts) = pe; ("ears-{part}.coscad", "// Mouse-ear pads for {part}, print frame.\nmain = {ears pts}\n")) earList;
  span = 2.0 * (rootGap + lp * fst (cosSin (rad dihedral)));
  thick = String.join ", " (List.map (fn u -> N.fixed 1 (rootThickness u)) screwU);
  lines = ["panel length {N.fixed 0 lp} mm, span {N.fixed 0 span} mm, fit {fitText fit}", "root thickness at screws [{thick}]"];
  (parts + earFiles + [("design.json", J.pretty (info tailInc lp fit earList) + "\n")], lines).

# Write the files into dir (immediately: for a scratch build directory) and print the summary.
generateInto : String -> F64 -> Unit .
generateInto dir tailInc =
  (files, lines) = generate tailInc;
  _ = List.map (fn f -> (name, text) = f; writeNow "{dir}/{name}" text) files;
  _ = List.map print lines;
  Unit.

usage = "usage: design.sol [--tail-incidence DEGREES]".
run : List String -> Unit .
run argv =
  if or (List.has "--help" argv) (List.has "-h" argv) then print usage else
    options = unwrap (C.parse [C.Option "tail-incidence" "" C.One] argv);
    _ = if List.len (C.operands options) == 0 then Unit else error usage;
    tailInc = case Try.parseF64 (C.valueOr "-5.5" "tail-incidence" options) of Ok x -> x | Err why -> error usage;
    dir = R.modelDir "models/bolted-glider-balanced" "design.sol";
    (files, lines) = generate tailInc;
    _ = List.map (fn f -> (name, text) = f; writePath "{dir}/{name}" text) files;
    _ = List.map print lines;
    Unit.
> run (args Unit).
