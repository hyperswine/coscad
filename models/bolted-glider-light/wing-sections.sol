# Shared helpers for the light-glider wing studies (wing-study.sol,
# shell/wing-study.sol, supported/build.sol): loft stations read from the
# balanced glider's right wing, interpolated sections, CoScad formatting and
# the cantilever beam comparison.
N = use "../lib/num".
L = use "std/list".
O = use "std/order".

ribs = [0.0,8.0,20.0,31.0,49.0,67.0,85.0,103.0,121.0,139.0,157.0,175.0,193.0,206.0,218.0,227.0,236.0].

# ---- loft stations ------------------------------------------------------------

isRunChar c = or (and (c >= 48) (c <= 57)) (c == 46).
isPointChar c = or (isRunChar c) (c == 32).
leadingRun p s = List.fold (fn acc i -> if and (acc == i) (p (String.at s i)) then i + 1 else acc) 0 (List.range 0 (String.len s - 1)).
trailingRun p s =
  n = String.len s;
  List.fold (fn acc i -> if and (acc == i - 1) (p (String.at s (n - i))) then i else acc) 0 (List.range 1 n).

# The text between the first and second "main = ", stripped (Python's
# text.split("main = ")[1].strip()).
mainBody text =
  i = String.indexOf "main = " text;
  _ = if i < 0 then error "no main in the wing source" else Unit;
  rest = N.drop (i + 7) text;
  j = String.indexOf "main = " rest;
  String.trim (if j < 0 then rest else N.take j rest).

number : String -> F64 .
number s = case Try.parseF64 s of Ok v -> v | Err e -> error "bad number in loft: {s}".
pairUp values = List.map (fn i -> (values ! (2 * i), values ! (2 * i + 1))) (List.range 0 (List.len values / 2 - 1)).

# Every `S (poly X Y X Y ...)` in the source, as re.findall(r'([\d.]+)
# \(poly ([\d. ]+)\)') sees it: S is the run of digits and points before
# " (poly", the points run up to the closing parenthesis.
stationOf : (String, String) -> List (F64, List (F64, F64)) .
stationOf pair =
  (before, piece) = pair;
  body = N.drop 5 piece;
  k = leadingRun isPointChar body;
  head = if String.endsWith " " before then N.take (String.len before - 1) before else "";
  run = trailingRun isRunChar head;
  closed = if and (k > 0) (k < String.len body) then String.at body k == 41 else False;
  if and (String.startsWith "poly " piece) (and closed (run > 0))
  then [(number (N.drop (String.len head - run) head), pairUp (List.map number (String.words (N.take k body))))]
  else [].
stations : String -> List (F64, List (F64, F64)) .
stations source =
  pieces = String.split 40 source;
  List.concat (List.map stationOf (List.zip (List.take (List.len pieces - 1) pieces) (List.drop 1 pieces))).

# ---- sections -----------------------------------------------------------------

bisectRight : List F64 -> F64 -> Int .
bisectRight xs v = List.len (List.filter (fn x -> x <= v) xs).
bisectLeft : List F64 -> F64 -> Int .
bisectLeft xs v = List.len (List.filter (fn x -> x < v) xs).
fst p = (a, b) = p; a.
snd p = (a, b) = p; b.
fmax : F64 -> F64 -> F64 .
fmax a b = N.fmaxFirst a b.
fmin : F64 -> F64 -> F64 .
fmin a b = N.fminFirst a b.
iclamp : Int -> Int -> Int -> Int .
iclamp lo hi x = if x < lo then lo else if x > hi then hi else x.
fcmp : F64 -> F64 -> O.Ordering .
fcmp a b = if a < b then O.Less else if a == b then O.Equal else O.Greater.
notEmpty xs = case xs of [] -> False | _ -> True.
lerp : F64 -> F64 -> F64 -> F64 -> F64 -> F64 .
lerp x u s a b = x + ((u - x) * (s - a)) / (b - a).

section : List (F64, List (F64, F64)) -> F64 -> List (F64, F64) .
section sts s =
  i = iclamp 0 (List.len sts - 2) (bisectRight (List.map fst sts) s - 1);
  (a, p) = sts ! i;
  (b, q) = sts ! (i + 1);
  List.map (fn pq -> ((x, y), (u, v)) = pq; (lerp x u s a b, lerp y v s a b)) (List.zip p q).
chordOf : List (F64, F64) -> F64 .
chordOf p = fst (p ! 2) - fst (p ! 0).

# Leading-edge point plus the upper surface, sorted like Python tuples.
upper : List (F64, F64) -> List (F64, F64) .
upper p = L.sortWith (O.thenBy (O.by snd fcmp) (O.by fst fcmp)) ([p ! 0] + List.drop 3 p).

nearRib : F64 -> F64 -> Bool .
nearRib tol s = List.fold (fn m r -> fmin m (N.abs (s - r))) 1000000.0 ribs < tol.
# Openings at span s: none at ribs, in the 8-20 mm root bay or past 227 mm.
openings : F64 -> List (F64, F64) -> F64 -> List (F64, F64) .
openings tol bays s = if or (nearRib tol s) (or (and (8.0 < s) (s < 20.0)) (s > 227.0)) then [] else bays.
ribPairs = List.zip (List.take (List.len ribs - 1) ribs) (List.drop 1 ribs).

# ---- formatting ---------------------------------------------------------------

# Python f"{s:g}" for 0.1 <= s < 1e6 (six significant digits, zeros dropped).
intDigits : F64 -> Int .
intDigits s = String.len (str (Num.floor s)).
fmtG : F64 -> String .
fmtG s =
  _ = if or (s < 0.1) (s >= 1000000.0) then error "station out of range for {N.repr s}" else Unit;
  places = if s >= 1.0 then 6 - intDigits s else 6;
  N.stripZeros (N.fixed places s).

# The closed-shell cutter: a profile under the upper skin, `depth` below it,
# over the bottom skin, through the points `xsOf a b` (listed root to tip and
# written in reverse).
upperHeight : List (F64, F64) -> F64 -> F64 .
upperHeight up q =
  i = bisectLeft (List.map fst up) q - 1;
  _ = if i < 0 then error "cutter ahead of the leading edge" else Unit;
  (x0, z) = up ! i;
  (u, w) = up ! (i + 1);
  z + ((w - z) * (q - x0)) / (u - x0).
bottomSkin : List (F64, F64) -> F64 -> F64 .
bottomSkin p q = fmax 0.0 (snd (p ! 0) - (q - fst (p ! 0))) + 0.2.
shellCutter : List (F64, List (F64, F64)) -> F64 -> (F64 -> F64 -> List F64) -> F64 -> F64 -> F64 -> String .
shellCutter sts depth xsOf s lo hi =
  p = section sts s;
  x = fst (p ! 0);
  c = chordOf p;
  a = x + c * lo;
  b = x + c * hi;
  up = upper p;
  profile = [(a, bottomSkin p a), (b, bottomSkin p b)]
    + List.map (fn q -> (q, fmax (bottomSkin p q + 0.02) (upperHeight up q - depth))) (List.rev (xsOf a b));
  "{fmtG s} (poly " + String.join " " (List.map (fn qz -> (q, z) = qz; "{N.fixed 5 q} {N.fixed 5 z}") profile) + ")".

# Write the frame (outline minus cuts) as the right wing and its mirror.
writeFrames root source cuts =
  frame = "outline = " + source + "\nframe = outline ⊖ (" + String.join " ⊕ " cuts + ")\n";
  _ = writePath "{root}/wing-right.coscad" (frame + "main = frame\n");
  writePath "{root}/wing-left.coscad" (frame + "main = ⇋ 0 1 0 frame\n").

# ---- beam comparison ----------------------------------------------------------

# r**3 rounded once (as libm pow does), via an exact double-double product.
cube : F64 -> F64 .
cube r =
  (p, e) = N.twoProd r r;
  (h, l) = N.twoProd p r;
  h + (l + e * r).

first1 xs = case xs of x :: others -> x | [] -> error "empty list".
advance : F64 -> List ((F64, F64), (F64, F64)) -> List ((F64, F64), (F64, F64)) .
advance x rest = case rest of
    seg :: more -> (if and (notEmpty more) (fst (snd seg) <= x) then more else rest)
  | [] -> rest.

# Section bending inertia and extreme fibre distance. `layers s` gives a
# function of (chord fraction u, chord, height h, bottom) returning the
# (bottom, top, density) layers of that strip, or [] to leave it out.
properties : List (F64, List (F64, F64)) -> (F64 -> F64 -> F64 -> F64 -> F64 -> List (F64, F64, F64)) -> F64 -> (F64, F64) .
properties sts layers s =
  p = section sts s;
  x0 = fst (p ! 0);
  y0 = snd (p ! 0);
  c = chordOf p;
  up = upper p;
  segs = List.zip up (List.drop 1 up);
  strip = layers s;
  width1 = c / 160.0;
  # Strips move tip-ward, so the upper-surface segment (bisect_right capped at
  # the last segment) only advances: carry the remaining segments.
  (area, first, second, left) = List.fold (fn acc j ->
      (ar0, fi0, se0, rest0) = acc;
      u = (F64.ofInt j + 0.5) / 160.0;
      x = x0 + c * u;
      rest = advance x (advance x (advance x rest0));
      ((a, z), (b, w)) = first1 rest;
      _ = if and (b <= x) (List.len rest > 1) then error "upper surface sampled too coarsely" else Unit;
      h = z + ((w - z) * (x - a)) / (b - a);
      bot = fmax 0.0 (y0 - (x - x0));
      # Layers are contiguous, so each boundary cube is reused by the next layer.
      (ar, fi, se, rp, cp) = List.fold (fn sums layer ->
          (ar1, fi1, se1, rPrev, cPrev) = sums;
          (l, r, d) = layer;
          width = width1 * d;
          cl = if l == rPrev then cPrev else cube l;
          cr = cube r;
          (ar1 + width * (r - l), fi1 + (width * (r * r - l * l)) / 2.0, se1 + (width * (cr - cl)) / 3.0, r, cr))
        (ar0, fi0, se0, -1.0, 0.0) (strip u c h bot);
      (ar, fi, se, rest))
    (0.0, 0.0, 0.0, segs) (List.range 0 159);
  neutral = first / area;
  top = List.fold (fn m pt -> fmax m (snd pt)) (snd (up ! 0)) up;
  (second - area * (neutral * neutral), fmax neutral (top - neutral)).

# Euler-Bernoulli cantilever elements, each solved from its known left nodal
# motion; Hermite element with a consistent uniform load.
solve : List (F64, List (F64, F64)) -> (F64 -> F64 -> F64 -> F64 -> F64 -> List (F64, F64, F64)) -> F64 -> String .
solve sts layers step =
  (len, _) = sts ! (List.len sts - 1);
  clamp = 20.0;
  n = Num.round ((len - clamp) / step);
  dz = (len - clamp) / F64.ofInt n;
  load = 1.0 / (len - clamp);
  (delta, slope, stress) = List.fold (fn st j ->
      (d0, s0, p0) = st;
      s = clamp + (F64.ofInt j + 0.5) * dz;
      (inertia, extreme) = properties sts layers s;
      moment = (load * ((len - s) * (len - s))) / 2.0;
      free = (len - s) - dz / 2.0;
      shear = load * (free + dz / 2.0);
      endMoment = load * ((free * free) / 2.0 - (dz * dz) / 12.0);
      ei = 2500.0 * inertia;
      d1 = d0 + (s0 * dz + ((shear * cube dz) / 3.0 + (endMoment * (dz * dz)) / 2.0) / ei);
      s1 = s0 + ((shear * (dz * dz)) / 2.0 + endMoment * dz) / ei;
      (d1, s1, fmax p0 ((moment * extreme) / inertia)))
    (0.0, 0.0, 0.0) (List.range 0 (n - 1));
  "\{'tip_mm': {N.repr delta}, 'peak_nominal_MPa': {N.repr stress}\}".

# Python's `print(step, solve(False, step), solve(True, step))`.
report : List (F64, List (F64, F64)) -> (F64 -> F64 -> F64 -> F64 -> F64 -> List (F64, F64, F64)) -> (F64 -> F64 -> F64 -> F64 -> F64 -> List (F64, F64, F64)) -> List Unit .
report sts baseline candidate =
  List.map (fn st -> (label, step) = st; print "{label} {solve sts baseline step} {solve sts candidate step}")
    [("1", 1.0), ("0.25", 0.25), ("0.125", 0.125)].
