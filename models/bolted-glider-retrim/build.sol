# Build closed-shell wings with narrow staggered cells.
#   "$SOL" models/bolted-glider-retrim/build.sol   (from the CoScad root or this directory)
# Writes wing-right.coscad and wing-left.coscad here.
N = use "../lib/num".
R = use "../lib/root".
W = use "../bolted-glider-light/wing-sections".

# Chord fractions. Paired cavities leave two continuous spars, plus edge rails.
bays = [(0.012,0.29),(0.302,0.66),(0.672,0.976)].
openings : F64 -> List (F64, F64) .
openings s = W.openings 0.45 bays s.

# Keep the same profile vertex correspondence through every loft.
ends : F64 -> F64 -> List F64 .
ends a b = [a, b].
cutter : List (F64, List (F64, F64)) -> F64 -> F64 -> F64 -> String .
cutter sts s lo hi = W.shellCutter sts 0.42 ends s lo hi.

ceil : F64 -> Int .
ceil x = 0 - Num.floor (0.0 - x).
ribIndex : F64 -> Int .
ribIndex station = List.len (List.filter (fn r -> r < station) W.ribs).
# Cell boundary j of `count` at a rib station; internal webs alternate
# +-0.65 mm between successive ribs.
edge : F64 -> F64 -> Int -> Int -> F64 -> F64 -> F64 .
edge lo hi count j station chord =
  u = lo + ((hi - lo) * F64.ofInt j) / F64.ofInt count;
  sign = if ribIndex station % 2 == 0 then 1.0 else -1.0;
  if and (0 < j) (j < count) then u + (sign * 0.65) / chord else u.
cellBounds : F64 -> F64 -> Int -> Int -> F64 -> F64 -> (F64, F64) .
cellBounds lo hi count j station chord =
  left = edge lo hi count j station chord + (if j != 0 then 0.25 / chord else 0.0);
  right = edge lo hi count (j + 1) station chord - (if j + 1 < count then 0.25 / chord else 0.0);
  (left, right).

# Partition every original bay into narrow cells. Adjacent stations stagger
# the internal webs to make a continuous zigzag through each rib.
cutsFor : List (F64, List (F64, F64)) -> (F64, F64) -> List String .
cutsFor sts pair =
  (a, b) = pair;
  ca = W.chordOf (W.section sts a);
  cb = W.chordOf (W.section sts b);
  if not (W.notEmpty (openings ((a + b) / 2.0))) then [] else
    List.concat (List.map (fn bay -> (lo, hi) = bay;
      count = ceil (((hi - lo) * W.fmax ca cb) / 7.0);
      List.map (fn j ->
          (l0, r0) = cellBounds lo hi count j a ca;
          (l1, r1) = cellBounds lo hi count j b cb;
          "(θ 90 (loft " + cutter sts (a + 0.45) l0 r0 + " " + cutter sts (b - 0.45) l1 r1 + "))")
        (List.range 0 (count - 1))) bays).

ribs = W.ribs + [247.0,256.0,265.0].
ribPairs = List.zip (List.take (List.len ribs - 1) ribs) (List.drop 1 ribs).

# Approximate each bay with continuous skins and homogenized web material.
layers : Bool -> F64 -> F64 -> F64 -> F64 -> F64 -> List (F64, F64, F64) .
layers shell s u c h bot =
  lower = W.fmin h (bot + (if shell then 0.2 else 0.4));
  upper = W.fmax lower (h - (if shell then 0.42 else 0.6));
  edge = W.fmin u (1.0 - u) * c;
  rib = List.any (fn r -> N.abs (s - r) < 0.45) ribs;
  core = if edge < 0.84 then 1.0 else
    if shell then (if or rib (and (8.0 < s) (s < 20.0)) then 0.25 else 0.08) else 0.08;
  [(bot, lower, 1.0), (lower, upper, core), (upper, h, 1.0)].

> root = R.modelDir "models/bolted-glider-retrim" "build.sol";
  source = W.mainBody (readPath "{root}/../bolted-glider/wing-right.coscad");
  sts = W.stations source;
  _ = W.writeFrames root source (List.concat (List.map (cutsFor sts) ribPairs));
  W.report sts (layers False) (layers True).
