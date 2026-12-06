# Build closed-shell wings and compare spanwise bending by beam elements.
#   "$SOL" models/bolted-glider-light/shell/wing-study.sol   (from the CoScad root or this directory)
# Writes wing-right.coscad and wing-left.coscad here and prints the comparison.
N = use "../../lib/num".
R = use "../../lib/root".
W = use "../wing-sections".

# Chord fractions. Paired cavities leave two continuous spars, plus edge rails.
bays = [(0.012,0.29),(0.302,0.66),(0.672,0.976)].
openings : F64 -> List (F64, F64) .
openings s = W.openings 0.45 bays s.

# Keep the same profile vertex correspondence through every loft.
quarters : F64 -> F64 -> List F64 .
quarters a b = List.map (fn i -> a + ((b - a) * i) / 3.0) [0.0, 1.0, 2.0, 3.0].
cutter : List (F64, List (F64, F64)) -> F64 -> F64 -> F64 -> String .
cutter sts s lo hi = W.shellCutter sts 0.26 quarters s lo hi.

cutsFor : List (F64, List (F64, F64)) -> (F64, F64) -> List String .
cutsFor sts pair =
  (a, b) = pair;
  if not (W.notEmpty (openings ((a + b) / 2.0))) then [] else
    List.map (fn bay -> (lo, hi) = bay;
      "(θ 90 (loft " + cutter sts (a + 0.45) lo hi + " " + cutter sts (b - 0.45) lo hi + "))") bays.

# Nominal slicer shells and homogenized core (8%, or 5% with the thinner
# candidate skins). Thin rails bounded by two perimeters on both sides become
# solid locally; candidate strips inside an opening are hollow under a
# 0.26 mm skin.
stripLayers : Bool -> List (F64, F64) -> List F64 -> F64 -> F64 -> F64 -> F64 -> List (F64, F64, F64) .
stripLayers candidate open edges u c h bot =
  hollow = and candidate (List.any (fn lr -> (l, r) = lr; and (l < u) (u < r)) open);
  near = List.fold (fn m e -> W.fmin m (N.abs (u - e) * c)) 1000000.0 edges;
  core = if hollow then 0.0 else if near < (if candidate then 0.42 else 0.84) then 1.0 else (if candidate then 0.05 else 0.08);
  lower = W.fmin h (bot + (if candidate then 0.2 else 0.4));
  top = W.fmax lower (h - (if and candidate (core == 0.0) then 0.26 else (if candidate then 0.4 else 0.6)));
  [(bot, lower, 1.0), (lower, top, core), (top, h, 1.0)].
layers : Bool -> F64 -> F64 -> F64 -> F64 -> F64 -> List (F64, F64, F64) .
layers candidate s =
  open = openings s;
  edges = [0.0, 1.0] + (if candidate then List.concat (List.map (fn lr -> (l, r) = lr; [l, r]) open) else []);
  fn u c h bot -> stripLayers candidate open edges u c h bot.

> root = R.modelDir "models/bolted-glider-light/shell" "wing-study.sol";
  source = W.mainBody (readPath "{root}/../../bolted-glider-balanced/wing-right.coscad");
  sts = W.stations source;
  _ = W.writeFrames root source (List.concat (List.map (cutsFor sts) W.ribPairs));
  _ = W.report sts (layers False) (layers True);
  Unit.
