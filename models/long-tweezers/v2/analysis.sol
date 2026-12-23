# Operating points of the long tweezers v2 from the three unit-load FEA cases (2026-11-29).
# Both arms are loaded (1 N per arm); arm A (y > 0) is measured.
#
# The cases of fea/cases.json (one source, fea.coscad, one mesh):
#   close  1 N total pressing the finger pads inward
#   tip    1 N pushing the jaw face outward (the reaction when the jaws pinch something)
#   side   1 N on the jaw along z (scissoring, out of the bed plane)
#
# Linear elasticity, so any state is F * close + P * tip. With the jaws touching (inner faces moved by
# the rest half-gap g): F * cF - P * cP = g, so F = (g + P * cP) / cF. Stresses superpose cell by
# cell; cells within 4 mm (along the arm) of a point load or on the clamped stub are left out (point-load
# singularities and the artificial clamp), as the stress command's notes ask.
#
#   coscad stress fea.coscad -o fea/cases.json --full
#   sol analysis.sol
# jq extracts the nodes and cells (the reports are just over Sol's 16 MB JSON limit).
N = use "../../lib/num".

jq filter file = ProcessResult code stdout err = unwrap (Proc.query (ProcessSpec ["jq", "-r", filter, file] "" [] "" 0));
  if code == 0 then stdout else error "jq on {file}: {err}".
# Large extractions go through a file: process captures stop at 1 MiB.
jqFile filter file out = ProcessResult code _ err = unwrap (Proc.query (ProcessSpec ["sh", "-c", "jq -r \"$1\" \"$2\" > \"$3\"", "jq", filter, file, out] "" [] "" 0));
  if code == 0 then unwrap (Try.readPath out) else error "jq on {file}: {err}".
nums : String -> List F64 .
nums line = List.map (fn w -> unwrap (Try.parseF64 w)) (String.words line).
rows : String -> List (List F64) .
rows text = List.map nums (List.filter (fn l -> l != "") (String.lines text)).
mean : List F64 -> F64 .
mean xs = if List.len xs == 0 then error "no nodes" else List.fold (fn a x -> a + x) 0.0 xs / F64.ofInt (List.len xs).

# Jaw inner face: nodes 290..305 mm along, within 0.7 mm of the inner edge line, mid-height.
inner : F64 -> F64 .
inner x = 1.25 + (12.5 - 1.25) * (x - 18.0) / (285.0 - 18.0).
report = "fea/cases.json".
inCase name = ".cases[] | select(.name == \"{name}\") | ".
jawFilter = ".nodes[] | select(.position_mm[0] >= 290 and .position_mm[0] <= 305 and .position_mm[2] >= 3 and .position_mm[2] <= 7) | \"\\(.position_mm[0]) \\(.position_mm[1]) \\(.displacement_mm[1]) \\(.displacement_mm[2])\"".
jaw : String -> Int -> F64 .
jaw name axis = rs = List.filter (fn r -> N.abs ((r ! 1) - inner (r ! 0)) <= 0.7) (rows (jq (inCase name + jawFilter) report));
  mean (List.map (fn r -> r ! axis) rs).
cellFilter = ".cells[] | \"\\(.centre_mm[0]) \\(.centre_mm[1]) \\(.centre_mm[2]) \\(.xx_yy_zz_xy_yz_zx_mpa | map(tostring) | join(\" \"))\"".
loadFilter = ".loads[] | .where".

vm : List F64 -> F64 .
vm s = sxx = s ! 0; syy = s ! 1; szz = s ! 2; sxy = s ! 3; syz = s ! 4; szx = s ! 5;
  Num.sqrt (0.5 * ((sxx - syy) * (sxx - syy) + (syy - szz) * (syy - szz) + (szz - sxx) * (szz - sxx)) + 3.0 * (sxy * sxy + syz * syz + szx * szx)).
# Load stations from design.sol: pads at 114..162, jaw at 291, 297.5, 304; the stub ends at 18.
stations = [114.0, 126.0, 138.0, 150.0, 162.0, 291.0, 297.5, 304.0].
counted : List F64 -> Bool .
counted r = x = r ! 0; if x < 12.0 then False else List.all (fn s -> N.abs (x - s) >= 4.0) stations.
combine : List F64 -> List F64 -> F64 -> F64 -> List F64 .
combine c t f p = List.map (fn i -> f * (c ! i) + p * (t ! i)) (List.range 0 5).
better : F64 -> F64 -> (F64, List F64) -> List F64 -> List F64 -> (F64, List F64) .
better f p acc c t = (best, at) = acc; v = vm (combine (List.drop 3 c) (List.drop 3 t) f p);
  if v > best then (v, c) else acc.
peak : List (List F64) -> List (List F64) -> F64 -> F64 -> (F64, List F64) .
peak cs ts f p = List.fold (fn acc pair -> (c, t) = pair; if counted c then better f p acc c t else acc) (0.0, []) (List.zip cs ts).
fx : F64 -> String .
fx x = N.fixed 1 x.
fx2 : F64 -> String .
fx2 x = N.fixed 2 x.

> cF = 0.0 - jaw "close" 2;
  cP = jaw "tip" 2;
  cZ = jaw "side" 3;
  g = inner 297.5;
  f0 = g / cF;
  cs = rows (jqFile (inCase "close" + cellFilter) report "fea/cells-close.txt");
  ts = rows (jqFile (inCase "tip" + cellFilter) report "fea/cells-tip.txt");
  u = if List.len cs != List.len ts then error "the two meshes differ" else Unit;
  u1 = print "jaw closes {fx2 cF} mm per N on the pads; opens {fx2 cP} mm per N pinch; moves {fx2 cZ} mm per N sideways (z)";
  u2 = print "rest half-gap at the jaw {fx2 g} mm: the jaws touch with {fx f0} N on the pads";
  table = List.map (fn p -> f = (g + p * cP) / cF; (v, at) = peak cs ts f p;
      "pinch {fx p} N: pads {fx f} N, peak von Mises {fx v} MPa at x {fx (at ! 0)} y {fx (at ! 1)} z {fx (at ! 2)}, safety {fx (50.0 / v)}") [0.0, 1.0, 2.0, 3.0, 4.0, 5.0];
  v = List.map print table;
  print "lever: each extra N on the pads adds {fx2 (cF / cP)} N at the jaw".
