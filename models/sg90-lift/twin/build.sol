# Two-start trapezoidal screw. Heights and radii are in mm.
N = use "../../lib/num".
R = use "../../lib/root".
point : F64 -> F64 -> Int -> String .
point z clearance i =
  angle = (2.0 * N.pi * F64.ofInt i) / 80.0;
  axial = z - Num.div (20 * i) 80 + 5.0;
  phase = N.abs (axial - 10.0 * F64.ofInt (Num.floor (axial / 10.0)) - 5.0);
  radius = 4.0 + clearance + N.clamp 0.0 1.5 (3.0 - phase);
  N.fixed 4 (radius * N.cos angle) + " " + N.fixed 4 (radius * N.sin angle).
section : F64 -> Int -> String .
section clearance step =
  z = Num.div step 2;
  N.trim z + " (poly " + Str.join " " (List.map (point z clearance) (List.range 0 79)) + ")".
thread : Int -> F64 -> String .
thread height clearance = "loft " + Str.join " " (List.map (section clearance) (List.range 0 (height * 2))).
> dir = R.modelDir "models/sg90-lift/twin" "build.sol";
  source = readPath "{dir}/plate.template" |> Str.replace "MALE_THREAD" (thread 91 0.0) |> Str.replace "NUT_PROFILE" (thread 14 0.35);
  _ = writePath "{dir}/plate.coscad" source;
  pair = source |> Str.replace "journal = zcyl 3 5.8 |> move 0 0 97.8" "journal = zcyl 3 11.8 |> move 0 0 100.8";
  defs = List.filter (fn line -> not (Str.startsWith "main =" line)) (Str.lines pair);
  writePath "{dir}/tall-screws.coscad" (Str.join "\n" defs + "\nmain = screw ⊕ (screw |> move 25 0 0)\n").
