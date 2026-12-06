# Three-plate captive display mechanism. Dimensions in mm.
# Run from the CoScad root or this directory: sol build.sol
N = use "../../lib/num".
R = use "../../lib/root".

# Python str() of a number: integers print bare, other floats as repr.
ps : F64 -> String .
ps x = n = Num.floor x; if F64.ofInt n == x then str n else N.repr x.
disk : F64 -> F64 -> F64 -> F64 -> F64 -> String .
disk r h x y z = "(zcyl " + ps r + " " + ps h + " |> move " + ps x + " " + ps y + " " + N.repr (z + h / 2.0) + ")".
box : F64 -> F64 -> F64 -> F64 -> F64 -> F64 -> String .
box w d h x y z = "(box " + ps w + " " + ps d + " " + ps h + " |> move " + ps x + " " + ps y + " " + N.repr (z + h / 2.0) + ")".
poly : List (F64, F64) -> F64 -> String .
poly pts h = "(⮕ " + ps h + " (poly " + Str.join " " (List.map (fn p -> (x, y) = p; N.fixed 4 x + " " + N.fixed 4 y) pts) + "))".
union parts = "(" + Str.join " ⊕ " parts + ")".
hull a b = "(" + a + " ⇓ " + b + ")".
move : String -> F64 -> F64 -> F64 -> String .
move s x y z = "(" + s + " |> move " + ps x + " " + ps y + " " + ps z + ")".
m1 = 0.0 - 1.0.

# Thin, long spiral for low resistance; motion limited by closed carriage slots.
pts = List.concat (List.map (fn sd -> (side, indices) = sd;
    List.map (fn i -> a = (3.0 * N.pi * F64.ofInt i) / 500.0; r = 8.0 + F64.ofInt (48 * i) / 500.0 + side * 0.45; (r * N.cos a, r * N.sin a)) indices)
  [(1.0, List.range 0 500), (m1, List.rev (List.range 0 500))]).
drive : F64 -> F64 -> F64 -> String .
drive r flat h = "(" + disk r h 0.0 0.0 0.0 + " ∩ " + box 24.0 24.0 h (flat - 12.0) 0.0 0.0 + ")".
rotor = union [poly pts 1.2, disk 8.6 2.0 0.0 0.0 0.0, move (drive 7.0 5.7 4.0) 0.0 0.0 2.0, disk 4.0 1.2 (0.0 - 57.0) 0.0 0.0] + " ⊖ " + disk 3.8 8.0 0.0 0.0 m1 + " ⊖ " + disk 2.15 4.0 (0.0 - 57.0) 0.0 m1.

bigR = 36.0.
gmod = 3.0.
n = 24.
nf = 24.0.
alpha = N.radians 20.0.
rb = bigR * N.cos alpha.
radii = [bigR - 1.25 * gmod] + List.map (fn j -> rb + ((bigR + gmod - rb) * F64.ofInt j) / 6.0) (List.range 0 6).
fmin : F64 -> F64 -> F64 .
fmin a b = if a < b then a else b.
gear = List.concat (List.map (fn i ->
    List.concat (List.map (fn sd -> (side, rs) = sd;
      List.map (fn r ->
        a = N.acos (fmin 1.0 (rb / r));
        ang = ((F64.ofInt i + 0.5) * 2.0 * N.pi) / nf + side * (N.pi / (2.0 * nf) + N.tan alpha - alpha - N.tan a + a);
        (r * N.cos ang, r * N.sin ang)) rs)
    [(m1, radii), (1.0, List.rev radii)]))
  (List.range 0 (n - 1))).
pinion = union [poly gear 4.0 + " ⊖ " + drive 7.2 5.9 4.0, disk 5.8 3.0 0.0 0.0 4.0 + " ⊖ " + disk 3.8 5.0 0.0 0.0 3.0].
teeth = List.concat (List.map (fn i ->
    List.map (fn ys -> (y, side) = ys; (F64.ofInt i * N.pi * gmod + side * ((N.pi * gmod) / 4.0 - 0.15 + (y - bigR) * N.tan alpha), y))
      [(39.75, m1), (33.3, m1), (33.3, 1.0), (39.75, 1.0)])
  (List.range (0 - 7) 7)).
rack = [(0.0 - 70.0, 54.0), (0.0 - 70.0, 39.75)] + teeth + [(70.0, 39.75), (70.0, 54.0)].
car = List.fold (fn acc x -> acc + " ⊖ " + hull (disk 3.3 6.0 (x - 4.7) 47.0 m1) (disk 3.3 6.0 (x + 4.7) 47.0 m1)) (poly rack 4.0) [0.0 - 45.0, 45.0].
# Platform supports lie outside spring footprint; track sits above spring.
posts = [(0.0 - 45.0, 47.0), (45.0, 47.0), (0.0, 0.0 - 60.0)].
postParts : (F64, F64) -> String .
postParts xy =
  (x, y) = xy;
  pad = if y < 0.0 then " ⊕ " + box 14.0 8.0 6.5 x y 3.0 else "";
  # Small crush ribs enter progressively and engage only the stationary cover.
  ribs = Str.join "" (List.map (fn dx -> " ⊕ " + hull (disk 0.17 0.2 (x + dx) y 10.3) (disk 0.06 0.2 (x + dx) y 14.6)) [0.0 - 2.95, 2.95]);
  pad + " ⊕ " + disk 3.0 12.0 x y 3.0 + ribs.
base0 = union ([box 152.0 128.0 3.0 0.0 0.0 0.0, disk 3.45 8.0 0.0 0.0 3.0, disk 1.85 1.5 (0.0 - 57.0) 0.0 3.0] + List.map (fn x -> box 30.0 11.0 2.0 x 49.0 3.0) [0.0 - 54.0, 54.0]).
# Stop feet on stationary outboard pads establish axial clearance.
base = base0 + Str.join "" (List.map postParts posts) + Str.join "" (List.map (fn x -> " ⊕ " + box 5.0 5.0 6.5 x 58.0 3.0) [0.0 - 69.0, 69.0]).
cover0 = union [box 144.0 9.0 5.0 0.0 57.0 0.0, box 100.0 10.0 5.0 0.0 47.0 0.0, box 12.0 126.0 5.0 0.0 (0.0 - 3.0) 0.0, disk 11.0 5.0 0.0 0.0 0.0, box 10.0 12.0 5.0 (0.0 - 45.0) 52.0 0.0, box 10.0 12.0 5.0 45.0 52.0 0.0] + " ⊖ " + disk 6.08 7.0 0.0 0.0 m1.
# Close sliding fit over most of the hole, with entry chamfer.
cover = cover0 + Str.join "" (List.map (fn xy -> (x, y) = xy; " ⊖ " + disk 3.05 7.0 x y m1 + " ⊖ " + disk 3.40 0.8 x y (0.0 - 0.1)) posts).

save root name s = writePath "{root}/{name}.coscad" ("main = " + s + "\n").
> root = R.modelDir "models/captive-spring-demo/three-bed" "build.sol";
  _ = save root "bed-1-base" base;
  _ = save root "bed-2-drive" (union [rotor, move pinion 101.0 0.0 0.0]);
  save root "bed-3-cover-rack" (union [cover, move car 0.0 43.0 0.0]).
