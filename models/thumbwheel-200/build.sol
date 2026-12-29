# Three-plate captive display mechanism. Dimensions in mm.
# Run from the CoScad root or this directory: sol build.sol
N = use "../lib/num".
R = use "../lib/root".

# Python str() of a number: integers print bare, other floats as repr.
ps : F64 -> String .
ps x = N.ps x.
disk : F64 -> F64 -> F64 -> F64 -> F64 -> String .
disk r h x y z = "(zcyl " + ps r + " " + ps h + " |> move " + ps x + " " + ps y + " " + N.repr (z + h / 2.0) + ")".
box : F64 -> F64 -> F64 -> F64 -> F64 -> F64 -> String .
box w d h x y z = "(box " + ps w + " " + ps d + " " + ps h + " |> move " + ps x + " " + ps y + " " + N.repr (z + h / 2.0) + ")".
poly : List (F64, F64) -> F64 -> String .
poly pts h = "(⮕ " + ps h + " (poly " + String.join " " (List.map (fn p -> (x, y) = p; N.fixed 4 x + " " + N.fixed 4 y) pts) + "))".
union parts = "(" + String.join " ⊕ " parts + ")".
move : String -> F64 -> F64 -> F64 -> String .
move s x y z = "(" + s + " |> move " + ps x + " " + ps y + " " + ps z + ")".
m1 = 0.0 - 1.0.

bigR = 15.0.
gmod = 1.5.
n = 20.
nf = 20.0.
alpha = N.radians 20.0.
rb = bigR * N.cos alpha.
radii = [bigR - 1.25 * gmod] + List.map (fn j -> rb + ((bigR + gmod - rb) * F64.ofInt j) / 6.0) (List.range 0 6).
fmin : F64 -> F64 -> F64 .
fmin a b = N.fmin a b.
gear = List.concat (List.map (fn i ->
    List.concat (List.map (fn sd -> (side, rs) = sd;
      List.map (fn r ->
        a = N.acos (fmin 1.0 (rb / r));
        ang = ((F64.ofInt i + 0.5) * 2.0 * N.pi) / nf + side * (N.pi / (2.0 * nf) + N.tan alpha - alpha - N.tan a + a);
        (r * N.cos ang, r * N.sin ang)) rs)
    [(m1, radii), (1.0, List.rev radii)]))
  (List.range 0 (n - 1))).
# Fixed guide posts bear against the square ends of a closed rack slot.
travel = 200.0.
postOffset = 10.0.
postRadius = 2.0.
slotLength = travel + 2.0 * (postOffset + postRadius).
base = union ([box 242.0 23.0 3.0 0.0 21.0 0.0, disk 21.0 3.0 0.0 0.0 0.0, disk 3.0 13.0 0.0 0.0 3.0] + List.map (fn x -> disk postRadius 8.4 x 24.0 3.0) [0.0 - postOffset, postOffset]).
pitch = N.pi * gmod.
tip = bigR + 1.25 * gmod.
root0 = bigR - 0.95 * gmod.
teeth = List.concat (List.map (fn i ->
    List.map (fn ys -> (y, side) = ys; (F64.ofInt i * pitch + side * (pitch / 4.0 - 0.11 + (y - bigR) * N.tan alpha), y))
      [(tip, m1), (root0, m1), (root0, 1.0), (tip, 1.0)])
  (List.range (0 - 25) 25)).
rack = [(0.0 - 120.0, 30.0), (0.0 - 120.0, tip)] + teeth + [(120.0, tip), (120.0, 30.0)].
car = poly rack 5.0 + " ⊖ " + box slotLength 4.55 8.0 0.0 24.0 m1.
# Integral scalloped wheel lies fully inside the pinion root diameter.
rim = List.map (fn i -> a = (F64.ofInt (i * 2) * N.pi) / 256.0; rr = 12.0 + 0.65 * N.cos (16.0 * a); (rr * N.cos a, rr * N.sin a)) (List.range 0 255).
wheel = union [poly gear 5.0, move (poly rim 5.0) 0.0 0.0 5.0] + " ⊖ " + disk 3.27 12.0 0.0 0.0 m1.
# Keeper bottoms on post tips in blind sockets, setting running clearance.
# Print both retainers upside down (closed face on bed).
keeper = List.fold (fn acc x -> acc + " ⊖ " + disk 2.01 3.2 x 0.0 1.0) (box 27.0 8.0 4.0 0.0 0.0 0.0) [0.0 - 10.0, 10.0].
cap = disk 5.3 4.0 0.0 0.0 0.0 + " ⊖ " + disk 3.01 2.9 0.0 0.0 1.3.

save root name s = writePath "{root}/{name}.coscad" ("main = " + s + "\n").
checkTravel u =
  if slotLength / 2.0 - postRadius - postOffset != 100.0 then error "slot must give 200 mm travel"
  else if not (25.0 * pitch - 100.0 > 3.0 * pitch) then error "rack too short for the travel"
  else Unit.

> root = R.modelDir "models/thumbwheel-200" "build.sol";
  checkTravel Unit;
  save root "base" base;
  save root "rack" car;
  # The three controls by name, for the build plan (scripts/manual-parts.sol).
  writePath "{root}/controls-parts.coscad" ("wheel = " + wheel + "\nkeeper = " + keeper + "\ncap = " + cap + "\nmain = wheel\n") >>
  save root "controls" (union [wheel, move keeper 36.0 0.0 0.0, move cap 0.0 24.0 0.0]).
