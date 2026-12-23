# Generate a tapered carry-through, two skins and intersecting spar/rib webs.
N = use "../../lib/num".
fmt = N.trim.
post : F64 -> F64 -> F64 -> F64 -> F64 -> String .
post r h x y z = "(zcyl " + fmt r + " " + fmt h + " |> move " + fmt x + " " + fmt y + " " + fmt z + ")".
mid : F64 -> F64 .
mid x = (x - 3.0)*0.1 - 4.0.
leading : F64 -> F64 .
leading x = (x - 3.0)*85.0/110.0 - 40.0.
height : F64 -> F64 .
height x = 3.0 + 3.0*N.clamp 0.0 1.0 ((20.0 - x) / 17.0).
edge : F64 -> F64 -> String .
edge x y = post 1.5 (height x) x y (mid x).
# The thicker section continues into the fuselage at constant root thickness.
root = String.join " ⇓ " [post 1.5 6.0 0.0 (0.0 - 40.0) (0.0 - 4.0),post 1.5 6.0 0.0 45.0 (0.0 - 4.0),edge 3.0 (0.0 - 40.0),edge 3.0 45.0,edge 20.0 (leading 20.0),edge 20.0 45.0].
# Each trapezoidal bay leaves a full-depth web at either span station.
# Fixed fractional chord stations keep the spars continuous through the ribs.
bayPoint : F64 -> F64 -> F64 -> String .
bayPoint x fraction inset =
  y = leading x + (45.0 - leading x)*fraction + inset;
  post 0.12 (height x - 1.20) x y (mid x).
cell : F64 -> F64 -> Int -> String .
cell a b j =
  lo = Num.div j 10; hi = Num.div (j+1) 10;
  String.join " ⇓ " [bayPoint a lo 0.65,bayPoint a hi (0.0 - 0.65),bayPoint b lo 0.65,bayPoint b hi (0.0 - 0.65)].
bay : F64 -> F64 -> List String .
bay a b = List.map (fn j -> "(" + cell a b j + ")") (List.range 0 9).
> source = String.lines (readPath "../glider.coscad");
  prefix = List.filter (fn s -> not (String.startsWith "cell" s or String.startsWith "lightR =" s or String.startsWith "wings =" s or String.startsWith "main =" s)) source;
  ranges = [(7.0,19.4),(20.6,34.0),(35.2,49.0),(50.2,64.0),(65.2,79.0),(80.2,92.0)];
  cutters = List.concat (List.map (fn r -> (a,b)=r; bay a b) ranges);
  defs = String.join "\n" prefix + "\nroot = " + root + "\nlightR = (wingR ⊕ root) ⊖ (" + String.join " ⊕ " cutters + ")\n";
  end = List.filter (fn s -> String.startsWith "wings =" s or String.startsWith "main =" s) source;
  writePath "glider.coscad" (defs + String.join "\n" end + "\n").
