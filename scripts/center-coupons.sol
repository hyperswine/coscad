# Center either a single vertical shelf rail or a pair of Tesseract thread coupons.
# The bed mesh is moved so its footprint is centred at (128, 128) and it rests on z = 0;
# the manifest's placements follow. One transaction: both files change together, and
# only if neither changed while it ran.
C = use "sol/lib/cli".
P = use "sol/lib/proc".
J = use "std/jsondoc".
N = use "../models/lib/num".
Stl = use "lib/stl".
field name obj = unwrap (J.get name obj).
items name obj = unwrap (J.items (field name obj)).
realOf : J.Json -> F64 .
realOf j = case j of J.JNum n -> F64.ofInt n | J.JReal t -> unwrap (Try.parseF64 t) | _ -> error "expected a number".
number : String -> J.Json -> F64 .
number name obj = realOf (field name obj).
check value message = if value then Unit else error message.
noWarnings v = case items "warnings" (field "printability" v) of [] -> True | _ -> False.
center : unsafe String -> String -> Unit .
center root mode =
  rail = mode == "rail";
  _ = check (rail or mode == "thread") "expected rail or thread";
  stem = if rail then "fit" else "thread-fit";
  count = if rail then 1 else 2;
  file = "{root}/{stem}_manifest.json";
  mesh = "{root}/{stem}_bed1.stl";
  data = unwrap (J.parse (readPath file));
  variants = items "variants" data;
  beds = items "beds" data;
  _ = check (List.len beds == 1) "expected one bed";
  positions = items "placements" (beds ! 0);
  _ = check (List.len positions == count) "unexpected placement count";
  _ = check (List.all noWarnings variants) "printability warning";
  _ = if rail then check (List.len variants == 1 and field "down" (variants ! 0) == J.JStr "lft"
       and field "footprint" (variants ! 0) == J.nums [20,20,50]) "expected one upright 20 x 20 x 50 rail" else Unit;
  facets = Stl.load mesh;
  _ = check (Stl.watertight facets and Stl.components facets == count)
            "{mesh}: expected a watertight mesh in {count} piece(s)";
  b = Stl.bounds facets;
  delta = [128.0 - ((b ! 0) + (b ! 3)) / 2.0, 128.0 - ((b ! 1) + (b ! 4)) / 2.0, 0.0 - (b ! 2)];
  moved = if rail then [J.set "x" (J.JNum 118) (J.set "y" (J.JNum 118) (positions ! 0))] else
    List.map (fn p ->
      x = number "x" p + (delta ! 0);
      y = number "y" p + (delta ! 1);
      _ = check (x - 5.0 >= 18.0 and y - 5.0 >= 28.0 and x + number "w" p + 5.0 < 250.0 and y + number "d" p + 5.0 < 250.0)
                "centered thread coupon or brim leaves the usable bed";
      J.set "x" (J.JReal (N.repr x)) (J.set "y" (J.JReal (N.repr y)) p)) positions;
  bed = J.set "placements" (J.JArr moved) (beds ! 0);
  method = if rail then "centered single upright rail" else "centered two-part coupon";
  packing = J.JObj [("method",J.JStr method),("front_left_keepout_mm",J.nums [0,0,18,28])];
  updated = data |> J.set "beds" (J.JArr [bed]) |> J.set "packing" packing;
  _ = writeBytes mesh (Stl.encode (Stl.normals facets) (Stl.translate delta facets));
  _ = writePath file (J.pretty updated + "\n");
  print (if rail then "Centered upright 20 x 20 x 50 mm rail; re-slice before using its toolpath"
                 else "Centered two thread coupons; re-slice before using the toolpath").
entry : unsafe Unit -> Unit .
entry u =
  usage = "usage: center-coupons.sol rail|thread MODEL-DIR";
  argv = args Unit;
  if List.has "--help" argv or List.has "-h" argv then print usage else
    opts = unwrap (C.parse [] argv);
    case C.operands opts of
      [mode,dir] -> center (Str.trim (unwrap (P.output (Proc.query (P.spec ["realpath",dir]))))) mode
    | _ -> error usage.
> entry Unit.
