# Bed limits from a Bambu Studio machine preset (models/presets/<printer>/machine.json).
# Why a profile differs from the published volume: models/presets/README.md.
#
#   Bed = use "lib/bed".          (from models/print.sol)
#   lim = Bed.limits machine
#   zone = Bed.region lim filamentCount
#
# printable_area is a list of "0x0" corners. printable_height is one number.
# A trailing space on a corner is trimmed. When the preset lists a printable
# area per extruder (the X2D), a job with two or more filaments has to fit
# the overlap of those areas and the lower height. One filament keeps the
# whole bed: the driver does not yet know which nozzle will be loaded.
J = use "std/jsondoc".

text j = case J.text j of Ok t -> t | Err _ -> "".
items key obj = case J.get key obj |>? J.items of Ok xs -> xs | Err _ -> [].
field key obj = case J.get key obj of Ok v -> v | Err _ -> J.JNull.

asF64 : String -> J.Json -> F64 .
asF64 what j = case j of
    J.JNum n -> F64.ofInt n
  | J.JReal t -> unwrap (Try.parseF64 (Str.trim t))
  | _ ->
    t = Str.trim (text j);
    if t == "" then error "{what} is missing from the machine preset" else unwrap (Try.parseF64 t).

# "20.5x0" or "0x256 " -> (x, y). Split on 'x' (ASCII 120).
point : String -> String -> (F64, F64) .
point what spec = ws = List.filter (fn s -> Str.trim s != "") (Str.split 120 spec);
  if List.len ws != 2 then error "{what}: '{Str.trim spec}' is not an NxN bed point" else
  (asF64 what (J.JStr (ws ! 0)), asF64 what (J.JStr (ws ! 1))).

# One corner, or a comma-separated polygon "0x0,256x0,256x256,0x256".
polygon : String -> String -> List (F64, F64) .
polygon what spec = pts = List.map (fn s -> point what s) (Str.split 44 spec);
  if List.len pts == 0 then error "{what}: empty bed polygon" else pts.

bbox : List (F64, F64) -> (F64, F64, F64, F64) .
bbox pts = (x, y) = pts ! 0;
  List.fold (fn acc p -> (x0, y0, x1, y1) = acc; (px, py) = p;
    (if px < x0 then px else x0, if py < y0 then py else y0, if px > x1 then px else x1, if py > y1 then py else y1))
    (x, y, x, y) pts.

minF : List F64 -> F64 .
minF xs = List.fold (fn acc x -> if x < acc then x else acc) (xs ! 0) xs.

# w, d are the max corner, matching the bed print.sol used before this module
# (every current preset starts at 0,0). dual is set when per-extruder areas exist.
limits machine =
  area = List.map (fn j -> point "printable_area" (text j)) (items "printable_area" machine);
  u0 = if List.len area == 0 then error "the machine preset has no printable_area" else Unit;
  (bx0, by0, bx1, by1) = bbox area;
  u1 = if bx0 > 0.0 or by0 > 0.0 then error "printable_area does not include the origin" else Unit;
  z = asF64 "printable_height" (field "printable_height" machine);
  boxes = List.map (fn j -> bbox (polygon "extruder_printable_area" (text j))) (items "extruder_printable_area" machine);
  heights = List.map (fn j -> asF64 "extruder_printable_height" j) (items "extruder_printable_height" machine);
  both = List.len boxes > 0;
  (dx0, dy0, dx1, dy1) = if both then List.fold (fn acc b -> (a0, b0, a1, b1) = acc; (c0, d0, c1, d1) = b;
      (if c0 > a0 then c0 else a0, if d0 > b0 then d0 else b0, if c1 < a1 then c1 else a1, if d1 < b1 then d1 else b1))
      (boxes ! 0) boxes else (0.0, 0.0, bx1, by1);
  u2 = if both and (dx0 >= dx1 or dy0 >= dy1) then error "the machine preset's extruder areas do not overlap" else Unit;
  lowest = if List.len heights == 0 then z else minF heights;
  {w = bx1, d = by1, z = z, dual = both, x0 = dx0, y0 = dy0, x1 = dx1, y1 = dy1,
   zBoth = if lowest < z then lowest else z}.

# Rectangle and height a job of `filaments` filaments must fit.
region lim filaments =
  if filaments >= 2 and lim.dual then
    {x0 = lim.x0, y0 = lim.y0, x1 = lim.x1, y1 = lim.y1, z = lim.zBoth, shared = True}
  else {x0 = 0.0, y0 = 0.0, x1 = lim.w, y1 = lim.d, z = lim.z, shared = False}.

# 0.01 mm keeps a value that lands on the boundary inside. 0.02 mm over still fails.
slack = 0.01.
fitsXY x0 y0 x1 y1 zone = x0 >= zone.x0 - slack and y0 >= zone.y0 - slack and x1 <= zone.x1 + slack and y1 <= zone.y1 + slack.
fitsZ h zone = h <= zone.z + slack.
