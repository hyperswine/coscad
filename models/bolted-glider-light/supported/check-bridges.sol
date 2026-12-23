# Compare straight extruding moves labelled as bridges in the actual plates.
#   "$SOL" models/bolted-glider-light/supported/check-bridges.sol   (from the CoScad root or this directory)
N = use "../../lib/num".
R = use "../../lib/root".

# A G-code number as Python's float() reads it (".5", "-.5" and "1." included).
number : String -> F64 .
number s =
  case Try.parseF64 s of
    Ok v -> v
  | Err e ->
      t = if String.startsWith "-." s then "-0" + N.drop 1 s else if String.startsWith "." s then "0" + s else s;
      u = if String.endsWith "." t then t + "0" else t;
      case Try.parseF64 u of Ok v -> v | Err e2 -> error "bad G-code number: {s}".

hasAxis s = or (String.contains "X" s) (or (String.contains "Y" s) (String.contains "E" s)).
# Fold a move word into (x, y, e), as re.findall(r"([XYE])(-?[\d.]+)") reads
# it. Words the regex would read differently (axes glued to other text,
# exponents, malformed numbers) are refused rather than misread.
axisValue : String -> F64 .
axisValue word =
  rest = String.slice word 1 (String.len word);
  if or (hasAxis rest) (String.contains "e" rest) then error "unexpected G-code word: {word}" else number rest.
field : (F64, F64, F64) -> String -> (F64, F64, F64) .
field st word =
  (fx, fy, fe) = st;
  c = String.at word 0;
  # A bare axis letter (or letter and sign) is no match for the regex.
  if or (String.len word == 1) (and (String.len word == 2) (String.endsWith "-" word)) then st
  else if c == 88 then (axisValue word, fy, fe)
  else if c == 89 then (fx, axisValue word, fe)
  else if c == 69 then (fx, fy, axisValue word)
  else if hasAxis word then error "unexpected G-code word: {word}" else st.

fmax : F64 -> F64 -> F64 .
fmax a b = N.fmaxFirst a b.
# State: (x, y, bridge, longest, count >10 mm, mass).
step : (F64, F64, Bool, F64, Int, String) -> String -> (F64, F64, Bool, F64, Int, String) .
step st line =
  (x, y, bridge, longest, over, mass) = st;
  br = if String.startsWith "; FEATURE:" line then String.contains "bridge" (String.lower line) else bridge;
  moved = if or (String.startsWith "G0 " line) (String.startsWith "G1 " line) then
      command = case String.split 59 line of first :: others -> first | [] -> "";
      # Missing X or Y keep the previous position; a missing E extrudes nothing.
      (a, b, e) = List.fold field (x, y, 0.0) (String.words command);
      extrudes = and br (and (e > 0.0) (or (a != x) (b != y)));
      len = if extrudes then N.hypot (a - x) (b - y) else 0.0;
      (a, b, br,
       if extrudes then fmax longest len else longest,
       if and extrudes (len > 10.0) then over + 1 else over, mass)
    else (x, y, br, longest, over, mass);
  if String.contains "total filament weight [g]" line then
    (mx, my, mb, ml, mo, mm) = moved;
    parts = String.split 58 line;
    (mx, my, mb, ml, mo, String.trim (parts ! (List.len parts - 1)))
  else moved.

# Python's repr(round(v, 2)); an empty list reports the integer 0.
rounded : F64 -> String .
rounded v =
  s = N.stripZeros (N.fixed 2 v);
  if v == -1.0 then "0" else if String.contains "." s then s else s + ".0".

> root = R.modelDir "models/bolted-glider-light/supported" "check-bridges.sol";
  List.map (fn printer -> List.map (fn folder ->
      text = readPath "{root}/../{folder}/{printer}/slice/plate_1.gcode";
      (x, y, b, longest, over, mass) = List.fold step (0.0, 0.0, False, -1.0, 0, "") (String.lines text);
      print "{printer} {folder} max bridge move {rounded longest} mm; moves >10 mm {over} plate grams {mass}")
    ["tube/prototype", "supported"]) ["a1-wing-right", "p1s-wing-left"].
