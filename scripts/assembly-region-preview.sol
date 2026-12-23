# Render an XY preview report from "coscad stress ... --bonded ... --preview".
J = use "std/jsondoc".
N = use "../models/lib/num".
T = use "../models/lib/tools".
field key obj = T.field key obj.
array key obj = unwrap (J.items (field key obj)).
number : J.Json -> F64 .
number j = case j of J.JNum n -> F64.ofInt n | J.JReal t -> unwrap (Try.parseF64 t) | _ -> error "expected a number".
# Coordinates keep the text form of the earlier reports: a whole value as an integer,
# 0.1 <= |x| < 1e7 in positional digits, anything else as d.ddde-n.
show : F64 -> String .
show x =
  whole = Num.floor x;
  (d0, e10) = if x == 0.0 then ("0", 1) else N.reprDigits (N.abs x);
  d1 = N.dropTrailingZeros d0;
  d = if d1 == "" then "0" else d1;
  sign = if x < 0.0 then "-" else "";
  if F64.ofInt whole == x then str whole
  else if e10 >= 0 and e10 <= 7 then N.positional (x < 0.0) d e10
  else sign + N.take 1 d + "." + (if String.len d == 1 then "0" else N.drop 1 d) + "e" + str (e10 - 1).
fmin : F64 -> F64 -> F64 .
fmin a b = N.fmin a b.
fmax : F64 -> F64 -> F64 .
fmax a b = N.fmax a b.
text key obj = unwrap (J.text (field key obj)).
xml s = s |> String.replace "&" "&amp;" |> String.replace "<" "&lt;" |> String.replace ">" "&gt;" |> String.replace "\"" "&quot;" |> String.replace "'" "&#x27;".
cellXY : J.Json -> (F64, F64) .
cellXY pair = case unwrap (J.items pair) of
    [x,y] -> (number x,number y)
  | _ -> error "expected an XY cell corner".
bodyCells body = List.map cellXY (array "xy_footprint_mm" body).
height : J.Json -> F64 .
height body = number (field "xy_cell_mm" body).
bounds : J.Json -> List (F64, F64, F64, F64) .
bounds body = h = height body;
  List.map (fn point -> (x,y) = point; (x,y,x+h,y+h)) (bodyCells body).
merge : (F64, F64, F64, F64) -> (F64, F64, F64, F64) -> (F64, F64, F64, F64) .
merge first second =
  (x,y,r,t) = first; (a,b,c,d) = second;
  (fmin x a, fmin y b, fmax r c, fmax t d).
viewBox bodies = case List.concat (List.map bounds bodies) of
    first :: rest -> (l,b,r,t) = List.fold merge first rest;
      "{show (l - 2.0)} {show (0.0 - t - 2.0)} {show (r - l + 4.0)} {show (t - b + 4.0)}"
  | [] -> error "empty geometry footprint".
bodyPath index body =
  h = height body;
  path = String.join " " (List.map (fn point -> (x,y) = point; "M{show x},{show (0.0 - y)}h{show h}v{show (0.0 - h)}h{show (0.0 - h)}z") (bodyCells body));
  color = case (index - 3 * (index / 3)) of 0 -> "#9bc8d2" | 1 -> "#e4ba94" | _ -> "#b6c6a8";
  title = xml (text "instance" body);
  "<path d=\"{path}\" fill=\"{color}\" opacity=\".65\"><title>{title}</title></path>".
corner j = case unwrap (J.items j) of
    [x,y,z] -> "{show (number x)},{show (0.0 - number y)}"
  | _ -> error "expected XYZ face corner".
regionPolygons region =
  role = text "role" region;
  color = case role of "support" -> "#225baf" | "load" -> "#bd3027" | _ -> "#188148";
  title = xml role + " on " + xml (text "instance" region);
  List.map (fn face ->
    points = String.join " " (List.map corner (unwrap (J.items face)));
    "<polygon points=\"{points}\" fill=\"{color}\" stroke=\"{color}\" stroke-width=\".5\"><title>{title}</title></polygon>") (array "faces_mm" region).
render preview =
  bodies = array "geometry" preview;
  header = "<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"{viewBox bodies}\">";
  paths = List.zip (List.range 0 (List.len bodies - 1)) bodies |> List.map (fn p -> (i,b) = p; bodyPath i b);
  polygons = List.concat (List.map regionPolygons (array "regions" preview));
  String.join "\n" (List.concat [[header,"<title>Assembly regions in the analysis XY plane</title>"],paths,polygons,["</svg>",""]]).
renderFile input output =
  # POSIX test follows symlinks and compares inode identity, including hard links.
  ProcessResult status _ message = unwrap (Proc.query (ProcessSpec ["test",input,"-ef",output] "" [] "" 0));
  case status of
    0 -> error "choose a separate output file"
  | 1 -> report = unwrap (J.parse (readPath input)); writePath output (render (field "preview" report))
  | _ -> error "file comparison failed: {message}".
> case args Unit of [input,output] -> renderFile input output | _ -> error "usage: assembly-region-preview.sol REPORT SVG".
