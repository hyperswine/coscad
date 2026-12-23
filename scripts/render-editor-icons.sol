# Compile the catalog shapes and render the editor's SVG symbols as one batch.
# Each shape is compiled to STL and drawn as shaded, depth-sorted triangles from one shared
# camera, scale and light; the extension only loads the bundled SVGs and never runs a source.
C = use "sol/lib/cli".
J = use "std/jsondoc".
P = use "sol/lib/proc".
L = use "std/list".
O = use "std/order".
N = use "../models/lib/num".
Stl = use "lib/stl".
text key item = unwrap (J.text (unwrap (J.get key item))).
axisOf item = case J.get "axis" item of Ok (J.JStr a) -> a | _ -> "".

unit : List F64 -> List F64 .
unit v = n = Num.sqrt (Stl.dot v v); List.map (fn x -> x / n) v.
negate : List F64 -> List F64 .
negate v = List.map (fn x -> 0.0 - x) v.
escapeHtml : String -> String .
escapeHtml s = s |> String.replace "&" "&amp;" |> String.replace "<" "&lt;" |> String.replace ">" "&gt;"
  |> String.replace "\"" "&quot;" |> String.replace "'" "&#x27;".
hex2 : Int -> String .
hex2 n = Hex.encode (Bytes.putU8 n).
byDepth : (F64, a) -> (F64, a) -> O.Ordering .
byDepth a b = (da, x) = a; (db, y) = b; if da < db then O.Less else if da > db then O.Greater else O.Equal.
# The depth of a facet's centre along the view direction.
depth : List F64 -> List F64 -> F64 .
depth eye f = cs = Stl.corners f;
  centre = List.map (fn k -> ((cs ! 0) ! k + (cs ! 1) ! k + (cs ! 2) ! k) / 3.0) [0, 1, 2];
  Stl.dot centre eye.
badge : String -> String .
badge axis = color = if axis == "X" then "#dc5252" else if axis == "Y" then "#39a66d" else "#4b8ce8";
  "<rect x=\"99\" y=\"99\" width=\"26\" height=\"26\" rx=\"8\" fill=\"{color}\"/><text x=\"112\" y=\"118\" text-anchor=\"middle\" font-family=\"system-ui,sans-serif\" font-size=\"20\" font-weight=\"700\" fill=\"white\">{axis}</text>".

# One symbol: an orthographic view from (5, -7, 5), fitted into 100 of the 128 units.
render : List (List F64) -> String -> String -> String .
render facets title axis =
  eye = unit [5.0, 0.0 - 7.0, 5.0];
  right = unit (Stl.cross (negate eye) [0.0, 0.0, 1.0]);
  up = Stl.cross right (negate eye);
  b = Stl.bounds facets;
  mid = [((b ! 0) + (b ! 3)) / 2.0, ((b ! 1) + (b ! 4)) / 2.0, ((b ! 2) + (b ! 5)) / 2.0];
  project = fn p -> v = Stl.sub p mid; [Stl.dot v right, 0.0 - Stl.dot v up];
  flat = Stl.flatten (List.map (fn f -> List.map project (Stl.corners f)) facets);
  p0 = flat ! 0;
  box = List.fold (fn acc p -> [Stl.fmin (acc ! 0) (p ! 0), Stl.fmin (acc ! 1) (p ! 1), Stl.fmax (acc ! 2) (p ! 0), Stl.fmax (acc ! 3) (p ! 1)])
    [p0 ! 0, p0 ! 1, p0 ! 0, p0 ! 1] flat;
  scale = 100.0 / Stl.fmax ((box ! 2) - (box ! 0)) ((box ! 3) - (box ! 1));
  cx = ((box ! 0) + (box ! 2)) / 2.0;
  cy = ((box ! 1) + (box ! 3)) / 2.0;
  point = fn p -> q = project p; N.fixed 2 (((q ! 0) - cx) * scale + 64.0) + "," + N.fixed 2 (((q ! 1) - cy) * scale + 64.0);
  light = unit [0.0 - 3.0, 0.0 - 5.0, 8.0];
  shaded = List.filter (fn pair -> (n, f) = pair; Stl.dot n eye > 0.0000001) (List.zip (Stl.normals facets) facets);
  ordered = L.sortWith byDepth (List.map (fn pair -> (n, f) = pair; (depth eye f, pair)) shaded);
  polygon = fn entry -> (d, pair) = entry; (n, f) = pair;
    brightness = 0.53 + 0.47 * Stl.fmax 0.0 (Stl.dot n light);
    color = "#" + String.join "" (List.map (fn v -> hex2 (Num.round (v * brightness))) [250.0, 185.0, 64.0]);
    points = String.join " " (List.map point (Stl.corners f));
    "<polygon points=\"{points}\" fill=\"{color}\" stroke=\"{color}\" stroke-width=\"0.35\" stroke-linejoin=\"round\"/>";
  head = "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"128\" height=\"128\" viewBox=\"0 0 128 128\" role=\"img\"><title>{escapeHtml title}</title>";
  tail = if axis == "" then ["</svg>", ""] else [badge axis, "</svg>", ""];
  String.join "\n" ([head] + List.map polygon ordered + tail).

stage compiler tmp item =
  name = text "id" item;
  _ = if name == "" or List.has name [".",".."] or String.contains "/" name then error "invalid shape ID" else Unit;
  file = "{tmp}/{name}.coscad";
  _ = unwrap (P.output (Proc.query (P.withStdin ("main = " + text "source" item + "\n") (P.spec ["sh","-c","cat > \"$1\"","sh",file]))));
  _ = unwrap (P.output (Proc.query (P.spec [compiler,"stl",file,"-o","{tmp}/{name}.stl"])));
  name.
draw root opts compiler =
  catalog = C.valueOr "{root}/vscode/shape-icons.json" "catalog" opts;
  destination = C.valueOr "{root}/vscode/assets/shapes" "output" opts;
  rows = unwrap (J.items (unwrap (J.parse (readPath catalog))));
  tmp = tempDir "coscad-editor-icons";
  names = List.map (stage compiler tmp) rows;
  svgs = List.map (fn item -> render (Stl.load "{tmp}/{text "id" item}.stl") (text "title" item) (axisOf item)) rows;
  _ = unwrap (P.output (Proc.query (P.spec ["mkdir","-p",destination])));
  _ = List.map (fn pair -> (name, svg) = pair; writePath "{destination}/{name}.svg" svg) (List.zip names svgs);
  print "Rendered {List.len names} bundled shape symbols".
> usage = "usage: render-editor-icons.sol --coscad PATH [--catalog FILE] [--output DIR]";
  argv = args Unit;
  if List.has "--help" argv or List.has "-h" argv then print usage else
    opts = unwrap (C.parse [C.Option "coscad" "" C.One,C.Option "catalog" "" C.One,C.Option "output" "" C.One] argv);
    exe = C.valueOr "" "coscad" opts;
    root = case unwrap (Env.get "COSCAD_ICON_ROOT") of EnvText path -> path | EnvMissing -> ".";
    if C.operands opts == [] and exe != "" then draw root opts exe else error usage.
