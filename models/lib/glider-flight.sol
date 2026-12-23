# Integrate model-only relative extrusion from the centered, diagonal Mk3 plates.
N = use "num".
J = use "std/jsondoc".
Map = use "std/sortedmap".
O = use "std/option".
wrap : F64 -> F64 .
wrap a = a  -  2.0 * N.pi * F64.ofInt (Num.floor (a / (2.0 * N.pi))).
midpoint : String -> F64 -> F64 -> F64 -> F64 -> F64 -> F64 -> (F64, F64) .
midpoint cmd x y xx yy i j =
  if cmd == "G2" or cmd == "G3" then
    start = N.atan2 (0.0 - j) (0.0 - i);
    finish = N.atan2 (yy - (y+j)) (xx - (x+i));
    sign = if cmd == "G3" then 1.0 else 0.0 - 1.0;
    delta = wrap (sign * (finish - start));
    sweep = sign * (if delta == 0.0 then 2.0*N.pi else delta);
    r = N.hypot i j / sweep;
    (x+i+r*(N.sin (wrap (start+sweep)) - N.sin (wrap start)), y+j+r*(N.cos (wrap start) - N.cos (wrap (start+sweep))))
  else ((x+xx) / 2.0, (y+yy) / 2.0).
parseWord : String -> F64 .
parseWord s = unwrap (Try.parseF64 (if String.startsWith "-." s then "-0" + String.sub s 1 (String.len s) else if String.startsWith "." s then "0" + s else s)).
fields : List String -> Map.SortedMap String F64 .
fields words = List.fold (fn acc w ->
  k = String.sub w 0 1;
  if List.has k ["X","Y","Z","E","I","J"] then Map.insert k (parseWord (String.sub w 1 (String.len w))) acc else acc) Map.strings words.
get : Map.SortedMap String F64 -> String -> F64 -> F64 .
get m k fallback = case Map.get k m of O.Some v -> v | O.None -> fallback.
advance : (F64, F64, F64, Bool, F64, F64, F64, F64) -> String -> (F64, F64, F64, Bool, F64, F64, F64, F64) .
advance state line =
  (x,y,z,active,e,sx,sy,sz) = state;
  if String.startsWith "; FEATURE:" line then
    f = String.trim (String.sub line 10 (String.len line)); (x,y,z,f != "Custom" and not (String.startsWith "Support" f),e,sx,sy,sz)
  else if List.any (fn cmd -> String.startsWith cmd line) ["G0 ","G1 ","G2 ","G3 "] then
    case String.words (case String.split 59 line of first :: rest -> first | [] -> "") of
      cmd :: args -> m = fields args; xx = get m "X" x; yy = get m "Y" y; zz = get m "Z" z;
        w = get m "E" 0.0;
        if active and w > 0.0 and (x != xx or y != yy or Map.member "I" m or Map.member "J" m) then
          (mx,my) = midpoint cmd x y xx yy (get m "I" 0.0) (get m "J" 0.0);
          (xx,yy,zz,active,e+w,sx+w*mx,sy+w*my,sz+w*(zz - 0.1))
        else (xx,yy,zz,active,e,sx,sy,sz)
    | [] -> state
  else state.
fmin : F64 -> F64 -> F64 .
fmin a b = N.fminFirst a b.
fmax : F64 -> F64 -> F64 .
fmax a b = N.fmaxFirst a b.
bounds : (F64, F64, F64, F64, F64) -> String -> (F64, F64, F64, F64, F64) .
bounds b line = case String.words line of
  ["vertex",a,c,d] -> (lx,hx,ly,hy,lz) = b; x = unwrap (Try.parseF64 a); y = unwrap (Try.parseF64 c); z = unwrap (Try.parseF64 d);
    (fmin x lx,fmax x hx,fmin y ly,fmax y hy,fmin z lz)
  | _ -> b.
# A float as the old untyped JSON writer printed it: a whole value as an integer, else the
# shortest digits that read back, in exponent form (1.0e-2) below 0.1 and from 1e7 up.
shortest : F64 -> String .
shortest x =
  ax = N.abs x;
  (d0, e10) = N.reprDigits ax;
  d = N.dropTrailingZeros d0;
  if ax >= 0.1 and ax < 10000000.0 then N.positional (x < 0.0) d e10
  else (if x < 0.0 then "-" else "") + N.take 1 d + "." + (if String.len d == 1 then "0" else N.drop 1 d) + "e" + str (e10 - 1).
num : F64 -> J.Json .
num x = n = Num.floor x; if F64.ofInt n == x then J.JNum n else J.JReal (shortest x).
arr : List F64 -> J.Json .
arr xs = J.JArr (List.map num xs).
report : String -> F64 -> F64 -> F64 -> String .
report dir scale wing tail =
  (lx,hx,ly,hy,lz) = List.fold bounds (1e9,0.0 - 1e9,1e9,0.0 - 1e9,1e9) (String.lines (readPath "{dir}/glider.stl"));
  mac = (170.0 * scale) / 3.0; area = 110.0*85.0*scale*scale/1000000.0;
  factor = 0.26*0.8*0.8*0.65; neutral = (wing+factor*tail) / (1.0+factor);
  printers = List.map (fn p ->
    (_,_,_,_,e,sx,sy,sz) = List.fold advance (0.0,0.0,0.0,False,0.0,0.0,0.0,0.0) (String.lines (readPath "{dir}/{p}/slice/plate_1.gcode"));
    bx = sx / e  - 128.0 + (lx+hx) / 2.0; by = sy / e  - 128.0 + (ly+hy) / 2.0;
    y = (by - bx) / Num.sqrt 2.0; mass = e*N.pi*0.875*0.875*1.26/1000.0;
    cl = (0.6*(y - wing)) / (tail - wing);
    (p,J.JObj [("model_mass_g",num mass),("cg_xyz_mm",arr [(bx+by) / Num.sqrt 2.0,y,sz / e + lz]),
      ("cg_aft_of_nose_mm",num (y+130.5*scale)),("static_margin_percent",num (100.0*(neutral - y)/mac)),
      ("speed_at_cl_06_m_s",num (Num.sqrt (2.0*mass*0.00980665/(1.225*area*0.6)))),
      ("trim_tail_incidence_deg",num (cl/(0.8*0.26*0.060) - 0.65*(0.6 - cl)/0.075))])) ["a1","x1c"];
  J.pretty (J.JObj [("mac_mm",num mac),("neutral_y_mm",num neutral),("area_dm2",num (area*100.0)),
    ("target_cg_aft_of_nose_mm",arr (List.map (fn f -> neutral - f*mac+130.5*scale) [0.15,0.10])),("printers",J.JObj printers)]).
