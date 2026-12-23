# Write the A1 globe's CoScad source (globe.coscad) and design.json.
#
# The land relief comes from hand-drawn simplified longitude/latitude outlines
# (illustrative, not a geographic dataset). The original generator triangulated each
# outline and kept the triangles inside it; those triangles are listed below in the
# same order and orientation, so the source text is unchanged. Changing an outline
# now means listing its new triangles here. Each corner becomes a tiny box on a
# 100 mm ray from the globe centre; awk does the trigonometry and the fixed six-place
# formatting with the platform libm, as the original generator did.
#
#   sol generate.sol [--source-only]
C = use "sol/lib/cli".
J = use "std/jsondoc".
P = use "sol/lib/proc".
W = use "workflow".
N = use "../lib/num".
# Outline name, then three corners as longitude and latitude in degrees.
triangles = [
  "north_america -168 70 -164 60 -145 69",
  "north_america -126 73 -145 69 -140 59",
  "north_america -126 73 -140 59 -125 49",
  "north_america -126 73 -125 49 -100 74",
  "north_america -100 74 -125 49 -117 31",
  "north_america -100 74 -117 31 -80 66",
  "north_america -80 66 -117 31 -77 35",
  "north_america -80 66 -77 35 -65 45",
  "north_america -80 66 -65 45 -58 53",
  "north_america -83 10 -87 20 -94 16",
  "north_america -94 16 -87 20 -105 23",
  "north_america -164 60 -140 59 -145 69",
  "north_america -117 31 -105 23 -77 35",
  "north_america -77 35 -105 23 -81 25",
  "north_america -81 25 -105 23 -87 20",
  "south_america -81 11 -82 -3 -71 11",
  "south_america -71 11 -82 -3 -61 8",
  "south_america -61 8 -82 -3 -78 -15",
  "south_america -61 8 -78 -15 -51 3",
  "south_america -51 3 -78 -15 -50 -30",
  "south_america -51 3 -50 -30 -39 -20",
  "south_america -51 3 -39 -20 -35 -5",
  "south_america -56 -52 -50 -30 -73 -40",
  "south_america -56 -52 -73 -40 -66 -55",
  "south_america -73 -40 -50 -30 -78 -15",
  "eurasia 6 71 9 58 27 71",
  "eurasia 100 77 60 72 90 22",
  "eurasia 100 77 90 22 109 19",
  "eurasia 100 77 109 19 121 23",
  "eurasia 100 77 121 23 130 30",
  "eurasia 100 77 130 30 140 72",
  "eurasia 140 72 130 30 145 45",
  "eurasia 140 72 145 45 168 54",
  "eurasia 140 72 168 54 178 64",
  "eurasia 103 1 109 6 99 10",
  "eurasia 43 12 52 15 35 30",
  "eurasia -10 36 0 40 -9 44",
  "eurasia -9 44 0 40 -2 49",
  "eurasia -6 56 -2 49 9 58",
  "eurasia 9 58 -2 49 8 43",
  "eurasia 9 58 8 43 22 38",
  "eurasia 9 58 22 38 38 64",
  "eurasia 9 58 38 64 27 71",
  "eurasia 60 72 38 64 56 25",
  "eurasia 60 72 56 25 67 25",
  "eurasia 60 72 67 25 90 22",
  "eurasia 90 22 67 25 73 15",
  "eurasia 90 22 73 15 80 7",
  "eurasia 90 22 99 10 109 19",
  "eurasia 109 19 99 10 109 6",
  "eurasia 130 30 140 35 145 45",
  "eurasia 52 15 56 25 35 30",
  "eurasia 35 30 56 25 38 64",
  "eurasia 35 30 38 64 27 36",
  "eurasia 15 36 22 38 8 43",
  "eurasia 0 40 8 43 -2 49",
  "eurasia 22 38 27 36 38 64",
  "africa -17 29 -17 15 -6 36",
  "africa -6 36 -17 15 1 4",
  "africa -6 36 1 4 12 37",
  "africa 12 37 1 4 25 31",
  "africa 33 31 25 31 43 12",
  "africa 51 11 43 12 44 1",
  "africa 32 -26 40 -12 10 -6",
  "africa 32 -26 10 -6 12 -25",
  "africa 32 -26 12 -25 20 -35",
  "africa -10 5 1 4 -17 15",
  "africa 1 4 10 -6 25 31",
  "africa 25 31 10 -6 43 12",
  "africa 43 12 10 -6 44 1",
  "africa 44 1 10 -6 40 -12",
  "greenland -61 76 -53 59 -43 60",
  "greenland -61 76 -43 60 -43 83",
  "greenland -43 83 -43 60 -23 70",
  "greenland -43 83 -23 70 -20 81",
  "australia 113 -22 114 -29 122 -15",
  "australia 122 -15 114 -29 122 -35",
  "australia 122 -15 122 -35 134 -34",
  "australia 122 -15 134 -34 137 -17",
  "australia 122 -15 137 -17 130 -12",
  "australia 142 -11 137 -17 151 -23",
  "australia 151 -23 137 -17 134 -34",
  "australia 151 -23 134 -34 146 -39",
  "australia 151 -23 146 -39 154 -29",
  "madagascar 44 -13 43 -23 50 -15",
  "madagascar 50 -15 43 -23 47 -26",
  "japan 130 31 136 32 136 34",
  "japan 144 44 141 41 142 36",
  "japan 142 36 141 41 136 34",
  "japan 142 36 136 34 136 32",
  "britain -3 59 -6 50 0 57",
  "britain 0 57 -6 50 1 52",
  "new_zealand 171 -40 166 -46 171 -47",
  "new_zealand 171 -40 171 -47 178 -40",
  "new_zealand 171 -40 178 -40 178 -36",
  "indonesia 96 5 104 -6 105 -3",
  "indonesia 138 -5 128 -3 127 -9",
  "indonesia 138 -5 127 -9 139 -8",
  "indonesia 127 -9 128 -3 117 -5",
  "indonesia 127 -9 117 -5 115 -8",
  "indonesia 115 -8 117 -5 105 -3",
  "indonesia 115 -8 105 -3 104 -6"].
header = [
  "// Millimetres. Captive vertical axle; assembled orientation is the print orientation.",
  "// 64 mm sphere; 0.8 mm relief; 86 mm base; 94 mm total height.",
  "radius = 32",
  "center_z = 54",
  "pin_r = 2.5",
  "bore_r = 3.1",
  "base_lower = ◎ 43 5",
  "base_upper = ζ 6.8 (◎ 41 0.2)",
  "base = base_lower ⇓ base_upper",
  "pedestal = ζ 6 (◎ 9 12)",
  "meridian = ζ center_z (θ 90 (ζ -3 ((◎ 39.5 6) ⊖ (ζ -0.1 (◎ 36 6.2)))))",
  "shaft = ζ 16 (◎ pin_r 78)",
  "lower_bearing = ζ 18 (◎ 4.5 6.4)",
  "// Top collar: short 45 degree expansion above the globe, no bearing overhang cavity.",
  "upper_bearing = (ζ 86.6 (◎ 2.5 0.1)) ⇓ (ζ 88.6 (◎ 4.5 3.5))",
  "stand = base ⊕ pedestal ⊕ meridian ⊕ shaft ⊕ lower_bearing ⊕ upper_bearing",
  "ocean = ● radius",
  "relief_shell = (● 32.8) ⊖ (● 31.9)",
  "// Tiny boxes define each radial triangle wedge; all wedges overlap the solid ocean.",
  "point = χ -0.005 (ψ -0.005 (ζ -0.005 (▬ 0.01 0.01 0.01)))"].
footer wedges = [
  "continent_wedges = " + String.join " ⊕ " wedges,
  "antarctic_cap = ζ -40 (χ -40 (ψ -40 (▬ 80 80 10)))",
  "// Polar trim keeps relief off both thrust-bearing surfaces.",
  "polar_trim = ζ -40 (◎ 6 80)",
  "land = ((continent_wedges ⊕ antarctic_cap) ∩ relief_shell) ⊖ polar_trim",
  "bore = ζ -40 (◎ bore_r 80)",
  "mouth = (ζ -30.8 (◎ 6.5 0.01)) ⇓ (ζ -27.4 (◎ 3.1 0.01))",
  "lower_cut = χ -40 (ψ -40 (ζ -40 (▬ 80 80 9.2)))",
  "rotor = ζ center_z ((ocean ⊕ land) ⊖ bore ⊖ mouth ⊖ lower_cut)",
  "// Support exclusion extends across both bearing clearances and the complete bore.",
  "bearing_blocker = ζ 20.5 (◎ 5.5 69)",
  "main = stand ⊕ rotor"].
# One output line per triangle: its three corners as tiny boxes, each joined by ⇓.
# Longitude 0 faces -y, as in the original (the angle is longitude minus 90 degrees).
corners rows =
  awk = "\{ line = \"\"; for (i = 2; i < 8; i += 2) \{ a = ($i - 90) * (atan2(0, -1) / 180); b = $(i + 1) * (atan2(0, -1) / 180); line = line sprintf(\" ⇓ χ %.6f (ψ %.6f (ζ %.6f (point)))\", 100 * cos(b) * cos(a), 100 * cos(b) * sin(a), 100 * sin(b)) \} print line \}";
  spec = P.spec ["awk",awk] |> P.withEnv "LC_ALL" "C" |> P.withStdin (String.join "\n" rows + "\n");
  String.lines (unwrap (P.output (Proc.query spec))) |> List.filter (fn line -> line != "").
source =
  points = corners triangles;
  _ = if List.len points == List.len triangles then Unit else error "incomplete wedge coordinates";
  ids = List.range 0 (List.len triangles - 1);
  names = List.map (fn i -> "{String.split 32 (triangles ! i) ! 0}_{i}") ids;
  wedges = List.map (fn i -> (names ! i) + " = point" + (points ! i)) ids;
  String.join "\n" (header + wedges + footer names) + "\n".
# Python's json module wrote whole numbers bare and the rest in repr form.
real : F64 -> J.Json .
real x = J.JReal (N.repr x).
design = J.pretty (J.JObj [
  ("sphere_diameter_mm",J.JNum 64),("relief_mm",real 0.8),("base_diameter_mm",J.JNum 86),("height_mm",J.JNum 94),
  ("axle_diameter_mm",J.JNum 5),("bore_diameter_mm",real 6.2),("radial_clearance_mm",real 0.6),
  ("lower_collar_top_z",real 24.4),("bottom_flat_z",real 23.2),("flared_bore_bottom_radius_mm",real 6.5),
  ("flared_bore_top_z",real 26.6),("lower_bearing_axial_clearance_mm",real 0.8),("sphere_center_z",J.JNum 54),
  ("support_blocker_radius_mm",real 5.5),("tree_supports",J.JStr "on base and bed; bearing gap excluded"),
  ("land_source",J.JStr "hand-drawn simplified longitude/latitude polygons; illustrative, not a geographic dataset")]).
> argv = args Unit;
  usage = "usage: generate.sol [--source-only]";
  if List.has "--help" argv or List.has "-h" argv then print usage else
    opts = unwrap (C.parse [C.Option "source-only" "" C.Switch] argv);
    rel = "models/print-in-place-globe";
    dir = W.query (P.spec ["realpath",W.env "COSCAD_GLOBE_DIR" (if exists "{rel}/generate.sol" then rel else ".")]);
    if C.operands opts != [] then error usage else
      _ = writePath "{dir}/globe.coscad" source;
      _ = if C.flag "source-only" opts then Unit else writePath "{dir}/design.json" (design + "\n");
      print "Generated {List.len triangles} continental wedges".
