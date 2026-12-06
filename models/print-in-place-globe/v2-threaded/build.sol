# Build and verify both threaded globe projects and their offline slices.
#
# Every step runs in Sol: generation (generate.sol), the native renders, the mesh
# checks (../verify.sol threaded: rotation and screw-insertion sweeps of CoScad kernel
# intersections, and the rotor compared with the A1 globe's, validation.json, plus
# captive-assembly.stl and assembled.stl), the slicer projects (../prepare.sol threaded,
# then coupon: flattened P1S presets, globe-project.3mf and thread-coupon-project.3mf),
# offline slicing of both, the toolpath checks of the globe's G-code (../toolpaths.sol
# threaded: support roots, settings, socket and bearing-gap checks,
# toolpath-validation.json) and the package steps (../finalize.sol). preview.png and
# toolpath-check.png were matplotlib pictures and are no longer drawn; the tracked
# images stay as they were.
C = use "sol/lib/cli".
P = use "sol/lib/proc".
W = use "../workflow".
parts = [[("gimbal","gimbal"),("rotor","rotor"),("base","base")],
         [("support-blocker","support_blocker"),("coupon-female","coupon_female"),("coupon-male","(◎ 18 2) ⊕ (ζ 2 male)")]].
slices = [("slice","process.json","globe-project.3mf","globe-v2-p1s.gcode.3mf"),
          ("coupon-slice","process-coupon.json","thread-coupon-project.3mf","thread-coupon-p1s.gcode.3mf")].
build : unsafe String -> C.Parsed -> Unit.
build dir opts =
  sol = W.env "SOL" "sol";
  chosen = C.valueOr (W.env "COSCAD" "") "coscad" opts;
  compiler = if chosen != "" then chosen else W.query (P.inDir "{dir}/../../.." (P.spec ["cabal","list-bin","exe:coscad"]));
  _ = W.command (P.spec [sol,"{dir}/generate.sol","--coscad",compiler] |> P.withEnv "COSCAD_GLOBE_DIR" dir);
  prefix = W.prefixOf "{dir}/assembly.coscad";
  tmp = tempDir "globe-v2-parts";
  _ = W.renderParts dir tmp compiler prefix parts;
  _ = W.command (P.spec [sol,"{dir}/../verify.sol",dir,"threaded","--coscad",compiler]);
  if C.flag "render-only" opts then Unit else
    _ = List.map (fn kind -> W.command (P.spec [sol,"{dir}/../prepare.sol",dir,kind])) ["threaded","coupon"];
    slicer = C.valueOr "/Applications/BambuStudio.app/Contents/MacOS/BambuStudio" "slicer" opts;
    _ = List.map (W.sliceProject dir slicer) slices;
    _ = W.command (P.spec [sol,"{dir}/../toolpaths.sol",dir,"threaded"]);
    _ = List.map (fn kind -> W.command (P.spec [sol,"{dir}/../finalize.sol",dir,kind])) ["threaded","coupon"];
    Unit.
>! argv = args Unit;
  usage = "usage: build.sol [--render-only] [--coscad PATH] [--slicer PATH]";
  if List.has "--help" argv or List.has "-h" argv then print usage else
    opts = unwrap (C.parse [C.Option "coscad" "" C.One,C.Option "slicer" "" C.One,C.Option "render-only" "" C.Switch] argv);
    rel = "models/print-in-place-globe/v2-threaded";
    dir = W.env "COSCAD_GLOBE_DIR" (if exists "{rel}/build.sol" then rel else ".");
    if C.operands opts != [] or not (exists "{dir}/generate.sol") then error usage
    else build (W.query (P.spec ["realpath",dir])) opts.
