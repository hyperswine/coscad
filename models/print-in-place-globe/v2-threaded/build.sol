# Build and verify both threaded globe projects and their offline slices.
#
# Generation (generate.sol), the native renders, slicing and the package steps
# (../finalize.sol) run in Sol. Three steps were Python helpers that the Sol-only
# repository no longer has, and they have no Sol port yet: the mesh checks
# (validation.json), the slicer project preparation for the globe and the coupon, and
# the toolpath checks. The build stops with a message at the first of them, after the
# renders are written.
C = use "sol/lib/cli".
P = use "sol/lib/proc".
W = use "../workflow".
parts = [[("gimbal","gimbal"),("rotor","rotor"),("base","base")],
         [("support-blocker","support_blocker"),("coupon-female","coupon_female"),("coupon-male","(◎ 18 2) ⊕ (ζ 2 male)")]].
slices = [("slice","process.json","globe-project.3mf","globe-v2-p1s.gcode.3mf"),
          ("coupon-slice","process-coupon.json","thread-coupon-project.3mf","thread-coupon-p1s.gcode.3mf")].
unported step what = error "build.sol: the {step} step was a Python helper ({what}) with no Sol port yet; it and the steps after it did not run".
build : unsafe String -> C.Parsed -> Unit.
build dir opts =
  sol = W.env "SOL" "sol";
  chosen = C.valueOr (W.env "COSCAD" "") "coscad" opts;
  compiler = if chosen != "" then chosen else W.query (P.inDir "{dir}/../../.." (P.spec ["cabal","list-bin","exe:coscad"]));
  _ = W.command (P.spec [sol,"{dir}/generate.sol","--coscad",compiler] |> P.withEnv "COSCAD_GLOBE_DIR" dir);
  prefix = W.prefixOf "{dir}/assembly.coscad";
  tmp = tempDir "globe-v2-parts";
  _ = W.renderParts dir tmp compiler prefix parts;
  original = "{tmp}/original-rotor.coscad";
  reference = "{tmp}/original-rotor.stl";
  _ = W.partSource original (W.prefixOf "{dir}/../globe.coscad") "rotor";
  _ = W.command (P.spec [compiler,"stl",original,"-o",reference]);
  _ = unported "mesh verification" "rotation and screw insertion sweeps of mesh boolean intersections against the reference rotor, written to validation.json";
  if C.flag "render-only" opts then Unit else
    _ = unported "slice preparation" "slicer preset composition and the globe and coupon project 3MFs";
    slicer = C.valueOr "/Applications/BambuStudio.app/Contents/MacOS/BambuStudio" "slicer" opts;
    _ = List.map (W.sliceProject dir slicer) slices;
    _ = unported "toolpath verification" "G-code support root and bearing-gap checks, written to toolpath-validation.json";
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
