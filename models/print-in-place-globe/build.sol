# Rebuild the A1 globe using the same renderer and slicer as the threaded revision.
#
# Generation (generate.sol), the native renders, slicing and the package step
# (finalize.sol) run in Sol. Three steps were Python helpers that the Sol-only
# repository no longer has, and they have no Sol port yet: the mesh checks
# (validation.json), the slicer project preparation and the toolpath checks. The
# build stops with a message at the first of them, after the renders are written.
C = use "sol/lib/cli".
P = use "sol/lib/proc".
W = use "workflow".
parts = [[("stand","stand")],[("rotor","rotor")],[("bearing-blocker","bearing_blocker")]].
views = [("globe","stand ⊕ rotor"),("stand","stand"),("rotor","rotor"),("bearing-blocker","bearing_blocker"),
         ("land","ζ center_z land"),("ocean","ζ center_z (ocean ⊖ bore)")].
unported step what = error "build.sol: the {step} step was a Python helper ({what}) with no Sol port yet; it and the steps after it did not run".
build : unsafe String -> C.Parsed -> Unit.
build dir opts =
  sol = W.env "SOL" "sol";
  selected = C.valueOr (W.env "COSCAD" "") "coscad" opts;
  compiler = if selected != "" then selected else W.query (P.inDir "{dir}/../.." (P.spec ["cabal","list-bin","exe:coscad"]));
  _ = W.command (P.spec [sol,"{dir}/generate.sol","--source-only"] |> P.withEnv "COSCAD_GLOBE_DIR" dir);
  source = W.prefixOf "{dir}/globe.coscad";
  tmp = tempDir "coscad-globe-parts";
  _ = List.map (W.exportView dir tmp compiler source "") views;
  meshes = tempDir "coscad-globe-meshes";
  _ = W.renderParts dir meshes compiler source parts;
  _ = unported "mesh verification" "watertight parts and a rotation sweep of mesh boolean intersections, written to validation.json";
  if C.flag "render-only" opts then Unit else
    _ = unported "slice preparation" "slicer preset composition and the project 3MF";
    slicer = C.valueOr "/Applications/BambuStudio.app/Contents/MacOS/BambuStudio" "slicer" opts;
    _ = W.sliceProject dir slicer ("slice","process.json","globe-project.3mf","globe-a1.gcode.3mf");
    _ = unported "toolpath verification" "G-code support and bearing-gap checks, written to toolpath-validation.json";
    W.command (P.spec [sol,"{dir}/finalize.sol",dir,"a1"]).
>! usage = "usage: build.sol [--coscad PATH] [--render-only] [--slicer PATH]";
  argv = args Unit;
  if List.has "--help" argv or List.has "-h" argv then print usage else
    opts = unwrap (C.parse [C.Option "coscad" "" C.One,C.Option "render-only" "" C.Switch,C.Option "slicer" "" C.One] argv);
    rel = "models/print-in-place-globe";
    dir = W.env "COSCAD_GLOBE_DIR" (if exists "{rel}/workflow.sol" then rel else ".");
    if C.operands opts != [] or not (exists "{dir}/workflow.sol") then error usage
    else build (W.query (P.spec ["realpath",dir])) opts.
