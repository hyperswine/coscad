# Rebuild the A1 globe using the same renderer and slicer as the threaded revision.
#
# Every step runs in Sol: generation (generate.sol), the native renders, the mesh
# checks (verify.sol: watertight parts and a rotation sweep of CoScad kernel
# intersections, validation.json), the slicer project (prepare.sol: flattened presets
# and globe-project.3mf), offline slicing, the toolpath checks (toolpaths.sol: support
# and bearing-gap checks of the sliced G-code, toolpath-validation.json) and the
# package step (finalize.sol). verify.sol also writes globe.stl (stand and rotor in one
# file). toolpath-check.png was a matplotlib picture and is no longer drawn; the tracked
# image stays as it was.
C = use "sol/lib/cli".
P = use "sol/lib/proc".
W = use "workflow".
parts = [[("stand","stand")],[("rotor","rotor")],[("bearing-blocker","bearing_blocker")]].
views = [("globe","stand ⊕ rotor"),("stand","stand"),("rotor","rotor"),("bearing-blocker","bearing_blocker"),
         ("land","ζ center_z land"),("ocean","ζ center_z (ocean ⊖ bore)")].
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
  _ = W.command (P.spec [sol,"{dir}/verify.sol",dir,"a1","--coscad",compiler]);
  if C.flag "render-only" opts then Unit else
    _ = W.command (P.spec [sol,"{dir}/prepare.sol",dir,"a1"]);
    slicer = C.valueOr "/Applications/BambuStudio.app/Contents/MacOS/BambuStudio" "slicer" opts;
    _ = W.sliceProject dir slicer ("slice","process.json","globe-project.3mf","globe-a1.gcode.3mf");
    _ = W.command (P.spec [sol,"{dir}/toolpaths.sol",dir,"a1"]);
    W.command (P.spec [sol,"{dir}/finalize.sol",dir,"a1"]).
>! usage = "usage: build.sol [--coscad PATH] [--render-only] [--slicer PATH]";
  argv = args Unit;
  if List.has "--help" argv or List.has "-h" argv then print usage else
    opts = unwrap (C.parse [C.Option "coscad" "" C.One,C.Option "render-only" "" C.Switch,C.Option "slicer" "" C.One] argv);
    rel = "models/print-in-place-globe";
    dir = W.env "COSCAD_GLOBE_DIR" (if exists "{rel}/workflow.sol" then rel else ".");
    if C.operands opts != [] or not (exists "{dir}/workflow.sol") then error usage
    else build (W.query (P.spec ["realpath",dir])) opts.
