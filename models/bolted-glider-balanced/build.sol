# Run the design, meshing, provenance and verification stages on a scratch build.
G = use "provenance".
C = use "sol/lib/cli".
D = use "design".
# The verification stage (fit, seating, screw paths and fastener envelopes by mesh
# boolean volumes, the aerodynamic estimates, validation.json and preview.png) was a
# Python program on trimesh, manifold3d and matplotlib. It has not been ported, so a
# build stops here, after designing and meshing in the scratch directory and before
# publishing anything to the model directory.
verify stage =
  error ("build.sol: verification is not available: the mesh fit checks, validation.json and preview.png " +
         "need a port of the retired Python verifier (mesh boolean volumes and a 3D render). " +
         "The design and meshes were built in a scratch directory; nothing was published").
buildGlider : unsafe String -> String -> F64 -> Unit .
buildGlider root compiler incidence =
  stage = tempDir "coscad-glider-build";
  originalSources = G.sourceFiles root;
  files = ["design.sol"] + originalSources;
  _ = List.map (fn name -> G.copyFile "{root}/{name}" "{stage}/{name}") files;
  initial = List.map (G.row stage) files;
  _ = D.generateInto stage incidence;
  sources = G.sourceFiles stage;
  _ = List.map (fn source -> G.checked [compiler,"stl","{stage}/{source}","-o","{stage}/{G.meshName source}"]) sources;
  geometry = G.geometryFiles sources;
  rows = List.map (G.row stage) (["design.sol","design.json"] + geometry);
  # The verifier reads meshes.json, so it must be visible before verification.
  _ = G.publish "{stage}/meshes.json" rows;
  _ = verify stage;
  _ = G.requireFresh stage rows;
  _ = G.requireFresh root initial;
  _ = if originalSources == G.sourceFiles root then Unit else error "source list changed during build";
  exports = ls stage |> List.filter (Str.endsWith ".scad");
  _ = List.map (fn name -> G.copyFile "{stage}/{name}" "{root}/{name}")
      (geometry + exports + ["design.json","preview.png","validation.json","meshes.json"]);
  print "Verified {List.len sources} meshes".
usage = "usage: build.sol [--coscad PATH] [--tail-incidence DEGREES]".
main : unsafe List String -> Unit .
main argv =
  if List.has "--help" argv or List.has "-h" argv then print usage else
    options = unwrap (C.parse [C.Option "coscad" "" C.One,C.Option "tail-incidence" "" C.One] argv);
    root = case unwrap (Env.get "COSCAD_GLIDER_DIR") of EnvText path -> path | EnvMissing -> G.modelRoot Unit;
    incidence = case Try.parseF64 (C.valueOr "-5.5" "tail-incidence" options) of Ok x -> x | Err why -> error usage;
    if List.len (C.operands options) != 0 then error usage else
      buildGlider root (C.valueOr "coscad" "coscad" options) incidence.
>! main (args Unit).
