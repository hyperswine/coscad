# Run the design, meshing, provenance and verification stages on a scratch build, then
# publish. design.sol writes the sources and design.json, `coscad stl` meshes each part,
# meshes.json records their hashes, and verify.sol checks the meshes, the assembled fit
# (part overlaps, seating, screw paths and fastener envelopes, by CoScad kernel
# intersection volumes) and the aerodynamic estimates, and writes validation.json and
# preview.png. Only a build that passes every check is copied into the model directory,
# with meshes.json last.
#
#   sol models/bolted-glider-balanced/build.sol [--coscad PATH] [--tail-incidence DEGREES]
G = use "provenance".
C = use "sol/lib/cli".
D = use "design".
V = use "verify".
buildGlider : unsafe String -> String -> F64 -> Unit .
buildGlider root compiler incidence =
  stage = tempDir "coscad-glider-build";
  originalSources = G.sourceFiles root;
  # The drivers are copied too: validation.json records the hashes of the verifier
  # and assembly table it ran, and the root copies must not change during the build.
  files = ["design.sol","assembly.sol","provenance.sol","verify.sol"] + originalSources;
  _ = List.map (fn name -> G.copyFile "{root}/{name}" "{stage}/{name}") files;
  initial = List.map (G.row stage) files;
  _ = D.generateInto stage incidence;
  sources = G.sourceFiles stage;
  _ = List.map (fn source -> G.checked [compiler,"stl","{stage}/{source}","-o","{stage}/{G.meshName source}"]) sources;
  geometry = G.geometryFiles sources;
  rows = List.map (G.row stage) (["design.sol","design.json"] + geometry);
  # The verifier reads meshes.json, so it must be visible before verification.
  _ = G.publish "{stage}/meshes.json" rows;
  _ = V.verify stage compiler;
  _ = G.requireFresh stage rows;
  _ = G.requireFresh root initial;
  _ = if originalSources == G.sourceFiles root then Unit else error "source list changed during build";
  exports = ls stage |> List.filter (Str.endsWith ".scad");
  _ = List.map (fn name -> G.copyFile "{stage}/{name}" "{root}/{name}")
      (geometry + exports + ["design.json","preview.png","validation.json","meshes.json"]);
  print "Verified {List.len sources} meshes; published to {root}".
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
