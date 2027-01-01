# Assemble the documentation pages, man page and the rendered assembly guides.
# Build pages are cached per build by a hash of its inputs and the compiler, so an
# update replans only the builds that changed, several at once, slowest first.

Git = use "sol/lib/git".
P = use "sol/lib/proc".
B = use "sol/lib/base".
L = use "std/list".
O = use "std/order".
T = use "../models/lib/tools".
M = use "manual-parts".

pages = [("README","Overview"),("docs/ORBIT-TOWER","Orbit Tower notes"),("docs/LANGEXTENSION","Language"),
         ("docs/TOPOLOGICAL","Topological"),("docs/MANUFACTURING","Manufacturing"),("docs/PLAN","Build plans"),
         ("docs/LESSONS","Lessons"),("docs/SYNTAX","Syntax modes"),("docs/EXAMPLES","Examples"),
         ("docs/TESSERACT","Tesseract"),("CHANGELOG","Changelog")].

plans = ["plan/corner_pair","corner/corner","plan/cube","bow3/bow3","ball/ball","tesseract/tesseract","orbit-tower/orbit-tower","tank/tank","spiral/spiral-launcher-build","sg90/sg90-rack","gearbox/tt-m5-gearbox","handcrank/hand-crank",
  "server1u/server-1u-box","server1u/server-1u-shelf","cube110/panel-braced-cube","orbit2/orbit-tower-v2",
  "watertank/water-tank-floor-corner","watertank/water-tank-unit-bay","coupon/coupon-rail-example","bowglider/bow-glider","lift/lift-tall-crank","liftbevel/lift-tall-bevel","slide/linear-slide",
  "beltdrive/belt-drive-crank","beltdrive/belt-drive-motor","engine/one-cylinder-engine","beltcrank/belt-crank-build","shortlift/screw-lift",
  "sg90lift/sg90-lift","sg90twin/sg90-lift-twin","thumbwheel/thumbwheel-carriage","dcrack/dc-motor-rack","turbine/turbine-core",
  "clamp/rail-clamp","launcher/bow-launcher","glider/bolted-glider","glider2/bolted-glider-balanced","shelf2/two-tier-shelf",
  "spring/captive-spring","top/two-hand-top",
  "joints/joint-bayonet","joints/joint-snap-pin","joints/joint-bowtie","joints/joint-crush-rib","joints/joint-clip-hinge","crane/joint-crane",
  "clutch/clutch-gearbox","pip/spiral-launcher-pip","onewheel/one-wheel-suspension",
  "bobbin/magnet-coil-bobbin","joints/snap-pin-v2-build","pinecil/pinecil-holder","phonemount/monitor-phone-mount",
  "blink-sync-holder/blink-sync-holder-build","server1uv/v2/server-1u-v2-box","server1uv/v3/server-1u-v3-shelf",
  "taprig/tap-test-rig","bumper/bumper-on-cylinder","engine2/two-cylinder-engine","pump/piston-vacuum-pump",
  "motion/crank-slider","motion/four-bar-linkage",
  "chamber/vacuum-test-chamber","camtiming/cam-timing","camlever/cam-leverage","press/pascal-press",
  "telescope/galilean-telescope","microscope/compound-microscope",
  "truss/truss","trolley/trolley-build"].

output argv = unwrap (P.output (Proc.query (P.spec argv))).

line argv = String.trim (output argv).

command argv = T.command argv.

put path contents =
  pipe = PipelineSpec [P.spec ["cat"]] (PipeBytes (unwrap (Utf8.encode contents))) (PipePublish path True) PipeOutputInherit 0 PipeFail;
  case Proc.pipeline pipe of Ok (PipelineResult 0 _ _ _) -> Unit | other -> error "cannot write {path}: {other}".

gitStamp u =
  rev = case Git.shortHead (Git.repo ".") of Ok s -> String.trim s | Err why -> "dev";
  clean = Git.hasTrackedChanges (Git.repo ".") == Ok False;
  rev + (if clean then "" else "-dirty").
pageName key = if key == "README" then "index" else String.lower (B.baseName key).

sourceOf key =
  if exists "{key}.md" then "{key}.md" else
    suffix = "-" + B.baseName key + ".md";
    names = ls "docs" |> List.filter (String.endsWith suffix) |> L.sortWith O.string |> List.rev;
    case names of name :: rest -> "docs/{name}" | [] -> error "no docs page for {key}".

# A build whose parts sit in subfolders, or whose assembly's name is too plain for the index:
# copy the folder's .coscad files as they lie, and the assembly under the build's name.
copyBuild source dest assembly name =
  command ["mkdir","-p",dest] >>
  command ["rsync","-a","--prune-empty-dirs","--include=*/","--include=*.coscad","--exclude=*","{source}/","{dest}/"] >>
  command ["cp","{source}/{assembly}.assemble","{dest}/{name}.assemble"].

# A build shown in use: its NAME.use.json and the snapshot assemblies it names, kept in the
# model's use/ folder (docs/REFERENCE.md, "Use snapshots"). `coscad site` renders them under the steps.
copyUse source dest name =
  command ["cp","{source}/{name}.use.json",dest] >>
  command ["cp","-R","{source}/use",dest].

copyShapes source dest assembly =
  _ = command ["mkdir","-p",dest];
  shapes = ls source |> List.filter (String.endsWith ".coscad") |> List.map (fn name -> "{source}/{name}");
  if shapes == [] then error "no CoScad parts in {source}" else
    command (["cp"] + shapes + (if assembly == "" then [] else ["{source}/{assembly}.assemble"]) + [dest]).

documents site scratch revision stamp =
  nav = "<nav class=\"top\"><a class=\"brand\" href=\"index.html\">CoScad manual</a>\n" +
        "<a href=\"builds/orbit-tower/index.html\">Orbit Tower instructions</a>\n" +
        String.join "\n" (List.map (fn page -> (key,title) = page; "<a href=\"{pageName key}.html\">{title}</a>") pages) +
        "\n<a href=\"man.html\">man coscad</a><a href=\"builds/index.html\">Builds</a></nav>\n";
  foot = "<footer>coscad {revision} · built {stamp} · <a href=\"https://github.com/hyperswine/coscad\">source</a></footer>\n";
  put "{scratch}/nav.html" nav;
  put "{scratch}/foot.html" foot;
  _ = command ["mkdir","-p","{site}/assets/orbit-tower","{site}/assets/brand"];
  # The overview page is README.md, which shows the logo and links its notes by these paths.
  _ = command ["cp","assets/brand/coscad-toolpath-lockup.svg","assets/brand/coscad-toolpath.svg","assets/brand/README.md","{site}/assets/brand"] >>
      command ["cp","deploy/manual.css","{site}/manual.css"] >>
      command ["cp","models/orbit-tower/assembled.png","models/orbit-tower/bed.png","{site}/assets/orbit-tower"] >>
      List.map (fn page -> (key,title) = page;
    command ["pandoc","-s","-f","gfm","-t","html5","--css","manual.css","--metadata","title={title} · CoScad",
             "-B","{scratch}/nav.html","-A","{scratch}/foot.html",sourceOf key,"-o","{site}/{pageName key}.html"]) pages;
  man = output ["mandoc","-T","html","-O","fragment","man/coscad.1"];
  head = "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\"><title>man coscad</title><link rel=\"stylesheet\" href=\"manual.css\"></head><body>\n";
  put "{site}/man.html" (head + nav + man + foot + "</body></html>\n").

# One build of scripts/manual-parts.sol: each planned part is its model's definitions with one main, beside the assembly.
liftBuild scratch build =
  (folder, model, assembly, parts) = build;
  dir = "{scratch}/{folder}";
  _ = command ["mkdir","-p",dir] >>
      List.map (fn pm -> (part, source, main) = pm;
    put "{dir}/{part}.coscad" (output ["sed","s/^main =/part =/","{model}/{source}"] + "\nplan_bore = zcyl 4.7 80\nmain = {main}\n")) parts;
  command ["cp","{model}/{assembly}.assemble",dir].

# Every build's inputs, in one folder each under `scratch`. `--stage DIR` stops here, to plan one by hand.
stage scratch sol =
  _ = List.map (fn name -> command ["cp","-R","examples/assemble/{name}","{scratch}/{name}"]) ["plan","bow3","ball"];
  copyShapes "models/tesseract-v3-threaded" "{scratch}/tesseract" "";
  _ = command [sol,"models/tesseract-v3-threaded/instructions.sol","models/tesseract-v3-threaded/tesseract.assemble","{scratch}/tesseract/tesseract.assemble"];
  copyShapes "examples/assemble" "{scratch}/corner" "corner";
  copyShapes "models/orbit-tower" "{scratch}/orbit-tower" "orbit-tower";
  copyShapes "models/tank-model-2020" "{scratch}/tank" "tank";
  copyShapes "models/spiral-launcher" "{scratch}/spiral" "spiral-launcher-build";
  copyShapes "models/sg90-rack/press-fit" "{scratch}/sg90" "sg90-rack";
  # The hand-crank parts carry the gearbox definitions, so they plan on their own.
  copyShapes "models/tt-propeller-gearbox/m5/hand-crank" "{scratch}/handcrank" "hand-crank";
  # The print plate and assembly share the same named gearbox solids.
  gearbox = "models/tt-propeller-gearbox/m5";
  gearDir = "{scratch}/gearbox";
  _ = command ["mkdir","-p",gearDir];
  definitions = output ["sed","/^main =/d","{gearbox}/gearbox.coscad"];
  _ = List.map (fn part -> put "{gearDir}/{part}.coscad" (definitions + "\nmain = {part}\n")) ["base","driver","idler","output","cover"] >>
      command ["cp","docs/evidence/2026-11-24-assembly-planner/train.assemble","{gearDir}/tt-m5-gearbox.assemble"];
  # the launcher's feet are the tank model's 100 mm rails, referenced as ../tank-model-2020/rail100.coscad
  _ = command ["mkdir","-p","{scratch}/tank-model-2020"] >>
      command ["cp","models/tank-model-2020/rail100.coscad","{scratch}/tank-model-2020/"];
  copyBuild "models/server-1u" "{scratch}/server1u" "box" "server-1u-box";
  copyBuild "models/server-1u" "{scratch}/server1u" "shelf" "server-1u-shelf";
  copyBuild "models/panel-braced-cube" "{scratch}/cube110" "back-side" "panel-braced-cube";
  copyBuild "models/orbit-tower-v2" "{scratch}/orbit2" "orbit-tower" "orbit-tower-v2";
  copyBuild "models/water-tank-2020" "{scratch}/watertank" "floor-corner" "water-tank-floor-corner";
  copyBuild "models/water-tank-2020" "{scratch}/watertank" "unit-bay" "water-tank-unit-bay";
  copyBuild "models/pla-bow-launcher" "{scratch}/bowglider" "glider-build" "bow-glider";
  copyShapes "models/belt-prop-drive" "{scratch}/beltdrive" "belt-drive-crank";
  copyShapes "models/belt-prop-drive" "{scratch}/beltdrive" "belt-drive-motor";
  copyBuild "models/two-tier-2020-shelf" "{scratch}/shelf2" "shelf" "two-tier-shelf";
  copyBuild "models/galilean-telescope" "{scratch}/telescope" "galilean-telescope" "galilean-telescope";
  _ = List.map (fn name -> copyShapes "models/joint-sampler" "{scratch}/joints" name) ["joint-bayonet","joint-snap-pin","joint-bowtie","joint-crush-rib","joint-clip-hinge","snap-pin-v2-build"];
  copyShapes "models/joint-crane" "{scratch}/crane" "joint-crane";
  # the clutch's collar and fork go on as one unit (shifter.assemble); the page ends with it in use
  copyShapes "models/clutch-gearbox" "{scratch}/clutch" "clutch-gearbox";
  _ = command ["cp","models/clutch-gearbox/shifter.assemble","{scratch}/clutch/"];
  copyUse "models/clutch-gearbox" "{scratch}/clutch" "clutch-gearbox";
  # the print-in-place launcher: its snapshots show the glider, whose parts are another model's, so
  # they are staged beside it (glider/) and the snapshots' paths to them rewritten
  pip = "{scratch}/pip";
  copyShapes "models/spiral-launcher-pip" pip "spiral-launcher-pip";
  _ = command ["mkdir","-p","{pip}/snapshots","{pip}/glider"];
  _ = command ["sh","-c","cp models/spiral-launcher-pip/spiral-launcher-pip.use.json \"$1\" && cp models/pla-bow-launcher/glider-*.coscad \"$1/glider\" && for f in models/spiral-launcher-pip/snapshots/*.assemble; do sed 's|\\.\\./\\.\\./pla-bow-launcher/|../glider/|' \"$f\" > \"$1/snapshots/$(basename \"$f\")\"; done","stage",pip];
  copyShapes "models/magnet-coil-bobbin/rev2" "{scratch}/bobbin" "magnet-coil-bobbin";
  copyShapes "models/pinecil-holder" "{scratch}/pinecil" "pinecil-holder";
  copyShapes "models/monitor-phone-mount" "{scratch}/phonemount" "monitor-phone-mount";
  # the truss triangle's two legs are ../rail-2020/rail200.coscad, so the rail is staged beside it
  copyShapes "models/truss-2020" "{scratch}/truss" "truss";
  copyShapes "models/rail-2020" "{scratch}/rail-2020" "";
  # the motor trolley: the gearbox goes in as one unit, and the motor plate is a unit inside it
  copyShapes "models/motor-trolley" "{scratch}/trolley" "trolley-build";
  _ = command ["cp","models/motor-trolley/gearbox-build.assemble","models/motor-trolley/motor-plate.assemble","{scratch}/trolley/"];
  # the module holder rides on ../general-purpose-clamp/rail-body.coscad (staged below for the coupon)
  copyShapes "models/blink-sync-holder" "{scratch}/blink-sync-holder" "blink-sync-holder-build";
  # the screwless 1U box and its shelf: parts in parts/, the tie units beside the shelf, and the
  # shelf's wedge is ../v2/parts/shelf_wedge.coscad, so v2 and v3 are staged side by side
  _ = List.map (fn v -> _ = command ["mkdir","-p","{scratch}/server1uv/{v}"];
    command ["rsync","-a","--prune-empty-dirs","--include=*/","--include=*.coscad","--include=*.assemble","--exclude=*","models/server-1u/{v}/","{scratch}/server1uv/{v}/"]) ["v2","v3"];
  # Models with no file of their own for each part.
  _ = List.map (fn build -> liftBuild scratch build) M.builds;
  # the one-wheel suspension's wheel (rim, tyre, washer) goes into the fork as one unit
  _ = command ["cp","models/one-wheel-suspension/wheel.assemble","{scratch}/onewheel/"];
  # the two motion examples share their parts; each page links the playback `coscad site` writes
  copyBuild "examples/motion/pump" "{scratch}/motion" "pump" "crank-slider";
  copyBuild "examples/motion/pump" "{scratch}/motion" "four-bar" "four-bar-linkage";
  # the coupon example clamps in ../general-purpose-clamp/rail-body.coscad
  copyBuild "models/coupon-bending-test" "{scratch}/coupon" "rail-example" "coupon-rail-example" >>
  command ["mkdir","-p","{scratch}/general-purpose-clamp"] >>
  command ["cp","models/general-purpose-clamp/rail-body.coscad","{scratch}/general-purpose-clamp/"] >>
  command ["find",scratch,"-name","*.png","-delete"].

assemblies site scratch sol cache =
  _ = stage scratch sol;
  _ = command ["mkdir","-p","{site}/builds",cache];
  # Fingerprint every build before planning any: builds that share an input
  # folder (plan/) write their outputs into it.
  compiler = compilerKey Unit;
  shared = folderHash "{scratch}/tank-model-2020";
  keyed = List.map (fn part -> (part, line ["sh","-c","printf '%s\\n' \"$@\" | shasum -a 256 | cut -c1-16","key",
      compiler, shared, part, folderHash "{scratch}/{folderOf part}"])) plans;
  siteBuilds site scratch sol cache keyed;
  gearPage = "{site}/builds/tt-m5-gearbox/index.html";
  notes = output ["pandoc","-f","gfm","-t","html5","models/tt-propeller-gearbox/m5/README.md"];
  intro = "<section><p>The illustrated steps cover the housing and five gears. See the assembly notes for the motor mount, propeller collar, spacers and eight M5 fasteners.</p><details><summary>Full assembly notes and hardware</summary>{notes}</details></section>";
  # Read through a process: a transactional read of a page this statement then republishes
  # immediately is a conflict at commit.
  put gearPage (output ["cat",gearPage] |> String.replace "<main>" ("<main>" + intro));
  crankPage = "{site}/builds/hand-crank/index.html";
  crankNotes = output ["pandoc","-f","gfm","-t","html5","models/tt-propeller-gearbox/m5/hand-crank/README.md"];
  crankIntro = "<section><p>Converts the M5 gearbox to a hand crank. The base and input gear are the existing gearbox parts; the stand, cover, crank, sleeve and knob are new.</p><details><summary>Full notes, checks and print record</summary>{crankNotes}</details></section>";
  put crankPage (output ["cat",crankPage] |> String.replace "<main>" ("<main>" + crankIntro));
  liftPage = "{site}/builds/lift-tall-crank/index.html";
  liftIntro = "<section><p>The tall GT2 screw lift with the modular drive, built with the hand crank: the crank pivot is pressed into the servo's socket. For the servo build, press the servo with its adapter into the same socket and leave the crank off.</p><p>Three things the pictures do not show as they happen. <b>Before step 1</b>, fit the tensioner: lower the carriage inside the frame and slide it into its rails, drop the nut in, and turn the tension screw a few turns into it. <b>The belt</b> has its own picture (step 9) but goes on with the screws (steps 6 to 8): put it round the three screws and the drive pulley, teeth inwards, then pull it out past the idler post; if the idler is already on, lift it off and drop it back over the belt. <b>The platform</b> (step 10) is stood on the three screw tips over the two rods and wound down by turning the drive pulley, so all three threads pick up together; the pictures show it wound down. Then tighten the belt with the knob.</p></section>";
  put liftPage (output ["cat",liftPage] |> String.replace "<main>" ("<main>" + liftIntro));
  bevelPage = "{site}/builds/lift-tall-bevel/index.html";
  bevelIntro = "<section><p>The tall GT2 screw lift with the right-angle crank: a bevel gearbox stands in the servo's socket and the crank comes out of the back, so the handle turns like a winch. Two turns of the handle make one of the drive pulley; full travel is about seven turns. For the crank on top of the pulley, see <a href=\"../lift-tall-crank/index.html\">lift-tall-crank</a>.</p><p><b>Use the open bracket and its bearing cap.</b> The bracket printed before 2026-12-12 has a closed shaft bearing, and the pinion shaft cannot be got into it. Print <code>plate_bracket_open</code>; every other part is unchanged. Trim the mouse ear off the cap's outer face. This gearbox has not been assembled yet, so the fits are untried.</p><p>What the pictures do not show. <b>Before step 1</b>, fit the tensioner: lower the carriage inside the frame and slide it into its rails, drop the nut in, and turn the tension screw a few turns into it. <b>The gearbox</b> (steps 3 to 8): a little grease on the shaft, the cone behind the pinion and the hub's spigot; turn the shaft by hand until the gear drops into mesh, and check it turns freely before the pulley goes on. The bearing cap is loose until the crank arm is on: the arm is what keeps it in. <b>The belt</b> has its own picture (step 15) but goes on with the screws (steps 12 to 14): put it round the three screws and the drive pulley, teeth inwards, then pull it out past the idler post; if the idler is already on, lift it off and drop it back over the belt. <b>The platform</b> (step 17) is stood on the three screw tips over the two rods and wound down with the crank, so all three threads pick up together; the pictures show it wound down. Then tighten the belt with the knob.</p><p><b>Stand the lift with its back edge at the edge of the table</b>: the crank's arm is longer than its shaft is high, so the handle swings below the table top.</p></section>";
  put bevelPage (output ["cat",bevelPage] |> String.replace "<main>" ("<main>" + bevelIntro));
  slidePage = "{site}/builds/linear-slide/index.html";
  slideIntro = "<section><p>A table on a dovetail rail, pulled by the closed 540 mm GT2 loop and turned with a knob: 159 mm of travel, 120 mm for each turn. Everything but the belt is printed. <b>This slide has not been assembled yet, so the fits are untried.</b></p><p>What the pictures do not show. <b>Before step 1</b>, fit the tensioner: drop the nut into the carriage and wind the tension screw fully in, turn its knob flat side down, and slide the carriage into its rails, knob first, until the knob meets the pin on the wall. <b>The belt</b> has its own picture (step 5) but goes on with the pulleys, so take steps 3 to 5 as one: put it round both, teeth inwards, and lower the two onto their posts together, hexagon up on the drive post, letting the front run enter the slot in the table's arm. Press the belt down to the slot's floor. <b>Last</b>, wind the tension screw out of the nut until the belt is lightly taut. Keep it light, and slacken it for storage.</p></section>";
  put slidePage (output ["cat",slidePage] |> String.replace "<main>" ("<main>" + slideIntro));
  # Two pages whose plans say something the hardware does not: the notes put it right.
  trussPage = "{site}/builds/truss/index.html";
  trussIntro = "<section><p>One triangle of printed 2020 rail: two 200 mm legs on a corner cube, a mitred diagonal, and a 45 degree plate on the front and back of each sharp corner. <b>The diagonal takes T-nuts too.</b> The planner's slot model needs a rail square to the bench, so the diagonal is planned as a plain bar: where a step says a screw \"threads into the part\" on the diagonal, it goes into a drop-in M5 T-nut in the diagonal's slot, and the build needs <b>16 T-nuts</b>, not the 8 listed. The two M5x16 screws through the cube go into the legs' centre bores, which are tapped M5 first.</p></section>";
  put trussPage (output ["cat",trussPage] |> String.replace "<main>" ("<main>" + trussIntro));
  trolleyPage = "{site}/builds/trolley-build/index.html";
  trolleyIntro = "<section><p>A four-wheeled trolley with a three-stage gearbox on the front axle. <b>Every screw is printed.</b> The three \"M6x13\" screws in the gearbox steps are the printed size-6 screws (pitch 2, 10 mm hex head), turned in by hand. <b>Put each tyre on its wheel before the wheel goes on its axle</b>; the steps show it after. The tray is not pushed straight down: its back edge goes under the two hooks on the rear crossmember and its front is pressed down between the two snap blades. The battery goes in the bay under the tray before the tray; the wiring is not part of the plan.</p></section>";
  put trolleyPage (output ["cat",trolleyPage] |> String.replace "<main>" ("<main>" + trolleyIntro));
  _ = List.map (fn note -> (name, html) = note; page = "{site}/builds/{name}/index.html";
    put page (output ["cat",page] |> String.replace "<main>" ("<main><section>" + html + "</section>"))) M.notes;
  _ = List.map (fn part -> name = B.baseName part;
    command ["test","-s","{site}/builds/{name}/{name}_plan.json"]) plans;
  command (["coscad","site","--index","{site}/builds"] + List.map B.baseName plans) >>
  command ["test","-s","{site}/builds/index.html"].

# "tank/tank" -> "tank": plans are listed as FOLDER/NAME.
folderOf part = String.slice part 0 (String.find 47 part).

# Content hash of a folder's files (names and bytes), short form.
folderHash dir = line ["sh","-c","cd \"$1\" && find . -type f -print0 | LC_ALL=C sort -z | xargs -0 shasum -a 256 | shasum -a 256 | cut -c1-16","hash",dir].

# What the saved plans depend on in the compiler. By default the `coscad` on PATH, byte for
# byte. manual-update.sol has just installed it from this checkout, and says so with
# MANUAL_COMPILER=checkout: then it is the source a build page is made from, so a change to
# the stress or gear commands keeps every plan.
compilerKey u = if T.env "MANUAL_COMPILER" "" == "checkout" then sourceKey Unit else binaryKey Unit.

binaryKey u = line ["sh","-c","shasum -a 256 \"$(command -v coscad)\" | cut -c1-64"].

# Every module Coscad.Site imports, directly or not, with the geometry kernel, the build
# settings and the tools that compile them. app/ is left out: for `site` it only reads the
# arguments. The cabal file's lists of modules and packaged files are left out too. An import
# with no file to its name means the tree is not laid out as this expects: then the whole binary.
sourceKey u =
  sources = lines (output ["find","src","src-internal","-name","*.hs"]);
  imports = lines (output ["grep","-rE","^import .*Coscad\\.","src","src-internal","--include=*.hs"]);
  edges = List.map (fn l -> at = String.find 58 l; (String.slice l 0 at, moduleFile sources (String.slice l (at + 1) (String.len l)))) imports;
  files = reach edges [moduleFile sources "import Coscad.Site"] |> L.sortWith O.string;
  if List.any (fn f -> f == "") files then binaryKey Unit else
    line (["sh","-c","set -e; \{ shasum -a 256 \"$@\"; find cbits third-party -type f -print0 | LC_ALL=C sort -z | xargs -0 shasum -a 256; sed -E '/^ +(Coscad|Tier|Oracle)[A-Za-z0-9.]*$/d; /^    (scripts|models|experiments|stdlib|test)\\//d' coscad.cabal; cat cabal.project cabal.project.freeze; ghc --numeric-version; c++ --version | head -1; \} | shasum -a 256 | cut -c1-64","source"] + files).

lines text = String.split 10 text |> List.filter (fn l -> l != "").

# "import qualified Coscad.Mesh as M" -> "src/Coscad/Mesh.hs", in whichever source folder has it.
moduleFile sources text =
  named = String.split 32 (String.replace "(" " " text) |> List.filter (String.startsWith "Coscad.");
  case named of [] -> "" | name :: rest ->
    tail = "/" + String.replace "." "/" name + ".hs";
    case List.filter (fn f -> f == "src" + tail or f == "src-internal" + tail) sources of file :: more -> file | [] -> "".

# What `start` leads to. Each round adds one import's depth, and no chain of imports is longer
# than the edges; a round that finds nothing new leaves nothing for the rest to do.
reach edges start =
  (seen, fresh) = List.fold (fn state e -> grow edges state) (start, start) edges;
  seen.

grow edges state =
  (seen, fresh) = state;
  if fresh == [] then state else
    next = List.filter (fn e -> (from, to) = e; List.any (fn f -> f == from) fresh) edges |> List.map (fn e -> (from, to) = e; to);
    new = List.fold (fn acc f -> if List.any (fn s -> s == f) (acc + seen) then acc else f :: acc) [] next;
    (new + seen, new).

# Plan the builds in MANUAL_JOBS processes at once (4 unless set): most of one plan's work is
# one thread's. The longest last time goes first, so none is left running alone at the end; a
# build never timed counts as long.
siteBuilds site scratch sol cache keyed =
  _ = command ["mkdir","-p","{cache}/.seconds"];
  timed = List.map (fn pk -> (part, key) = pk; (lastSeconds cache (B.baseName part), pk)) keyed;
  slowest = L.sortWith (fn a b -> (s, x) = a; (t, y) = b; O.int t s) timed;
  queue = String.join "" (List.map (fn t -> (s, pk) = t; (part, key) = pk; "{part}\n{key}\n") slowest);
  workers = PipelineSpec [P.spec ["xargs","-P",T.env "MANUAL_JOBS" "4","-n","2",sol,"scripts/build-manual.sol","--one",site,scratch,cache]]
    (PipeBytes (unwrap (Utf8.encode queue))) PipeOutputInherit PipeOutputInherit 0 PipeFail;
  case Proc.pipeline workers of
    Ok (PipelineResult 0 _ _ _) -> Unit
  | Ok (PipelineResult code _ _ _) -> error "a build failed to plan (xargs exited {code})"
  | Err why -> error (str why).

# Read through a process: the workers rewrite these files, and a transactional read of one
# would be a conflict at commit.
lastSeconds cache name =
  unwrap (Try.parseInt (line ["sh","-c","cat \"$1\" 2>/dev/null || echo 100000","seconds","{cache}/.seconds/{name}"])).

now u = unwrap (Try.parseInt (line ["date","+%s"])).

# One build's pages: reuse the cached copy when its inputs and the compiler are
# unchanged, otherwise plan it alone and replace its cache entry.
siteBuild site scratch cache part key =
  name = B.baseName part;
  cached = "{cache}/{name}/{key}";
  if P.succeeded (Proc.query (P.spec ["test","-s","{cached}/build.json"])) then
    print "{name}: unchanged, reusing {key}";
    command ["cp","-R",cached,"{site}/builds/{name}"]
  else
    out = tempDir "coscad-manual-build";
    started = now Unit;
    _ = command ["coscad","site",out,"{scratch}/{part}.assemble"] >>
        command ["rm","-rf","{cache}/{name}"] >>
        command ["mkdir","-p","{cache}/{name}"] >>
        command ["cp","-R","{out}/{name}",cached] >>
        command ["rm","-rf",out];
    seconds = now Unit - started;
    put "{cache}/.seconds/{name}" "{seconds}\n" >>
    print "{name}: planned in {seconds} s" >>
    command ["cp","-R",cached,"{site}/builds/{name}"].

# Swap the finished site in: stage a copy beside the output (same file system), then two renames.
publish site outputDir =
  staged = "{outputDir}.tmp";
  old = "{outputDir}.old";
  _ = command ["rm","-rf",staged,old] >>
      command ["cp","-R",site,staged] >>
      command ["chmod","-R","a+rX",staged];
  _ = if P.succeeded (Proc.query (P.spec ["test","-e",outputDir])) then command ["mv",outputDir,old] else Unit;
  command ["mv",staged,outputDir] >>
  command ["rm","-rf",old].

build outputDir =
  sol = case unwrap (Env.get "SOL") of EnvText path -> (if path == "" then "sol" else path) | EnvMissing -> "sol";
  revision = gitStamp Unit;
  stamp = line ["date","-u","+%Y-%m-%d %H:%MZ"];
  # Planned build pages are cached by content; MANUAL_CACHE overrides the folder.
  cache = case unwrap (Env.get "MANUAL_CACHE") of EnvText path -> (if path == "" then "{outputDir}-cache" else path) | EnvMissing -> "{outputDir}-cache";
  site = tempDir "coscad-manual-site";
  scratch = tempDir "coscad-manual-input";
  documents site scratch revision stamp;
  assemblies site scratch sol cache;
  # Run the finishing transaction to completion before copying its output.
  _ = command [sol,"scripts/finish-manual.sol",site];
  put "{site}/version.json" ("\{\"commit\": \"{revision}\", \"built\": \"{stamp}\"\}\n");
  # PipePublish creates private files. Apply the caller's umask for public pages.
  command ["chmod","=rw","{site}/version.json","{site}/man.html"] >>
  publish site outputDir >>
  command ["rm","-rf",site,scratch] >>
  print "manual built at {outputDir} ({revision})".

>! case args Unit of
    ["--stage",dir] -> stage dir (T.env "SOL" "sol")
  | ["--plans"] -> print (String.join "\n" plans)
  | ["--key"] -> print (compilerKey Unit)
  | ["--one",site,scratch,cache,part,key] -> siteBuild site scratch cache part key
  | [out] -> build out
  | _ -> error "usage: build-manual.sol OUTDIR, --stage DIR, --plans, or --key".
