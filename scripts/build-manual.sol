# Assemble the documentation pages, man page and the rendered assembly guides.
# Build pages are cached per build by a hash of its inputs and the coscad binary,
# so an update replans only the builds that changed.

Git = use "sol/lib/git".
P = use "sol/lib/proc".
B = use "sol/lib/base".
L = use "std/list".
O = use "std/order".
T = use "../models/lib/tools".

pages = [("README","Overview"),("docs/ORBIT-TOWER","Orbit Tower notes"),("docs/LANGEXTENSION","Language"),
         ("docs/TOPOLOGICAL","Topological"),("docs/MANUFACTURING","Manufacturing"),("docs/PLAN","Build plans"),
         ("docs/LESSONS","Lessons"),("docs/SYNTAX","Syntax modes"),("docs/EXAMPLES","Examples"),
         ("docs/TESSERACT","Tesseract"),("CHANGELOG","Changelog")].

plans = ["plan/corner_pair","corner/corner","plan/cube","bow3/bow3","ball/ball","tesseract/tesseract","orbit-tower/orbit-tower","tank/tank","spiral/spiral-launcher-build","sg90/sg90-rack","gearbox/tt-m5-gearbox","handcrank/hand-crank",
  "server1u/server-1u-box","server1u/server-1u-shelf","cube110/panel-braced-cube","orbit2/orbit-tower-v2",
  "watertank/water-tank-floor-corner","watertank/water-tank-unit-bay","coupon/coupon-rail-example","bowglider/bow-glider","lift/lift-tall-crank","liftbevel/lift-tall-bevel","slide/linear-slide"].

# The tall lift's planned parts, each in its assembled place (see lift-tall-crank.assemble for
# the two stand-ins: the tensioner in the base, plain bores in the platform).
liftParts = [
  ("base","base |> add (carriage |> rotz 180 |> move ix i_y 0) |> add (nut |> roty 90 |> move (nut_x + 0.25 + nut_t) 0 ax |> rotz 180 |> move ix i_y 0) |> add (tscrew |> roty -90 |> move (x_end + knob_h) 0 ax |> rotz 180 |> move i_x i_y 0)"),
  ("rod_a","rod |> move (s / 2) rod_in 0"),
  ("rod_b","rod |> move (s - rod_in) (s / 2) 0"),
  ("pivot","pivot |> move d_x d_y 0"),
  ("pulley","drive |> move d_x d_y z_dp"),
  ("screw_a","screw_on"),
  ("screw_b","screw_on |> x s"),
  ("screw_c","screw_on |> move s s 0"),
  ("idler","idler |> move ix i_y seat"),
  ("belt","belt_on"),
  ("platform","(platform |> cut plan_bore |> cut (plan_bore |> x s) |> cut (plan_bore |> move s s 0)) |> z (seat + hub)"),
  ("crank","crank |> move d_x d_y stub_top"),
  ("handle","handle |> rotz 180 |> rotx 180 |> move ck_len 0 (1 + ck_t + handle_h + 0.6) |> move d_x d_y stub_top")].

# The right-angle crank build: the same lift with the bevel drive in place of the pivot, crank and
# handle. The hub and pulley are turned with the gear, which is posed for its teeth to mesh, so the
# hexagons line up. The arm's nut has a plain bore (see lift-tall-bevel.assemble).
bevelParts = List.filter (fn pm -> (part, _) = pm; not (List.has part ["pivot","crank","handle","pulley"])) liftParts + [
  ("bracket","bracket_open |> move d_x d_y 0"),
  ("pinion_shaft","pinion_on"),
  ("bearing_cap","cap |> move d_x d_y 0"),
  ("bevel_gear","gear_on"),
  ("hub","bhub |> rotz bv_ph |> move d_x d_y z_dp"),
  ("pulley","drive |> rotz bv_ph |> move d_x d_y z_dp"),
  ("key","key |> move d_x d_y 21.8"),
  ("arm","arm |> rotz (0 - 30 - bv_ang) |> rotx -90 |> move d_x (d_y + bv_j1) z_bv"),
  ("arm_nut","armnut |> cut (zcyl 4.4 30) |> rotz 75 |> z (ck_t + 6) |> rotz (0 - 30 - bv_ang) |> rotx -90 |> move d_x (d_y + bv_j1) z_bv")].

# The linear slide's planned parts, each in its assembled place (see linear-slide.assemble for the
# stand-in: the tensioner in the base). The frames are the axes of the three screw
# joints, measured from the base's corner at (x_start, -64, 0).
slideParts = [
  ("base","base |> add carriage_on |> add nut_on |> add screw_on |> frame stop_hole bot+lft+fwd top bak (stop_x - x_start) (ry + 64) (z_rail + 6.05) |> frame drive_post bot+lft+fwd top bak (0 - x_start) 64 (seat + hd + play + 0.42) |> frame idler_post bot+lft+fwd top bak (at_x - x_start) 64 (seat + hp + play + 0.42)"),
  ("table","table_on"),
  ("stop","stop_on |> frame seat top bot bak"),
  ("pulley","drive_on"),
  ("idler","idler_on"),
  ("belt","belt_on"),
  ("cap_drive","cap_d |> frame seat bot bot bak"),
  ("cap_idler","cap_i |> frame seat bot bot bak"),
  ("knob","knob_on")].

output argv = unwrap (P.output (Proc.query (P.spec argv))).

line argv = Str.trim (output argv).

command argv = T.command argv.

put path contents =
  pipe = PipelineSpec [P.spec ["cat"]] (PipeBytes (unwrap (Utf8.encode contents))) (PipePublish path True) PipeOutputInherit 0 PipeFail;
  case Proc.pipeline pipe of Ok (PipelineResult 0 _ _ _) -> Unit | other -> error "cannot write {path}: {other}".

gitStamp u =
  rev = case Git.shortHead (Git.repo ".") of Ok s -> Str.trim s | Err why -> "dev";
  clean = Git.hasTrackedChanges (Git.repo ".") == Ok False;
  rev + (if clean then "" else "-dirty").
pageName key = if key == "README" then "index" else Str.lower (B.baseName key).

sourceOf key =
  if exists "{key}.md" then "{key}.md" else
    suffix = "-" + B.baseName key + ".md";
    names = ls "docs" |> List.filter (Str.endsWith suffix) |> L.sortWith O.string |> List.rev;
    case names of name :: rest -> "docs/{name}" | [] -> error "no docs page for {key}".

# A build whose parts sit in subfolders, or whose assembly's name is too plain for the index:
# copy the folder's .coscad files as they lie, and the assembly under the build's name.
copyBuild source dest assembly name =
  _ = command ["mkdir","-p",dest];
  _ = command ["rsync","-a","--prune-empty-dirs","--include=*/","--include=*.coscad","--exclude=*","{source}/","{dest}/"];
  command ["cp","{source}/{assembly}.assemble","{dest}/{name}.assemble"].

copyShapes source dest assembly =
  _ = command ["mkdir","-p",dest];
  shapes = ls source |> List.filter (Str.endsWith ".coscad") |> List.map (fn name -> "{source}/{name}");
  if shapes == [] then error "no CoScad parts in {source}" else
    command (["cp"] + shapes + (if assembly == "" then [] else ["{source}/{assembly}.assemble"]) + [dest]).

documents site scratch revision stamp =
  nav = "<nav class=\"top\"><a class=\"brand\" href=\"index.html\">CoScad manual</a>\n" +
        "<a href=\"builds/orbit-tower/index.html\">Orbit Tower instructions</a>\n" +
        Str.join "\n" (List.map (fn page -> (key,title) = page; "<a href=\"{pageName key}.html\">{title}</a>") pages) +
        "\n<a href=\"man.html\">man coscad</a><a href=\"builds/index.html\">Builds</a></nav>\n";
  foot = "<footer>coscad {revision} · built {stamp} · <a href=\"https://github.com/hyperswine/coscad\">source</a></footer>\n";
  _ = put "{scratch}/nav.html" nav;
  _ = put "{scratch}/foot.html" foot;
  _ = command ["mkdir","-p","{site}/assets/orbit-tower"];
  _ = command ["cp","deploy/manual.css","{site}/manual.css"];
  _ = command ["cp","models/orbit-tower/assembled.png","models/orbit-tower/bed.png","{site}/assets/orbit-tower"];
  _ = List.map (fn page -> (key,title) = page;
    command ["pandoc","-s","-f","gfm","-t","html5","--css","manual.css","--metadata","title={title} · CoScad",
             "-B","{scratch}/nav.html","-A","{scratch}/foot.html",sourceOf key,"-o","{site}/{pageName key}.html"]) pages;
  man = output ["mandoc","-T","html","-O","fragment","man/coscad.1"];
  head = "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\"><meta name=\"viewport\" content=\"width=device-width, initial-scale=1\"><title>man coscad</title><link rel=\"stylesheet\" href=\"manual.css\"></head><body>\n";
  put "{site}/man.html" (head + nav + man + foot + "</body></html>\n").

# One build from a single file of named solids: each planned part is the model's definitions with one main, beside its assembly.
liftBuild defs parts dir assembly =
  _ = command ["mkdir","-p",dir];
  _ = List.map (fn pm -> (part, main) = pm; put "{dir}/{part}.coscad" (defs + "\nplan_bore = zcyl 4.7 80\nmain = {main}\n")) parts;
  command ["cp",assembly,dir].

assemblies site scratch sol cache =
  _ = List.map (fn name -> command ["cp","-R","examples/assemble/{name}","{scratch}/{name}"]) ["plan","bow3","ball"];
  _ = copyShapes "models/tesseract-v3-threaded" "{scratch}/tesseract" "";
  _ = command [sol,"models/tesseract-v3-threaded/instructions.sol","models/tesseract-v3-threaded/tesseract.assemble","{scratch}/tesseract/tesseract.assemble"];
  _ = copyShapes "examples/assemble" "{scratch}/corner" "corner";
  _ = copyShapes "models/orbit-tower" "{scratch}/orbit-tower" "orbit-tower";
  _ = copyShapes "models/tank-model-2020" "{scratch}/tank" "tank";
  _ = copyShapes "models/spiral-launcher" "{scratch}/spiral" "spiral-launcher-build";
  _ = copyShapes "models/sg90-rack/press-fit" "{scratch}/sg90" "sg90-rack";
  # The hand-crank parts carry the gearbox definitions, so they plan on their own.
  _ = copyShapes "models/tt-propeller-gearbox/m5/hand-crank" "{scratch}/handcrank" "hand-crank";
  # The print plate and assembly share the same named gearbox solids.
  gearbox = "models/tt-propeller-gearbox/m5";
  gearDir = "{scratch}/gearbox";
  _ = command ["mkdir","-p",gearDir];
  definitions = output ["sed","/^main =/d","{gearbox}/gearbox.coscad"];
  _ = List.map (fn part -> put "{gearDir}/{part}.coscad" (definitions + "\nmain = {part}\n")) ["base","driver","idler","output","cover"];
  _ = command ["cp","docs/evidence/2026-11-24-assembly-planner/train.assemble","{gearDir}/tt-m5-gearbox.assemble"];
  # the launcher's feet are the tank model's 100 mm rails, referenced as ../tank-model-2020/rail100.coscad
  _ = command ["mkdir","-p","{scratch}/tank-model-2020"];
  _ = command ["cp","models/tank-model-2020/rail100.coscad","{scratch}/tank-model-2020/"];
  _ = copyBuild "models/server-1u" "{scratch}/server1u" "box" "server-1u-box";
  _ = copyBuild "models/server-1u" "{scratch}/server1u" "shelf" "server-1u-shelf";
  _ = copyBuild "models/panel-braced-cube" "{scratch}/cube110" "back-side" "panel-braced-cube";
  _ = copyBuild "models/orbit-tower-v2" "{scratch}/orbit2" "orbit-tower" "orbit-tower-v2";
  _ = copyBuild "models/water-tank-2020" "{scratch}/watertank" "floor-corner" "water-tank-floor-corner";
  _ = copyBuild "models/water-tank-2020" "{scratch}/watertank" "unit-bay" "water-tank-unit-bay";
  _ = copyBuild "models/pla-bow-launcher" "{scratch}/bowglider" "glider-build" "bow-glider";
  # The tall lift is one file of named solids; each planned part is that file with one main.
  lift = "models/gt2-screw-lift";
  liftDefs = output ["sed","/^main =/d","{lift}/lift-tall.coscad"];
  _ = liftBuild liftDefs liftParts "{scratch}/lift" "{lift}/lift-tall-crank.assemble";
  _ = liftBuild liftDefs bevelParts "{scratch}/liftbevel" "{lift}/lift-tall-bevel.assemble";
  # The linear slide is one file of named solids too.
  slide = "models/gt2-linear-slide";
  slideDefs = output ["sed","/^main =/d","{slide}/linear-slide.coscad"];
  _ = liftBuild slideDefs slideParts "{scratch}/slide" "{slide}/linear-slide.assemble";
  # the coupon example clamps in ../general-purpose-clamp/rail-body.coscad
  _ = copyBuild "models/coupon-bending-test" "{scratch}/coupon" "rail-example" "coupon-rail-example";
  _ = command ["mkdir","-p","{scratch}/general-purpose-clamp"];
  _ = command ["cp","models/general-purpose-clamp/rail-body.coscad","{scratch}/general-purpose-clamp/"];
  _ = command ["find",scratch,"-name","*.png","-delete"];
  _ = command ["mkdir","-p","{site}/builds",cache];
  # Fingerprint every build before planning any: builds that share an input
  # folder (plan/) write their outputs into it.
  compiler = line ["sh","-c","shasum -a 256 \"$(command -v coscad)\" | cut -c1-64"];
  shared = folderHash "{scratch}/tank-model-2020";
  keyed = List.map (fn part -> (part, line ["sh","-c","printf '%s\\n' \"$@\" | shasum -a 256 | cut -c1-16","key",
      compiler, shared, part, folderHash "{scratch}/{folderOf part}"])) plans;
  _ = List.map (fn pk -> (part, key) = pk; siteBuild site scratch cache part key) keyed;
  gearPage = "{site}/builds/tt-m5-gearbox/index.html";
  notes = output ["pandoc","-f","gfm","-t","html5","{gearbox}/README.md"];
  intro = "<section><p>The illustrated steps cover the housing and five gears. See the assembly notes for the motor mount, propeller collar, spacers and eight M5 fasteners.</p><details><summary>Full assembly notes and hardware</summary>{notes}</details></section>";
  # Read through a process: a transactional read of a page this statement then republishes
  # immediately is a conflict at commit.
  _ = put gearPage (output ["cat",gearPage] |> Str.replace "<main>" ("<main>" + intro));
  crankPage = "{site}/builds/hand-crank/index.html";
  crankNotes = output ["pandoc","-f","gfm","-t","html5","models/tt-propeller-gearbox/m5/hand-crank/README.md"];
  crankIntro = "<section><p>Converts the M5 gearbox to a hand crank. The base and input gear are the existing gearbox parts; the stand, cover, crank, sleeve and knob are new.</p><details><summary>Full notes, checks and print record</summary>{crankNotes}</details></section>";
  _ = put crankPage (output ["cat",crankPage] |> Str.replace "<main>" ("<main>" + crankIntro));
  liftPage = "{site}/builds/lift-tall-crank/index.html";
  liftIntro = "<section><p>The tall GT2 screw lift with the modular drive, built with the hand crank: the crank pivot is pressed into the servo's socket. For the servo build, press the servo with its adapter into the same socket and leave the crank off.</p><p>Three things the pictures do not show as they happen. <b>Before step 1</b>, fit the tensioner: lower the carriage inside the frame and slide it into its rails, drop the nut in, and turn the tension screw a few turns into it. <b>The belt</b> has its own picture (step 9) but goes on with the screws (steps 6 to 8): put it round the three screws and the drive pulley, teeth inwards, then pull it out past the idler post; if the idler is already on, lift it off and drop it back over the belt. <b>The platform</b> (step 10) is stood on the three screw tips over the two rods and wound down by turning the drive pulley, so all three threads pick up together; the pictures show it wound down. Then tighten the belt with the knob.</p></section>";
  _ = put liftPage (output ["cat",liftPage] |> Str.replace "<main>" ("<main>" + liftIntro));
  bevelPage = "{site}/builds/lift-tall-bevel/index.html";
  bevelIntro = "<section><p>The tall GT2 screw lift with the right-angle crank: a bevel gearbox stands in the servo's socket and the crank comes out of the back, so the handle turns like a winch. Two turns of the handle make one of the drive pulley; full travel is about seven turns. For the crank on top of the pulley, see <a href=\"../lift-tall-crank/index.html\">lift-tall-crank</a>.</p><p><b>Use the open bracket and its bearing cap.</b> The bracket printed before 2026-12-12 has a closed shaft bearing, and the pinion shaft cannot be got into it. Print <code>plate_bracket_open</code>; every other part is unchanged. Trim the mouse ear off the cap's outer face. This gearbox has not been assembled yet, so the fits are untried.</p><p>What the pictures do not show. <b>Before step 1</b>, fit the tensioner: lower the carriage inside the frame and slide it into its rails, drop the nut in, and turn the tension screw a few turns into it. <b>The gearbox</b> (steps 3 to 8): a little grease on the shaft, the cone behind the pinion and the hub's spigot; turn the shaft by hand until the gear drops into mesh, and check it turns freely before the pulley goes on. The bearing cap is loose until the crank arm is on: the arm is what keeps it in. <b>The belt</b> has its own picture (step 15) but goes on with the screws (steps 12 to 14): put it round the three screws and the drive pulley, teeth inwards, then pull it out past the idler post; if the idler is already on, lift it off and drop it back over the belt. <b>The platform</b> (step 17) is stood on the three screw tips over the two rods and wound down with the crank, so all three threads pick up together; the pictures show it wound down. Then tighten the belt with the knob.</p><p><b>Stand the lift with its back edge at the edge of the table</b>: the crank's arm is longer than its shaft is high, so the handle swings below the table top.</p></section>";
  _ = put bevelPage (output ["cat",bevelPage] |> Str.replace "<main>" ("<main>" + bevelIntro));
  slidePage = "{site}/builds/linear-slide/index.html";
  slideIntro = "<section><p>A table on a dovetail rail, pulled by the closed 540 mm GT2 loop and turned with a knob: 159 mm of travel, 120 mm for each turn. Everything but the belt is printed. <b>This slide has not been assembled yet, so the fits are untried.</b></p><p>What the pictures do not show. <b>Before step 1</b>, fit the tensioner: drop the nut into the carriage and wind the tension screw fully in, turn its knob flat side down, and slide the carriage into its rails, knob first, until the knob meets the pin on the wall. <b>The belt</b> has its own picture (step 5) but goes on with the pulleys, so take steps 3 to 5 as one: put it round both, teeth inwards, and lower the two onto their posts together, hexagon up on the drive post, letting the front run enter the slot in the table's arm. Press the belt down to the slot's floor. <b>Last</b>, wind the tension screw out of the nut until the belt is lightly taut. Keep it light, and slacken it for storage.</p></section>";
  _ = put slidePage (output ["cat",slidePage] |> Str.replace "<main>" ("<main>" + slideIntro));
  _ = List.map (fn part -> name = B.baseName part;
    command ["test","-s","{site}/builds/{name}/{name}_plan.json"]) plans;
  _ = command (["coscad","site","--index","{site}/builds"] + List.map B.baseName plans);
  command ["test","-s","{site}/builds/index.html"].

# "tank/tank" -> "tank": plans are listed as FOLDER/NAME.
folderOf part = Str.slice part 0 (Str.find 47 part).

# Content hash of a folder's files (names and bytes), short form.
folderHash dir = line ["sh","-c","cd \"$1\" && find . -type f -print0 | LC_ALL=C sort -z | xargs -0 shasum -a 256 | shasum -a 256 | cut -c1-16","hash",dir].

# One build's pages: reuse the cached copy when its inputs and the compiler are
# unchanged, otherwise plan it alone and replace its cache entry.
siteBuild site scratch cache part key =
  name = B.baseName part;
  cached = "{cache}/{name}/{key}";
  if P.succeeded (Proc.query (P.spec ["test","-s","{cached}/build.json"])) then
    _ = print "{name}: unchanged, reusing {key}";
    command ["cp","-R",cached,"{site}/builds/{name}"]
  else
    out = tempDir "coscad-manual-build";
    _ = command ["coscad","site",out,"{scratch}/{part}.assemble"];
    _ = command ["rm","-rf","{cache}/{name}"];
    _ = command ["mkdir","-p","{cache}/{name}"];
    _ = command ["cp","-R","{out}/{name}",cached];
    _ = command ["rm","-rf",out];
    command ["cp","-R",cached,"{site}/builds/{name}"].

# Swap the finished site in: stage a copy beside the output (same file system), then two renames.
publish site outputDir =
  staged = "{outputDir}.tmp";
  old = "{outputDir}.old";
  _ = command ["rm","-rf",staged,old];
  _ = command ["cp","-R",site,staged];
  _ = command ["chmod","-R","a+rX",staged];
  _ = if P.succeeded (Proc.query (P.spec ["test","-e",outputDir])) then command ["mv",outputDir,old] else Unit;
  _ = command ["mv",staged,outputDir];
  command ["rm","-rf",old].

build outputDir =
  sol = case unwrap (Env.get "SOL") of EnvText path -> (if path == "" then "sol" else path) | EnvMissing -> "sol";
  revision = gitStamp Unit;
  stamp = line ["date","-u","+%Y-%m-%d %H:%MZ"];
  # Planned build pages are cached by content; MANUAL_CACHE overrides the folder.
  cache = case unwrap (Env.get "MANUAL_CACHE") of EnvText path -> (if path == "" then "{outputDir}-cache" else path) | EnvMissing -> "{outputDir}-cache";
  site = tempDir "coscad-manual-site";
  scratch = tempDir "coscad-manual-input";
  _ = documents site scratch revision stamp;
  _ = assemblies site scratch sol cache;
  # Run the finishing transaction to completion before copying its output.
  _ = command [sol,"scripts/finish-manual.sol",site];
  _ = put "{site}/version.json" ("\{\"commit\": \"{revision}\", \"built\": \"{stamp}\"\}\n");
  # PipePublish creates private files. Apply the caller's umask for public pages.
  _ = command ["chmod","=rw","{site}/version.json","{site}/man.html"];
  _ = publish site outputDir;
  _ = command ["rm","-rf",site,scratch];
  print "manual built at {outputDir} ({revision})".

>! case args Unit of [out] -> build out | _ -> error "usage: build-manual.sol OUTDIR".
