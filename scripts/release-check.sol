# release check: the VS Code extension follows the tool's major version, a
# release ships the extension at its own version, and the public API (the
# command line and the cabal-exposed Haskell library) moved in step with the
# version since the last release. CoScad follows the Haskell PVP (CHANGELOG,
# docs/2026-12-14-V2-INTENT.md), so the first two components are the major
# version and the third is the minor version.
#
#   release-check.sol check [--coscad PATH] [--with-compiler GHC] [--assets DIR] [--tag TAG] [--baseline FILE]
#   release-check.sol snapshot [--coscad PATH] [--with-compiler GHC] [--output FILE]
#   release-check.sol api [--coscad PATH] [--with-compiler GHC]
#
# Snapshots live in release/api/v<version>.txt, one per release. See
# docs/2026-12-17-RELEASE-CHECK.md for what is and is not compared.
C = use "sol/lib/cli".
J = use "std/jsondoc".
L = use "std/list".
O = use "std/order".
P = use "sol/lib/proc".

snapshotDir = "release/api".

# --- processes -------------------------------------------------------------

runProc argv = unwrap (Proc.runNow (utf8 (ProcessSpec argv "" [] "" 0))).
runIn dir argv = unwrap (Proc.runNow (utf8 (ProcessSpec argv dir [] "" 0))).
# Every child runs in a UTF-8 locale. Under the C locale GHCi prints each
# glyph operator of Coscad.Dsl as '?', so distinct exports collapse into the
# same key and the snapshot depends on the caller's locale; CI containers
# often have no UTF-8 locale set.
utf8 spec = P.withEnv "LC_ALL" "C.UTF-8" spec.
runInStdin dir input argv = unwrap (Proc.runNow (utf8 (P.withStdin input (ProcessSpec argv dir [] "" 0)))).
ok argv = ProcessResult code out err = runProc argv; if code == 0 then out else error "{argv} exited {code}: {err}{out}".
pathThere flag path = ProcessResult code _ _ = runProc ["test",flag,path]; code == 0.
sorted xs = L.unique xs |> L.sortWith O.string.
stdinOf input argv = ProcessResult code out err = unwrap (Proc.runNow (P.withStdin input (P.spec argv)));
  if code == 0 then out else error "{argv} exited {code}: {err}".

# --- versions --------------------------------------------------------------

numbers text = List.map (fn p -> unwrap (Try.parseInt p)) (String.split 46 text).
# Compare component by component, padding the shorter with zeros, because the
# tool has four components (2.0.0.0) and the extension three (2.0.0).
component i v = case List.drop i (numbers v) of h :: _ -> h | [] -> 0.
cmpVersions a b = cmpPadded (numbers a) (numbers b).
pad4 xs = xs + List.map (fn _ -> 0) (List.drop (List.len xs) [0,0,0,0]).
# Zero-padded decimal text, so ordinary string order is numeric order.
padText n = t = "{n}"; String.repeat 6 "0" |> fn z -> String.slice (z + t) (String.len z + String.len t - 6) (String.len z + String.len t).
versionKey v = String.join "." (List.map padText (pad4 (numbers v))).
cmpPadded a b = ka = String.join "." (List.map padText (pad4 a)); kb = String.join "." (List.map padText (pad4 b));
  if ka == kb then 0 else if ka < kb then 0 - 1 else 1.

# Under the PVP the first two components are the major version: changing
# either is a breaking release. The third is the minor version, for
# additions. The fourth is for changes that do not touch the API.
pvpLevel base cur =
  if or (component 0 base != component 0 cur) (component 1 base != component 1 cur) then "major"
  else if component 2 base != component 2 cur then "minor"
  else if cmpVersions base cur != 0 then "patch" else "none".

cabalVersion root =
  ls = List.filter (fn l -> String.startsWith "version:" l) (String.lines (readPath "{root}/coscad.cabal"));
  case ls of l :: _ -> (case String.words l of _ :: v :: _ -> v | _ -> error "coscad.cabal: bad version line") | [] -> error "coscad.cabal has no version".

jsonField path key =
  j = unwrap (J.parse (readPath path));
  case J.get key j of Ok (J.JStr s) -> s | _ -> error "{path}: no string field {key}".

# --- the API snapshot ------------------------------------------------------

# One entry per line, "<kind>\t<key>\t<value>", sorted. The key names the
# export (a command, an option, a module, a name); the value is what it is
# (usage, option spelling, signature). Keeping them apart lets the comparison
# tell an addition (new key) from a change or removal (same key, new value).
entry kind key value = "{kind}\t{key}\t{value}".

# Lines after the first line whose trimmed text is header, up to the next blank line.
between header lines =
  step = fn acc -> fn l ->
    (started, closed, kept) = acc;
    if closed then acc
    else if started then (if String.trim l == "" then (started, True, kept) else (started, closed, kept + [l]))
    else if String.trim l == header then (True, False, kept) else acc;
  (_, _, kept) = List.fold step (False, False, []) lines;
  kept.

# An option line is "  -o, --output FILE           where to write ...": the
# spec ends at the first runProc of two or more spaces. Help prose can also start
# with "--openscad", so a line only counts when every word of its spec is a
# flag, '|', or an upper-case value name such as FILE or G_PER_CM3.
optionLines help =
  candidates = List.filter (fn l -> String.startsWith "  -" l) (String.lines help);
  specs = String.lines (stdinOf (String.join "\n" candidates + "\n") ["sed","-E","s/^(  [^ ].*[^ ])  +.*$/\\1/; s/^  //"]);
  List.filter isOptionSpec specs.
isOptionSpec spec =
  ws = String.words spec;
  and (ws != []) (List.all (fn w -> or (String.startsWith "-" w) (or (w == "|") (isValueName w))) ws).
isValueName w = and (w != "") (String.trim (stdinOf w ["tr","-d","A-Z0-9_,|"]) == "").
optionName spec = longs = List.filter (fn w -> String.startsWith "--" w) (String.words spec);
  case longs of l :: _ -> l | [] -> case String.words spec of s :: _ -> String.replace "," "" s | [] -> "".

helpEntries coscad label argv =
  ProcessResult code out err = runProc ([coscad] + argv + ["--help"]);
  _ = if code == 0 then Unit else error "coscad {String.join " " argv} --help exited {code}: {err}";
  lines = String.lines out;
  usage = List.filter (fn l -> String.startsWith "Usage:" l) lines;
  [entry "cli" label label] +
  List.map (fn u -> entry "cli-usage" label (String.trim u)) usage +
  List.map (fn spec -> entry "cli-option" "{label} {optionName spec}" spec) (optionLines out).

overviewEntries coscad =
  ProcessResult code out err = runProc [coscad,"--help"];
  _ = if code == 0 then Unit else error "coscad --help exited {code}: {err}";
  lines = String.lines out;
  cmds = between "Commands:" lines;
  names = List.concat (List.map (fn l -> case String.words l of w :: _ -> if String.startsWith "--" w then [] else [w] | [] -> []) cmds);
  exits = List.map (fn l -> String.trim l) (exitBlock lines);
  (names, List.map (fn n -> entry "cli" n n) names + List.map (fn e -> entry "cli-exit" e e) exits).
# The overview's "Exit status:" paragraph, since exit statuses are part of the
# frozen command line (REFERENCE section 1).
# The overview's "Exit status:" paragraph: that line and the lines after it
# until a blank line. Exit statuses are part of the frozen command line
# (REFERENCE section 1).
exitBlock lines =
  step = fn acc -> fn l ->
    (started, closed, kept) = acc;
    if closed then acc
    else if started then (if String.trim l == "" then (started, True, kept) else (started, closed, kept + [l]))
    else if String.startsWith "Exit status:" (String.trim l) then (True, False, [String.trim l]) else acc;
  (_, _, kept) = List.fold step (False, False, []) lines;
  kept.

capabilitiesEntries coscad =
  ProcessResult code out err = runProc [coscad,"capabilities","--json"];
  _ = if code == 0 then Unit else error "coscad capabilities --json exited {code}: {err}";
  caps = unwrap (J.parse out);
  strs key = case J.get key caps of Ok (J.JArr xs) -> List.map (fn x -> case x of J.JStr s -> s | _ -> J.pretty x) xs | Ok (J.JStr s) -> [s] | Ok other -> [J.pretty other] | Err _ -> [];
  mats = case J.get "materials" caps of Ok (J.JArr xs) -> List.map (fn x -> case J.get "name" x of Ok (J.JStr s) -> s | _ -> J.pretty x) xs | _ -> [];
  # The version field changes with every release, so it is left out.
  [entry "capabilities" "schema" (String.join "" (strs "schema")), entry "capabilities" "default_backend" (String.join "" (strs "default_backend"))] +
  List.map (fn b -> entry "capabilities" "backend {b}" b) (strs "backends") +
  List.map (fn f -> entry "capabilities" "feature {f}" f) (strs "features") +
  List.map (fn m -> entry "capabilities" "material {m}" m) mats.

# Exit statuses of fixed invocations, runProc in a scratch directory so nothing is
# written into the checkout. Each probe pins one documented status.
probes = [
  ("no command", [], 1),
  ("unknown command", ["bogus"], 1),
  ("bare file is an error", ["examples/bracket.coscad"], 1),
  ("--help", ["--help"], 0),
  ("help", ["help"], 0),
  ("--version", ["--version"], 0),
  ("-V", ["-V"], 0),
  ("version", ["version"], 0),
  ("command --help", ["stl","--help"], 0),
  ("help command", ["help","stl"], 0),
  ("missing input file", ["stl","does-not-exist.coscad"], 1),
  ("missing argument", ["stl"], 1),
  ("unknown option", ["stl","examples/bracket.coscad","--bogus"], 1),
  ("unknown option to doctor", ["doctor","--bogus"], 1),
  ("export without --openscad", ["export","examples/bracket.coscad"], 1),
  ("analyze without analysis", ["analyze"], 1),
  ("unknown analysis", ["analyze","bogus","x"], 1),
  ("validate ok", ["validate","examples/bracket.coscad"], 0),
  ("validate syntax error", ["validate","syntax-error.coscad"], 1),
  ("stl ok", ["stl","examples/bracket.coscad","-o","out.stl"], 0),
  ("export --openscad ok", ["export","--openscad","examples/bracket.coscad"], 0),
  ("check overlap (exit 2)", ["check","examples/assemble/corner.assemble"], 2),
  ("check ok", ["check","examples/assemble/frame.assemble"], 0)].
probeEntries root coscad =
  dir = tempDir "coscad-release-check";
  _ = ok ["cp","-R","{root}/examples","{dir}/examples"];
  # Written by a process, not writePath: writePath is queued until the
  # statement commits, and the probes below run immediately.
  _ = ok ["sh","-c","printf 'cube 1\\n' > \"$1\"","sh","{dir}/syntax-error.coscad"];
  List.map (fn probe -> case probe of (name, argv, _) ->
    ProcessResult code _ _ = runIn dir ([coscad] + argv);
    entry "cli-status" name "{code}") probes.

# --- Haskell API -----------------------------------------------------------

withCompilerFlag w = if w == "" then [] else ["-w",w].
cabalField w name = ProcessResult code out _ = runProc (["cabal","path"] + withCompilerFlag w);
  ls = List.filter (fn l -> String.startsWith "{name}:" l) (String.lines out);
  case ls of l :: _ -> String.trim (String.slice l (String.len name + 1) (String.len l)) | [] -> error "cabal path has no {name}".

exposedModules root w =
  cid = cabalField w "compiler-id";
  conf = "{root}/dist-newstyle/packagedb/{cid}/coscad-{cabalVersion root}-inplace.conf";
  _ = if pathThere "-f" conf then Unit else error "{conf} not found (build the library first)";
  exposedCollect (String.lines (readPath conf)).
# The indented module names after "exposed-modules:", up to the next field.
exposedCollect lines =
  step = fn acc -> fn l ->
    (on, done, mods) = acc;
    if done then acc
    else if String.startsWith "exposed-modules:" l then (True, False, mods)
    else if on then (if String.startsWith " " l then (on, done, mods + String.words l) else (on, True, mods))
    else acc;
  (_, _, mods) = List.fold step (False, False, []) lines;
  mods.

# ghci reads the compiled library straight from cabal's package databases, so
# no interpreted rebuild (cabal repl) is needed. -package-env - keeps a user
# package environment from changing what is visible. Each module's :browse is
# preceded by a ":! echo" marker, because :browse itself prints no header.
ghci root w input =
  cid = cabalField w "compiler-id";
  db = "{root}/dist-newstyle/packagedb/{cid}";
  store = "{cabalField w "compiler-store-path"}/package.db";
  ghc = cabalField w "compiler-path";
  dir = String.trim (ok ["dirname",ghc]);
  base = String.trim (ok ["basename",ghc]);
  ghciBin = "{dir}/{String.replace "ghc" "ghci" base}";
  pkg = "coscad-{cabalVersion root}-inplace";
  ProcessResult code out err = runInStdin root input [ghciBin,"-v0","-package-env","-","-package-db",db,"-package-db",store,"-package-id",pkg];
  if and (code == 0) (not (String.contains "error:" out)) then out else error "ghci exited {code}: {err}{out}".

marker = "@@MODULE ".
# Marked ghci output -> [(module, declaration lines)], in order.
groupLines lines =
  step = fn acc -> fn l ->
    (current, done) = acc;
    if String.startsWith marker l then
      name = String.trim (String.slice l (String.len marker) (String.len l));
      ([(name, [])], if current == [] then done else done + current)
    else case current of
        [] -> acc
      | (m, ls) :: _ -> ([(m, ls + [l])], done);
  (current, done) = List.fold step ([], []) lines;
  done + current.
groups text = groupLines (String.lines text).

# "type T :: *" is the kind signature ghci prints above T's definition.
# The text before the first occurrence of sep, or all of s when sep is absent.
beforeSep sep s = i = String.indexOf sep s; if i < 0 then s else String.slice s 0 i.

isKindSig l = and (String.startsWith "type " l) (not (String.contains " = " l)).
isTypeDecl l = or (String.startsWith "data " l) (String.startsWith "newtype " l).

declName l =
  ws = String.words l;
  if or (isTypeDecl l) (or (String.startsWith "pattern " l) (or (String.startsWith "class " l) (String.startsWith "type " l))) then
    case ws of _ :: n :: _ -> n | _ -> l
  else String.trim (beforeSep "::" l).

declEntries g = case g of (m, ls) ->
  kept = List.filter (fn l -> and (String.trim l != "") (not (isKindSig l))) ls;
  List.map (fn l -> entry (if isTypeDecl l then "hs-type" else "hs-decl") "{m}.{declName l}" (String.trim l)) kept.
dataTypes g = case g of (_, ls) -> List.concat (List.map (fn l -> if isTypeDecl l then [declName l] else []) ls).

instanceEntry l =
  if not (String.startsWith "instance " l) then [] else
    text = String.trim (beforeSep "-- Defined in" l);
    # Drop the overlap/safety annotation ("[safe]"), which is not part of the API.
    bare = String.join " " (List.filter (fn w -> not (and (String.startsWith "[" w) (String.endsWith "]" w))) (String.words text));
    [entry "hs-instance" bare bare].

haskellEntries root w =
  _ = ok (["cabal","build","-j2"] + withCompilerFlag w + ["lib:coscad"]);
  mods = exposedModules root w;
  set1 = ":set -dppr-cols=100000 -fprint-explicit-foralls\n";
  browse = ghci root w (set1 + String.join "" (List.map (fn m -> ":! echo {marker}{m}\n:browse {m}\n") mods));
  gs = groups browse;
  types = sorted (List.concat (List.map dataTypes gs));
  info = ghci root w (":set -dppr-cols=100000\n" + String.join "" (List.map (fn t -> ":info {t}\n") types));
  instances = List.concat (List.map instanceEntry (String.lines info));
  List.map (fn m -> entry "hs-module" m m) mods + List.concat (List.map declEntries gs) + instances.

# --- snapshot assembly -----------------------------------------------------

findBinary root w given =
  if given != "" then String.trim (ok ["realpath",given]) else
    String.trim (ok (["cabal","list-bin"] + withCompilerFlag w + ["exe:coscad"])).

apiSnapshot root w given =
  _ = ok (["cabal","build","-j2"] + withCompilerFlag w + ["lib:coscad","exe:coscad"]);
  coscad = findBinary root w given;
  (names, overview) = overviewEntries coscad;
  aHelp = runProc [coscad,"analyze","--help"];
  ProcessResult _ aOut _ = aHelp;
  analysisNames = List.concat (List.map (fn l -> case String.words l of a :: _ -> [a] | [] -> []) (between "Analyses:" (String.lines aOut)));
  cli = overview +
    List.concat (List.map (fn n -> helpEntries coscad n [n]) names) +
    List.concat (List.map (fn a -> helpEntries coscad "analyze {a}" ["analyze",a]) analysisNames) +
    capabilitiesEntries coscad + probeEntries root coscad;
  hs = haskellEntries root w;
  header = "# coscad API snapshot for {cabalVersion root}\n# Written by scripts/release-check.sol snapshot; do not edit by hand.\n";
  header + String.join "\n" (sorted (cli + hs)) + "\n".

envText key = case unwrap (Env.get key) of EnvText v -> v | EnvMissing -> "".
# On a tag push GitHub sets GITHUB_REF_TYPE=tag and GITHUB_REF_NAME to the tag.
envTag = if envText "GITHUB_REF_TYPE" == "tag" then envText "GITHUB_REF_NAME" else "".

# --- reading snapshots -----------------------------------------------------

# GHC prints a package qualifier ("JuicyPixels-3.3.9:Codec.Picture.Types.Image")
# in front of a name only when that module name is ambiguous among the
# packages it has loaded, which depends on what else was built into the
# package database (another package version, a profiling build). The
# qualifier says nothing about the API, so it is removed from both sides
# before comparing. Only the "<package>-<version>[...]:" prefix goes; the
# module and name stay, so a real change of type is still a difference.
stripQualifiers text =
  stdinOf text ["sed","-E","s/(^|[^A-Za-z0-9_.-])[A-Za-z][A-Za-z0-9_]*(-[A-Za-z0-9_.]+)*-[0-9][A-Za-z0-9_.]*(-[A-Za-z0-9_.]+)*:/\\1/g"].
parseSnapshot raw =
  text = stripQualifiers raw;
  List.concat (List.map (fn l ->
    if or (String.trim l == "") (String.startsWith "#" l) then [] else
      parts = String.split 9 l;
      case parts of kind :: key :: rest -> if rest == [] then error "bad snapshot line: {l}" else [(kind, key, String.join "\t" rest)]
        | _ -> error "bad snapshot line: {l}") (String.lines text)).
entryId e = case e of (kind, key, _) -> "{kind}\t{key}".
entryValue e = case e of (_, _, v) -> v.
entryKind e = case e of (kind, _, _) -> kind.
lookupEntry id entries = List.filter (fn e -> entryId e == id) entries.

# Experimental surfaces named by docs/2026-12-14-V2-RELEASE-CRITERIA.md section 1
# are not frozen: the bonded assembly FEA and the capabilities it adds. They
# are reported but never demand a version bump.
experimental e = case e of (kind, key, _) ->
  or (String.startsWith "Coscad.Stress.Bonded." key)
    (or (and (kind == "capabilities") (String.contains "bonded" key))
      (and (String.startsWith "cli-option" kind) (String.startsWith "stress --bonded" key))).

describe e = case e of (kind, key, value) ->
  if kind == "hs-instance" then value else if value == key then "{kind} {key}" else "{kind} {key}: {value}".

# Compare the baseline snapshot with the current API. Returns
# (breaking, additions, experimental changes), each a list of messages.
diffApi base cur =
  ids = sorted (List.map entryId (base + cur));
  # A changed usage line, signature or option spelling is a change of meaning,
  # which is breaking; a removed export is breaking; a new key is an addition.
  classify = fn id ->
    b = lookupEntry id base;
    c = lookupEntry id cur;
    case b of
      [] -> (case c of ce :: _ -> [("added", ce, "added {describe ce}")] | [] -> [])
    | be :: _ -> (case c of
        [] -> [("breaking", be, "removed {describe be}")]
      | ce :: _ -> if entryValue be == entryValue ce then [] else
          [("breaking", ce, "changed {describe be} -> {entryValue ce}")]);
  changes = List.concat (List.map classify ids);
  pick want = List.concat (List.map (fn ch -> case ch of (kind, e, msg) ->
    if and (kind == want) (not (experimental e)) then [msg] else []) changes);
  exp = List.concat (List.map (fn ch -> case ch of (_, e, msg) -> if experimental e then [msg] else []) changes);
  (pick "breaking", pick "added", exp).

# --- checks ----------------------------------------------------------------

snapshotFiles root =
  dir = "{root}/{snapshotDir}";
  if not (pathThere "-d" dir) then [] else
    List.filter (fn f -> and (String.startsWith "v" f) (String.endsWith ".txt" f)) (String.lines (ok ["ls",dir])).
snapshotVersion f = String.slice f 1 (String.len f - 4).

# The baseline is the newest recorded release snapshot whose version is not
# above the current version. While the version is still the last release's,
# that is the last release itself, so any API drift is caught.
baselineFor root cur =
  files = snapshotFiles root;
  eligible = List.filter (fn f -> cmpVersions (snapshotVersion f) cur <= 0) files;
  List.fold (fn acc -> fn f -> case acc of
      [] -> [f]
    | g :: _ -> if cmpVersions (snapshotVersion f) (snapshotVersion g) > 0 then [f] else acc) [] eligible.

fail lines = List.map (fn l -> "FAIL: {l}") lines.

extensionChecks root toolVersion =
  pkg = "{root}/vscode/package.json";
  ext = jsonField pkg "version";
  name = jsonField pkg "name";
  lock = unwrap (J.parse (readPath "{root}/vscode/package-lock.json"));
  lockTop = case J.get "version" lock of Ok (J.JStr v) -> v | _ -> "";
  lockRoot = case J.get "packages" lock of
      Ok ps -> (case J.get "" ps of Ok p -> (case J.get "version" p of Ok (J.JStr v) -> v | _ -> "") | _ -> "")
    | _ -> "";
  parts = String.split 46 ext;
  problems =
    (if List.len parts == 3 then [] else ["vscode/package.json version {ext} is not a three-part VS Code version"]) +
    (if component 0 ext == component 0 toolVersion then [] else
      ["extension version {ext} has major {component 0 ext}, but coscad {toolVersion} has major {component 0 toolVersion}"]) +
    (if lockTop == ext then [] else ["vscode/package-lock.json version {lockTop} differs from vscode/package.json {ext}"]) +
    (if lockRoot == ext then [] else ["vscode/package-lock.json packages[\"\"].version {lockRoot} differs from vscode/package.json {ext}"]);
  (name, ext, problems).

# On a release tag the release must carry the extension built at its own
# version. vsce names the file <name>-<version>.vsix, so the name is checked
# exactly; any other <name>-*.vsix in the assets is a stale build.
assetChecks assets name ext tag toolVersion =
  want = "{name}-{ext}.vsix";
  tagProblem = if or (tag == "") (tag == "v{toolVersion}") then [] else ["tag {tag} does not match coscad.cabal version {toolVersion} (expected v{toolVersion})"];
  if assets == "" then tagProblem else
    files = if pathThere "-d" assets then String.lines (ok ["ls",assets]) else [];
    vsix = List.filter (fn f -> and (String.startsWith "{name}-" f) (String.endsWith ".vsix" f)) files;
    tagProblem +
    (if List.has want vsix then [] else ["release assets in {assets} do not include {want} (found: {vsix})"]) +
    List.map (fn f -> "release assets in {assets} include {f}, which is not the extension's version {ext}") (List.filter (fn f -> f != want) vsix).

apiChecks root w given baselineOverride toolVersion =
  current = parseSnapshot (apiSnapshot root w given);
  chosen = if baselineOverride != "" then [baselineOverride] else
    case baselineFor root toolVersion of f :: _ -> ["{root}/{snapshotDir}/{f}"] | [] -> [];
  case chosen of
    [] -> (["no API snapshot in {snapshotDir}/ at or below {toolVersion}; record one with: release-check.sol snapshot"], [], [], "")
  | path :: _ ->
    if not (pathThere "-f" path) then (["baseline snapshot {path} not found"], [], [], path) else
      base = parseSnapshot (readPath path);
      baseVersion = case List.filter (fn l -> String.startsWith "# coscad API snapshot for " l) (String.lines (readPath path)) of
          l :: _ -> String.trim (String.slice l (String.len "# coscad API snapshot for ") (String.len l))
        | [] -> error "{path}: missing the '# coscad API snapshot for <version>' header";
      (breaking, added, exp) = diffApi base current;
      level = pvpLevel baseVersion toolVersion;
      order = cmpVersions toolVersion baseVersion;
      problems =
        (if order < 0 then ["coscad version {toolVersion} is below the baseline release {baseVersion}"] else []) +
        (if and (breaking != []) (level != "major") then
          ["breaking API changes since {baseVersion}, but {toolVersion} is a {level} change; a removal, rename or change needs a new PVP major version (the first two components)"] + List.map (fn m -> "  {m}") breaking else []) +
        (if and (added != []) (and (level != "major") (level != "minor")) then
          ["API additions since {baseVersion}, but {toolVersion} is a {level} change; an addition needs at least a minor version bump (the third component)"] + List.map (fn m -> "  {m}") added else []);
      notes =
        (if and (breaking != []) (level == "major") then List.map (fn m -> "breaking, covered by the major bump: {m}") breaking else []) +
        (if and (added != []) (or (level == "major") (level == "minor")) then List.map (fn m -> "addition, covered by the version bump: {m}") added else []) +
        List.map (fn m -> "experimental (not frozen), ignored: {m}") exp;
      (problems, notes, [], "{baseVersion} ({path})").

usage = "usage: release-check.sol check|snapshot|api [--coscad PATH] [--with-compiler GHC] [--assets DIR] [--tag TAG] [--baseline FILE] [--output FILE]".

>! opts = unwrap (C.parse [C.Option "coscad" "" C.One, C.Option "with-compiler" "" C.One, C.Option "assets" "" C.One,
    C.Option "tag" "" C.One, C.Option "baseline" "" C.One, C.Option "output" "" C.One] (args Unit));
  root = String.trim (ok ["git","rev-parse","--show-toplevel"]);
  w = C.valueOr "" "with-compiler" opts;
  given = C.valueOr "" "coscad" opts;
  command = case C.operands opts of c :: [] -> c | _ -> error usage;
  toolVersion = cabalVersion root;
  if command == "api" then print (apiSnapshot root w given) else
  if command == "snapshot" then
    out = C.valueOr "{root}/{snapshotDir}/v{toolVersion}.txt" "output" opts;
    _ = ok ["mkdir","-p",String.trim (ok ["dirname",out])];
    # Store the snapshot without package qualifiers, so the recorded file
    # reads the same whichever way GHC printed them.
    text = stripQualifiers (apiSnapshot root w given);
    _ = ok ["sh","-c","printf '%s' \"$1\" > \"$2\"","sh",text,out];
    print "wrote {out}"
  else if command == "check" then
    (_, ext, extProblems) = extensionChecks root toolVersion;
    (name, _, _) = extensionChecks root toolVersion;
    tag = case C.valueOr "" "tag" opts of "" -> envTag | t -> t;
    assets = C.valueOr "" "assets" opts;
    assetProblems = if and (tag == "") (assets == "") then [] else assetChecks assets name ext tag toolVersion;
    (apiProblems, notes, _, baseline) = apiChecks root w given (C.valueOr "" "baseline" opts) toolVersion;
    problems = extProblems + assetProblems + apiProblems;
    _ = print "release check: coscad {toolVersion}, extension {ext}, API baseline {baseline}" >>
        List.map (fn n -> print "  {n}") notes;
    if problems == [] then print "release check: passed" else
      _ = List.map (fn p -> print p) (fail problems);
      error "release check: failed"
  else error usage.
