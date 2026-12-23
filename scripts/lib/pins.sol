# What pipeline-lock.sol measures: dependency paths, file and tree digests, repository
# revisions, tool versions and the CI references. No credential files, environment dumps or
# printer operations; probes run with a 30 s bound.
D = use "sol/lib/digest".
J = use "std/jsondoc".
L = use "std/list".
M = use "std/sortedmap".
O = use "std/order".
P = use "sol/lib/proc".

refuse why = _ = unwrap (IO.stderrText ("pipeline lock: " + why + "\n")); _ = Script.exit 1; error why.
nul = String.fromCode 0.
# Plain process captures stop at 1 MiB; a tool tree's listing and digests can pass that.
# 16 MiB is the most the runtime captures; overflowing it refuses, it never truncates.
captureLimit = 16777216.
capture spec = case P.captureBytesNow captureLimit spec of
    Ok (code, out, err) -> (case (Utf8.decode out, Utf8.decode err) of
        (Ok o, Ok e) -> Ok (code, o, e)
      | _ -> Err "probe answered undecodable text")
  | Err why -> Err why.
# A bounded probe's stdout, or its stderr when stdout is empty, trimmed.
output argv = case capture (P.withTimeout 30000 (P.spec argv)) of
    Ok (0, out, err) -> String.trim (if out == "" then err else out)
  | Ok (code, out, err) -> refuse "version/source probe failed: {argv ! 0}"
  | Err why -> refuse "cannot run bounded version/source probe: {argv ! 0}".
succeeds argv = case Proc.query (P.withTimeout 30000 (P.spec argv)) of Ok (ProcessResult 0 out err) -> True | _ -> False.
isRegular path = succeeds ["test","-f",path].
isDirectory path = succeeds ["test","-d",path].
firstLine s = case String.lines s of first :: rest -> first | [] -> "".
dirName path = output ["dirname",path].
fieldText key obj = case J.get key obj of Ok (J.JStr t) -> t | _ -> refuse "missing {key}".
# NUL-separated output of one command fed NUL-separated paths.
nulList s = List.filter (fn x -> x != "") (String.split 0 s).
batch argv paths = case capture (P.withStdin (String.join nul paths) (P.spec (["xargs","-0"] + argv))) of
    Ok (0, out, err) -> String.lines out
  | Ok (code, out, err) -> refuse "dependency probe failed: {argv ! 0}"
  | Err why -> refuse "dependency probe failed: {argv ! 0}: {why}".

# One file's SHA-256, links followed, refused when the file changes while it is read.
sha path =
  _ = if isRegular path then Unit else refuse "missing dependency file: {path}";
  before = output ["stat","-L","-f","%z %m %i",path];
  digest = case D.sha256File (output ["realpath",path]) of Ok h -> h | Err why -> refuse "cannot read {path}";
  if output ["stat","-L","-f","%z %m %i",path] != before then refuse "file changed during inventory: {path}" else digest.
# SHA-256 of many files at once, in order.
hashes paths = if List.len paths == 0 then [] else
  rows = batch ["shasum","-a","256"] paths;
  if List.len rows != List.len paths then refuse "cannot hash dependency files" else List.map (fn row -> String.slice row 0 64) rows.

pieceBytes s = unwrap (Utf8.encode s).
record parts = Bytes.concat (List.map (fn p -> Bytes.concat [pieceBytes p, Bytes.putU8 0]) parts).
byComponents : (a : List String | measure a) -> List String -> O.Ordering .
byComponents a b = case a of
    [] -> (case b of [] -> O.Equal | y :: ys -> O.Less)
  | x :: xs -> (case b of [] -> O.Greater | y :: ys -> (case O.string x y of O.Equal -> byComponents xs ys | other -> other)).

# A sorted digest of relative names and contents, link targets included. Links that resolve
# outside the tree are refused, not left out. .git, .DS_Store and __pycache__ are skipped.
tree : String -> List (String, J.Json) .
tree path =
  base = (if isDirectory path then output ["realpath",path] else refuse "missing dependency directory: {path}");
  listing = case capture (P.spec ["find","-L",base,"-mindepth","1","(","-name",".git","-o","-name",".DS_Store","-o","-name","__pycache__",")","-prune","-o","-print0"]) of
      Ok (0, out, err) -> nulList out
    | Ok (code, out, err) -> refuse "cyclic or unreadable dependency tree: {path}"
    | Err why -> refuse "cannot list dependency tree {path}: {why}";
  own = batch ["stat","-f","%HT"] listing;
  followed = batch ["stat","-L","-f","%HT"] listing;
  rows = List.zip listing (List.zip own followed);
  links = List.filter (fn r -> (p, kinds) = r; (o, f) = kinds; o == "Symbolic Link") rows |> List.map (fn r -> (p, kinds) = r; p);
  targets = if List.len links == 0 then [] else batch ["readlink"] links;
  resolved = if List.len links == 0 then [] else batch ["realpath"] links;
  _ = List.map (fn pair -> (link, real) = pair; if real == base or String.startsWith (base + "/") real then Unit else refuse "external dependency symlink: {link}") (List.zip links resolved);
  _ = List.map (fn r -> (p, kinds) = r; (o, f) = kinds; if f == "Directory" or f == "Regular File" then Unit else refuse "unsupported dependency file: {p}") rows;
  files = List.filter (fn r -> (p, kinds) = r; (o, f) = kinds; f == "Regular File") rows |> List.map (fn r -> (p, kinds) = r; p);
  sums = M.fromList O.string (List.zip files (hashes files));
  linkOf = M.fromList O.string (List.zip links targets);
  cut = String.len base + 1;
  relative = fn p -> String.slice p cut (String.len p);
  keyed = List.map (fn r -> (p, kinds) = r; (String.split 47 (relative p), r)) rows;
  ordered = L.sortWith (fn a b -> (ca, ra) = a; (cb, rb) = b; byComponents ca cb) keyed |> List.map (fn kr -> (k, r) = kr; r);
  pieces = List.map (fn r -> (p, kinds) = r; (o, f) = kinds; rel = relative p;
    (if o == "Symbolic Link" then [record ["L", rel, M.getOr "" p linkOf]] else []) +
    (if f == "Regular File" then [record ["F", rel, M.getOr "" p sums]] else [])) ordered;
  [("sha256", J.JStr (Hex.encode (Sha256.bytes (Bytes.concat (List.fold (fn acc ps -> List.rev ps + acc) [] pieces |> List.rev))))),
   ("files", J.JNum (List.len files))].

git path argv = output (["git","-C",path] + argv).
repo path name =
  _ = if git path ["status","--porcelain","--untracked-files=normal"] != "" then refuse "{name} has uncommitted changes; commit or isolate them before pinning/checking" else Unit;
  [("repository", J.JStr name), ("revision", J.JStr (git path ["rev-parse","HEAD"])), ("layout", J.JNum 1), ("tree", J.JStr (git path ["rev-parse","HEAD^\{tree}"]))].
# The tools, not the user's evolving designs or generated plans.
toolSource name = List.any (fn prefix -> String.startsWith prefix name) ["src/","src-internal/","app/","scripts/","vscode/","test/",".github/"] or
  List.has name ["coscad.cabal","cabal.project","cabal.project.freeze","ci-actions.lock.json"].
source root =
  listed = case capture (P.spec ["git","-C",root,"ls-files","--cached","--others","--exclude-standard","-z"]) of
      Ok (0, out, err) -> nulList out | _ -> refuse "version/source probe failed: git";
  names = L.sortWith O.string (L.unique listed) |> List.filter toolSource;
  _ = List.map (fn n -> if String.contains "\n" n then refuse "unsupported source file name: {n}" else Unit) names;
  sums = hashes (List.map (fn n -> "{root}/{n}") names);
  [("sha256", J.JStr (Hex.encode (Sha256.bytes (Bytes.concat (List.map (fn pair -> (n, h) = pair; record [n, h]) (List.zip names sums)))))),
   ("files", J.JNum (List.len names))].

# ---------------------------------------------------------------- paths
envOr key fallback = case unwrap (Env.get key) of EnvMissing -> fallback | EnvText s -> if s == "" then fallback else s.
which name = case Proc.query (P.spec ["which",name]) of Ok (ProcessResult 0 out err) -> String.trim out | _ -> "/missing/" + name.
expand root home value = if String.startsWith "~/" value then home + String.slice value 1 (String.len value)
  else if value == "~" then home else if String.startsWith "/" value then value else "{root}/{value}".
# Every dependency's path. pipeline.paths.local.json may move known ones; nothing else may.
paths root =
  home = envOr "HOME" "/";
  parent = dirName root;
  defaults = [("fprisc","{parent}/fprisc"),("bambu_lan","{parent}/3d-models"),("fpr_compiler","{parent}/fprisc/fpr"),
    ("bosl2",envOr "COSCAD_BOSL2" "{home}/Documents/OpenSCAD/libraries/BOSL2"),
    ("ghc",which "ghc"),("cabal",which "cabal"),("clang",which "clang"),
    ("openscad",envOr "COSCAD_OPENSCAD" "/Applications/OpenSCAD.app/Contents/MacOS/openscad"),("openscad_bundle","/Applications/OpenSCAD.app"),
    ("bambustudio",envOr "BAMBU_STUDIO" "/Applications/BambuStudio.app/Contents/MacOS/BambuStudio"),("bambustudio_bundle","/Applications/BambuStudio.app"),
    ("bambu_profiles",envOr "BAMBU_PROFILES" "{home}/Library/Application Support/BambuStudio/system/BBL"),
    ("openssl","/opt/homebrew/opt/openssl@3"),("node",which "node"),("npm",which "npm"),
    ("python",which "python3"),("test_python","/tmp/printer-dashboard-venv/bin/python"),
    ("pandoc",which "pandoc"),("mandoc",which "mandoc"),("tailscale",which "tailscale"),
    ("native_host","{parent}/fprisc/build/printer-host"),
    ("printer_config","{parent}/fprisc/build/printer-native-runtime/printers.json"),
    ("printer_ca","{parent}/fprisc/build/printer-native-runtime/bbl-printer-ca.pem"),
    ("native_receipt","{parent}/fprisc/build/printer-native-runtime/native-deployment.json"),
    ("coscad_binary","{root}/bin/coscad")];
  local = "{root}/pipeline.paths.local.json";
  overrides = if isRegular local then (case J.parse (readPath local) |>? J.fields of Ok kv -> kv | Err why -> refuse "unknown local dependency path") else [];
  known = List.map (fn kv -> (k, v) = kv; k) defaults;
  _ = List.map (fn kv -> (k, v) = kv; if List.has k known then (case v of J.JStr t -> (if t == "" then refuse "invalid dependency path: {k}" else Unit) | _ -> refuse "invalid dependency path: {k}")
    else refuse "unknown local dependency path") overrides;
  chosen = List.map (fn kv -> (k, v) = kv; case List.filter (fn o -> (ok, ov) = o; ok == k) overrides of
      (ok, J.JStr t) :: rest -> (k, expand root home t) | _ -> (k, expand root home v)) defaults;
  lookup = fn k -> case List.filter (fn kv -> (n, v) = kv; n == k) chosen of (n, v) :: rest -> v | [] -> "";
  dirs = List.map (fn k -> dirName (case Proc.query (P.spec ["realpath",lookup k]) of Ok (ProcessResult 0 out err) -> String.trim out | _ -> lookup k)) ["ghc","clang","node","cabal"];
  path = String.join ":" (L.unique (dirs + [envOr "PATH" ""]));
  J.JObj (List.map (fn kv -> (k, v) = kv; (k, J.JStr v)) chosen + [("_tool_path", J.JStr path)]).

# ---------------------------------------------------------------- probes
packagesCode = "import importlib.metadata as m,hashlib,json\nresult=\{'versions':\{},'contents':\{}}\nfor name in ('paho-mqtt', 'cryptography', 'cffi', 'pycparser'):\n d=m.distribution(name); result['versions'][name]=d.version; h=hashlib.sha256()\n for item in sorted(d.files or [],key=str):\n  if str(item).endswith('.pyc'): continue\n  path=d.locate_file(item)\n  h.update(str(item).encode()+b'\\0'+hashlib.sha256(path.read_bytes()).digest())\n result['contents'][name]=h.hexdigest()\nprint(json.dumps(result))".
# Only the named site's public configuration on the web host: never key files, other virtual
# hosts, request bodies, access codes or environment files.
linodeCode = "import hashlib,json,subprocess\nfrom pathlib import Path\nfiles=['/etc/nginx/sites-available/3dprint.cswine.cloud','/etc/nginx/snippets/3dprint-access.conf','/etc/letsencrypt/renewal-hooks/deploy/30-3dprint-nginx']\nversions=subprocess.check_output(['dpkg-query','-W','-f=$\{Package}=$\{Version}\\n','nginx','openssl','certbot'],text=True)\nprint(json.dumps(\{'packages':versions.strip().splitlines(),'files':\{p:hashlib.sha256(Path(p).read_bytes()).hexdigest() for p in files}}))".
quoted s = "'" + String.replace "'" "'\"'\"'" s + "'".
jsonFields text = case J.parse text |>? J.fields of Ok kv -> kv | Err why -> refuse "probe answered invalid JSON".

# One probe row: [name, scope, kind, key, suffix, arguments].
measure : String -> J.Json -> J.Json -> (String, J.Json) .
measure root ps row =
  cells = unwrap (J.items row);
  text = fn i -> case cells ! i of J.JStr t -> t | _ -> "";
  arguments = case J.items (cells ! 5) of Ok xs -> List.map (fn x -> case x of J.JStr t -> t | _ -> "") xs | Err e -> [];
  (name, scope, kind, key, suffix) = (text 0, text 1, text 2, text 3, text 4);
  base = if key == "" then root else fieldText key ps;
  target = if suffix == "" then base else "{base}/{suffix}";
  value = if kind == "repository" then repo target (arguments ! 0)
    else if kind == "source" then source root
    else if kind == "binary" then [("sha256", J.JStr (sha target)), ("version", J.JStr (firstLine (output ([target] + arguments))))]
    else if kind == "optional-binary" then
      (if not (isRegular target) then [("available", J.JBool False)]
       else [("sha256", J.JStr (sha target))] + (if List.len arguments == 0 then [] else [("version", J.JStr (firstLine (output ([target] + arguments))))]))
    else if kind == "host" then
      system = output ["uname","-s"];
      [("system", J.JStr system), ("machine", J.JStr (output ["uname","-m"])),
       ("os_version", J.JStr (if system == "Darwin" then output ["sw_vers","-productVersion"] else output ["uname","-r"]))]
    else if kind == "tree" then tree target
    else if kind == "file" then [("sha256", J.JStr (sha target))]
    else if kind == "version" then [("version", J.JStr (output ([target] + arguments)))]
    else if kind == "plist" then [("version", J.JStr (output ["plutil","-extract",arguments ! 0,"raw","-o","-",target]))]
    else if kind == "npm-tree" then tree (dirName (dirName (output ["realpath",target])))
    else if kind == "packages" then jsonFields (output [target,"-c",packagesCode])
    else if kind == "deployment" then
      receipt = jsonFields (readPath target);
      List.filter (fn kv -> (k, v) = kv; List.has k ["binary_sha256","application_commit"]) receipt
    else if kind == "linode" then jsonFields (output ["ssh","-o","BatchMode=yes","-o","ConnectTimeout=10","root@localhost-0","python3 -c " + quoted linodeCode])
    else refuse "unknown probe kind: {kind}";
  (name, J.JObj ([("scope", J.JStr scope)] + value)).
inspect : String -> J.Json -> List J.Json -> J.Json .
inspect root ps probes = J.JObj (List.map (measure root ps) probes).

# ---------------------------------------------------------------- CI references
tokenAfter s = rest = String.trim s; case String.words rest of first :: more -> first | [] -> "".
# The text after each occurrence of needle.
after : String -> String -> List String .
after needle text = afterGo needle text (String.len text + 1) [].
afterGo : String -> String -> (rem : Int | measure rem) -> List String -> List String .
afterGo needle text rem acc | rem <= 0 = List.rev acc.
afterGo needle text rem acc = i = String.indexOf needle text;
  if i < 0 then List.rev acc else
  rest = String.slice text (i + String.len needle) (String.len text);
  afterGo needle rest (rem - 1) (rest :: acc).
unquote t = if String.startsWith "\"" t or String.startsWith "'" t then String.slice t 1 (String.len t) else t.
beforeQuote t = case String.split 34 t of first :: more -> (case String.split 39 first of a :: b -> a | [] -> "") | [] -> "".
# [workflow, kind, name, value]: pinned actions, the BOSL2 fetch and tool versions.
ciRefs : String -> List (List String) .
ciRefs root =
  dir = "{root}/.github/workflows";
  names = L.sortWith O.string (List.filter (fn n -> String.endsWith ".yml" n) (ls dir));
  List.fold (fn acc n ->
    text = readPath "{dir}/{n}";
    actions = List.filter (fn r -> List.len r == 4) (List.map (fn rest -> token = tokenAfter rest;
      case String.split 64 token of name :: more -> (if name == "" or List.len more == 0 then [] else [n, "action", name, String.join "@" more]) | [] -> []) (after "uses:" text));
    fetches = List.map (fn rest -> [n, "bosl2", "bosl2", tokenAfter (" " + rest)]) (after "fetch --depth 1 origin " text);
    tools = List.fold (fn got pair -> (tool, option) = pair;
      got + List.map (fn rest -> [n, "tool", tool, beforeQuote (unquote (tokenAfter rest))]) (after (option + ":") text)) [] [("ghc","ghc-version"),("cabal","cabal-version"),("node","node-version")];
    acc + actions + fetches + tools) [] names.
