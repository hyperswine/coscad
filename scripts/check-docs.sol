# Check the CLI usage, manual, README, source module map and dated-docs index for drift,
# and that no tracked file names a home folder by its absolute path.
P = use "sol/lib/proc".
L = use "std/list".
O = use "std/order".
T = use "../models/lib/tools".
query argv = T.query argv.
matches spec =
  case Proc.query spec of
    Ok (ProcessResult 0 out _) -> String.lines out
  | Ok (ProcessResult 1 _ _) -> []
  | Ok (ProcessResult code _ err) -> error "grep exited {code}: {err}"
  | Err why -> error why.
findText pattern input = matches (P.withStdin input (P.spec ["grep","-Eo",pattern])).
hasLine pattern input = matches (P.withStdin input (P.spec ["grep","-El",pattern])) != [].
section source start end =
  i = String.indexOf start source;
  if i < 0 then "" else
    tail = String.slice source (i + String.len start) (String.len source);
    j = String.indexOf end tail;
    start + (if j < 0 then tail else String.slice tail 0 j).
names prefix pattern input =
  findText pattern input |> List.map (fn match -> String.slice match (String.len prefix) (String.len match)).
whenMissing message present = if present then [] else [message].
commandErrors cmds synopsis readme =
  noCommands = whenMissing "app/Main.hs: no commands found in the command table" (cmds != []);
  missing = List.concat (List.map (fn cmd ->
    whenMissing "man/coscad.1: SYNOPSIS does not list `{cmd}` (in --help)"
      (hasLine ("^\\.Cm " + cmd + "([^[:alnum:]_]|$)") synopsis) +
    whenMissing "README.md: never shows `coscad {cmd}` (in --help)"
      (hasLine ("coscad " + cmd + "([^[:alnum:]_]|$)") readme)) cmds);
  extra = names ".Cm " "^\\.Cm [a-z]+" synopsis |> List.filter (fn cmd -> not (List.has cmd cmds));
  noCommands + missing + List.map (fn cmd -> "man/coscad.1: SYNOPSIS lists `{cmd}`, which --help does not") extra.
# The analyses under `coscad analyze`: each needs a `.Cm analyze NAME` synopsis line and a README example.
analysisErrors analyses synopsis readme =
  whenMissing "app/Main.hs: no analyses found in the analyze table" (analyses != []) +
  List.concat (List.map (fn a ->
    whenMissing "man/coscad.1: SYNOPSIS does not list `analyze {a}` (in --help)"
      (hasLine ("^\\.Cm analyze " + a + "([^[:alnum:]_]|$)") synopsis) +
    whenMissing "README.md: never shows `coscad analyze {a}` (in --help)"
      (hasLine ("coscad analyze " + a + "([^[:alnum:]_]|$)") readme)) analyses).
exitCases = [("validate/plan design errors",["design error"]),("check overlaps",["overlap"]),
      ("next --strict printability warnings",["--strict","Fl -strict"]),("a part that does not fit the plate",["plate"]),
      ("constraint loops that do not close",["loop"]),("parts no fixed root reaches",["fixed root"]),
      ("an instance fixed twice",["fixed twice"])].
statusErrors label s =
  if s == "" then ["{label}: exit-status text not found"] else
    flat = s |> String.replace "\"" " " |> String.replace "," " " |> String.replace "\n" " " |> String.replace "\r" " " |> String.replace "\t" " " |> String.words |> String.join " ";
    codes = List.concat (List.map (fn code -> whenMissing "{label}: does not mention exit {code}" (String.contains code flat)) ["1","2"]);
    codes + List.concat (List.map (fn pair -> (cause,words) = pair;
      whenMissing "{label}: exit 2 case missing: {cause}" (List.any (fn w -> String.contains w flat) words)) exitCases).

stalePatterns = [("[Ee]xit(s| code| status)? 1 (iff|if|when) any (OVERLAP|overlap)","check exits 2 on an overlap, not 1"),
    ("\\.assemble` files always resolve in legacy mode",".assemble files accept the !simple/!glyph pragma")].
staleIn path = List.concat (List.map (fn pair -> (pattern,why) = pair;
  lines = matches (P.spec ["grep","-nEo",pattern,path]);
  List.map (fn line -> number = String.slice line 0 (String.find 58 line); "{path}:{number}: stale text ({why})") lines) stalePatterns).
# A tracked file must not name somebody's home folder: logs, run records and job files written with
# absolute paths put a machine's user name in a public repository (issue 58). Write the path from the
# repository root, or with ~. deploy/ is the serving machine's own configuration and has to name its
# folders. The pattern is built in two pieces so this file does not match itself.
homePattern = "/Us" + "ers/[A-Za-z0-9._-]+|/ho" + "me/[a-z][a-z0-9._-]*/".
homePathErrors u =
  matches (P.spec ["git","grep","-nIoE",homePattern,"--",".",":(exclude)deploy"])
    |> List.map (fn hit -> "{hit}: an absolute home path in a tracked file; write it from the repository root or with ~").
files argv = String.split 0 (query argv) |> List.filter (fn name -> name != "") |> L.sortWith O.string.
check u =
  mainHs = readPath "app/Main.hs";
  readme = readPath "README.md";
  man = readPath "man/coscad.1";
  # 2.0: commands are data (`Entry (Command "name" ...)`, and `analysis "name"` under
  # `analyze`), and --help is generated from that table, so the table is what is checked.
  cmds = (names "Entry (Command \"" "Entry \\(Command \"[a-z]+" mainHs + ["analyze"]) |> L.unique |> L.sortWith O.string;
  analyses = names "analysis \"" "analysis \"[a-z]+" mainHs |> L.unique |> L.sortWith O.string;
  synopsis = section man ".Sh SYNOPSIS" ".Sh ";
  usageErrors = commandErrors cmds synopsis readme + analysisErrors analyses synopsis readme;
  exits = statusErrors "coscad --help (app/Main.hs)" (section mainHs "Exit status:" "Diagnostics go") +
          statusErrors "man/coscad.1 EXIT STATUS" (section man ".Sh EXIT STATUS" "\n.Sh ") +
          statusErrors "README.md exit status" (section readme "exit 1\nmeans" "\n\n");
  docs = ["README.md"] + files ["find","docs","-maxdepth","1","-name","*.md","-print0"] + ["man/coscad.1"];
  stale = List.concat (List.map staleIn docs);
  moduleMap = section readme "## Module map" "\n## ";
  modules = files ["find","src/Coscad","src-internal/Coscad","-name","*.hs","-print0"];
  # Public modules may be listed under their parent (Parser/Core.hs), so they
  # match by the path below src/Coscad/; the CLI's private modules
  # (src-internal/) must be listed by full path, so the map shows which side
  # of the public API each one is on.
  listed = fn path -> if String.contains "src-internal/" path then String.contains path moduleMap
                      else String.contains (String.slice path 11 (String.len path)) moduleMap;
  absent = List.filter (fn path -> not (listed path)) modules;
  index = readPath "docs/README.md";
  dated = files ["find","docs","-maxdepth","1","-name","20[0-9][0-9]-[0-9][0-9]-[0-9][0-9]-*.md","-print0"];
  unindexed = List.filter (fn path -> not (String.contains "({String.slice path 5 (String.len path)})" index)) dated;
  errors = usageErrors + exits + stale + homePathErrors Unit + List.map (fn path -> "README.md: module map does not list {path}") absent +
           List.map (fn path -> "docs/README.md: index does not link {path}") unindexed;
  if errors == [] then print "docs agree: {List.len cmds} commands, exit status in 3 places, module map complete, {List.len dated} dated docs indexed, no home paths"
  else _ = unwrap (IO.stderr (unwrap (Utf8.encode (String.join "\n" (List.map (fn err -> "docs: {err}") errors) + "\n")))); Script.exit 1.
> check Unit.
