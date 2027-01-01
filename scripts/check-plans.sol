# Check that every assembly that can be planned has a build page in the manual.
#   sol scripts/check-plans.sol          every plannable assembly in the tree is one of the manual's
#                                        plans (scripts/build-manual.sol), or is listed below with the
#                                        reason it has no page of its own
#   sol scripts/check-plans.sol --live   the served manual was built from origin/main and has a page
#                                        with a saved plan for every one of the manual's plans
#                                        (MANUAL_URL overrides https://manual.cswine.cloud)
#
# "Plannable" is an .assemble with a `joint` or `fastener` line: `coscad plan` has steps to write
# for it. The manual stages each build under its own folder and page name, so an assembly counts
# as covered when the staged copy of a plan has the same bytes, whatever it was renamed to.
# The site is built whole or not at all (scripts/manual-update.sol on the machine that serves it):
# one plan that fails keeps every page at the previous commit, which --live reports.
P = use "sol/lib/proc".
T = use "../models/lib/tools".
B = use "sol/lib/base".
output argv = unwrap (P.output (Proc.query (P.spec argv))).
lines argv = String.lines (output argv) |> List.filter (fn l -> l != "").
contains part text = String.indexOf part text >= 0.

# Folders whose assemblies are never pages: (path fragment, why).
apart = [
  ("test/","test fixtures"),
  ("experiments/","experiments, not models"),
  ("vscode/","the editor extension's copies of the examples"),
  ("/snapshots/","poses shown under a build's steps, not builds"),
  ("/use/","poses shown under a build's steps, not builds")].

# Plannable assemblies with no page of their own: (path, why). An entry that stops being true
# (the file is gone, or it has become a plan) is an error, so this list cannot go stale.
exempt = [
  ("examples/assemble/tesseract/tesseract.assemble","an earlier tesseract; the page is models/tesseract-v3-threaded"),
  ("examples/assemble/tesseract/bolted/tesseract.assemble","an earlier tesseract; the page is models/tesseract-v3-threaded"),
  ("examples/assemble/tesseract/finished.assemble","an earlier tesseract; the page is models/tesseract-v3-threaded"),
  ("models/panel-braced-cube/back.assemble","the same cube with other panels; the page is back-side.assemble"),
  ("models/panel-braced-cube/bare.assemble","the same cube with no panels; the page is back-side.assemble"),
  ("models/server-1u/v2/box.assemble","the box as designed; its page is server-1u-v2-box.assemble beside it"),
  ("models/clutch-gearbox/shifter.assemble","a unit of clutch-gearbox, shown on its page"),
  ("models/one-wheel-suspension/wheel.assemble","a unit of one-wheel-suspension, shown on its page"),
  ("models/motor-trolley/gearbox-build.assemble","a unit of trolley-build, shown on its page"),
  ("models/motor-trolley/motor-plate.assemble","a unit of trolley-build's gearbox, shown on its page"),
  ("models/server-1u/v3/plan_tie_bot.assemble","a unit of server-1u-v3-shelf, shown on its page"),
  ("models/server-1u/v3/plan_tie_top.assemble","a unit of server-1u-v3-shelf, shown on its page")].

# Plannable assemblies whose staged copy is transformed by build-manual.sol, so its bytes differ
# from the repo file: (repo path, staged plan name). Stale entries are errors.
transformed = [].

# "HASH PATH" lines for the staged assemblies, paths as the manual's plans name them.
stagedPlans dir =
  lines ["sh","-c","cd \"$1\" && find . -name '*.assemble' | while read -r f; do printf '%s %s\\n' \"$(git hash-object \"$f\")\" \"$f\"; done","staged",dir]
  |> List.map (fn l -> at = String.indexOf " " l; path = String.slice l (at + 3) (String.len l);
       (String.slice l 0 at, String.slice path 0 (String.len path - 9))).

coverage u =
  sol = T.env "SOL" "sol";
  plans = lines [sol,"scripts/build-manual.sol","--plans"];
  tmpBase = T.env "TMPDIR" "/tmp";
  dir = String.trim (output ["mktemp","-d","{tmpBase}/coscad-plans.XXXXXX"]);
  staged = case Proc.streamNow (P.spec [sol,"scripts/build-manual.sol","--stage",dir]) of
      Ok 0 -> res = stagedPlans dir |> List.filter (fn hp -> (hash, path) = hp; List.has path plans);
        _ = T.command ["rm","-rf",dir]; res
    | Ok code -> _ = Proc.streamNow (P.spec ["rm","-rf",dir]); error "build-manual.sol --stage exited {code}"
    | Err why -> _ = Proc.streamNow (P.spec ["rm","-rf",dir]); error why;
  plannable = lines ["git","grep","-lE","^(joint|fastener) ","--","*.assemble"]
    |> List.filter (fn path -> not (List.any (fn a -> (part, why) = a; contains part path or String.startsWith part path) apart));
  exactCovered = fn path -> hash = String.trim (output ["git","hash-object",path]); List.any (fn hp -> (h, p) = hp; h == hash) staged;
  mappedPlan = fn path -> List.any (fn t -> (p, plan) = t; p == path and List.has plan plans) transformed;
  covered = fn path -> exactCovered path or mappedPlan path;
  excused = fn path -> List.any (fn e -> (p, why) = e; p == path) exempt;
  missing = plannable |> List.filter (fn path -> not (covered path) and not (excused path))
    |> List.map (fn path -> "{path}: can be planned, but is not one of the manual's plans (add it to `plans` in scripts/build-manual.sol, or to `exempt` in scripts/check-plans.sol with the reason)");
  stale = exempt |> List.filter (fn e -> (path, why) = e; not (List.has path plannable) or covered path)
    |> List.map (fn e -> (path, why) = e; "scripts/check-plans.sol: `exempt` lists {path}, which is {if List.has path plannable then "now one of the manual's plans" else "not a plannable assembly in the tree"}");
  staleTransformed = transformed |> List.filter (fn t -> (path, plan) = t; not (List.has path plannable) or exactCovered path or not (List.has plan plans))
    |> List.map (fn t -> (path, plan) = t; "scripts/check-plans.sol: `transformed` lists ({path}, {plan}), which is {if not (List.has path plannable) then "not a plannable assembly in the tree" else if exactCovered path then "now byte-identical to a staged plan" else "mapped to unknown plan {plan}"}");
  unstaged = plans |> List.filter (fn plan -> not (List.any (fn hp -> (h, p) = hp; p == plan) staged))
    |> List.map (fn plan -> "scripts/build-manual.sol: plan {plan} has no staged {plan}.assemble");
  problems = missing + stale + staleTransformed + unstaged;
  _ = List.map (fn p -> print "plans: {p}") problems;
  if problems == [] then _ = print "plans: {List.len plans} plans staged; every plannable assembly has a page or a stated reason"; 0 else 1.

status url = String.trim (output ["curl","-sL","-o","/dev/null","-w","%\{http_code\}","--max-time","20",url]).

live u =
  sol = T.env "SOL" "sol";
  site = T.env "MANUAL_URL" "https://manual.cswine.cloud";
  plans = lines [sol,"scripts/build-manual.sol","--plans"];
  headLine = String.trim (output ["git","ls-remote","origin","refs/heads/main"]);
  head = if String.len headLine >= 7 then String.slice headLine 0 7 else error "could not resolve origin/main via git ls-remote";
  version = output ["curl","-sL","--max-time","20","{site}/version.json"];
  behind = if contains head version then [] else ["{site}/version.json is not origin/main ({head}): {String.trim version}. The site is rebuilt whole, so either the rebuild is still running or one plan failed; see the update log on the machine that serves it"];
  absent = plans |> List.filter (fn plan -> name = B.baseName plan;
      status "{site}/builds/{name}/{name}_plan.json" != "200")
    |> List.map (fn plan -> "{site}: no saved plan for {plan}");
  problems = behind + absent;
  _ = List.map (fn p -> print "plans: {p}") problems;
  if problems == [] then _ = print "plans: {site} is at {head} with all {List.len plans} plans built"; 0 else 1.

>! case args Unit of
    [] -> Script.exit (coverage Unit)
  | ["--live"] -> Script.exit (live Unit)
  | _ -> error "usage: sol scripts/check-plans.sol [--live]".
