# Poll origin/main; when it moved (or with --force), rebuild the compiler and the
# manual site. Run from the checkout by the launchd job on the machine that serves
# manual.cswine.cloud (deploy/cloud.cswine.manual-update.plist):
#   sol scripts/manual-update.sol [--force]
# WWW and BIN override ~/srv/manual-www and ~/srv/bin. One update runs at a time: the
# job holds .update-lock in the checkout and does the work in a child process, so the
# lock is released even when the update fails.
Git = use "sol/lib/git".
P = use "sol/lib/proc".
T = use "../models/lib/tools".
output argv = String.trim (unwrap (P.output (Proc.query (P.spec argv)))).
command argv = T.command argv.
tailLog lines argv =
  combined = P.spec (["sh","-c","exec \"$@\" 2>&1","manual-update"] + argv);
  pipe = PipelineSpec [combined,P.spec ["tail","-n",lines]] (PipeBytes (Bytes.empty Unit)) PipeOutputInherit PipeOutputInherit 0 PipeFail;
  case Proc.pipeline pipe of
    Ok (PipelineResult 0 _ _ _) -> Unit
  | Ok (PipelineResult code _ _ _) -> error "{argv} exited {code}"
  | Err why -> error (str why).
stamp u = output ["date","-u","+%FT%TZ"].
envOr name fallback = case unwrap (Env.get name) of EnvText v -> (if v == "" then fallback else v) | EnvMissing -> fallback.
sol u = envOr "SOL" "sol".

update www bin flag =
  _ = command ["git","fetch","-q","origin","main"];
  previous = String.trim (unwrap (Git.head (Git.repo ".")));
  incoming = output ["git","rev-parse","origin/main"];
  current = previous == incoming and flag != "--force" and P.succeeded (Proc.query (P.spec ["test","-f","{www}/index.html"]));
  if current then Unit else
    _ = print "{stamp Unit} updating {String.slice previous 0 7} -> {String.slice incoming 0 7}" >>
        command ["git","reset","-q","--hard","origin/main"] >>
        command ["mkdir","-p",bin] >>
        tailLog "1" ["cabal","update"] >>
        tailLog "3" ["cabal","install","exe:coscad","--install-method=copy","--overwrite-policy=always","--installdir={bin}"] >>
        command ["coscad","doctor"];
    # The compiler was installed from this checkout, so saved plans go by its source.
    command ["env","MANUAL_COMPILER=checkout",sol Unit,"scripts/build-manual.sol",www] >>
    print "{stamp Unit} done".

poll flag =
  home = envOr "HOME" ".";
  www = envOr "WWW" "{home}/srv/manual-www";
  bin = envOr "BIN" "{home}/srv/bin";
  if P.succeeded (Proc.query (P.spec ["mkdir",".update-lock"])) then
    result = Proc.streamNow (P.spec [sol Unit,"scripts/manual-update.sol","--worker",www,bin,flag]);
    _ = command ["rmdir",".update-lock"];
    case result of Ok 0 -> Unit | Ok code -> error "update exited {code}" | Err why -> error why
  else print "{stamp Unit} another update is running".

>! case args Unit of
    ["--worker",www,bin,flag] -> update www bin flag
  | [] -> poll ""
  | ["--force"] -> poll "--force"
  | _ -> error "usage: sol scripts/manual-update.sol [--force]".
