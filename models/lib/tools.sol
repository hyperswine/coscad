# Small helpers that many model and script tools used to copy: JSON numbers and
# fields, child processes, environment variables. Each is a one-liner, kept here
# so a fix lands everywhere at once. Files that had a copy keep the short name as
# a one-line alias (`field name obj = T.field name obj.`).
#
#   T = use "../lib/tools".        (relative to the importing script)
J = use "std/jsondoc".
P = use "sol/lib/proc".

# A JSON number as F64: integers convert exactly, reals parse from their text.
realOf : J.Json -> Result F64 String .
realOf j = case j of J.JNum n -> Ok (F64.ofInt n) | J.JReal t -> Try.parseF64 t | _ -> Err "json: not a number".
# The same, failing the script on anything that is not a number.
real : J.Json -> F64 .
real j = case j of J.JNum n -> F64.ofInt n | J.JReal t -> unwrap (Try.parseF64 t) | _ -> error "expected a number".
# A member of a JSON object, failing the script when it is missing.
field : String -> J.Json -> J.Json .
field name obj = unwrap (J.get name obj).

# A command's standard output, untrimmed; the script fails unless it exits 0.
query argv = unwrap (P.output (Proc.query (P.spec argv))).
# Run a command with its output on the terminal; the script fails unless it exits 0.
command argv = case Proc.streamNow (P.spec argv) of
    Ok 0 -> Unit | Ok code -> error "{argv} exited {code}" | Err why -> error why.
# An environment variable, or the fallback when it is unset or empty.
env key fallback = case unwrap (Env.get key) of EnvMissing -> fallback | EnvText s -> if s == "" then fallback else s.
