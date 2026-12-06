# Filament mass ledger (2026-12-04): how much is left on each printer's spools.
#
# models/printer-filament.json holds one entry for each feed (AMS slot or external spool) a job
# has used or the owner has weighed. When a printer acknowledges a job from models/print.sol,
# the slicer's gram estimate for each filament is taken off the spool it prints from, and the
# event is appended to models/printer-filament-log.jsonl. The printer dashboard at
# 3dprint.cswine.cloud shows the ledger: after every change it is copied to the host named by
# FILAMENT_LEDGER_REMOTE (user@host:/path) in ~/.config/bambu/dashboard.env.
#
#   {"schema": 1, "updated": TIME,
#    "printers": [{"id": "a1", "spools": [{"feed": "AMS 1 slot 1", "unit": 0, "slot": 0,
#       "external": false, "material": "PLA", "colour": "FFFFFFFF", "idx": "GFSNL04",
#       "remaining_g": 958 or null, "used_g": 42, "since": TIME,
#       "last_job": NAME, "last_g": 42, "updated": TIME}]}]}
#
# remaining_g is null until the owner gives the spool's mass (`print.sol setmass`); used_g counts
# from `since` either way. An estimate is an estimate: a cancelled job is still taken off in
# full, and purge and failed prints are not seen. Weigh the spool and `setmass` to correct it.
# A feed whose material, colour or filament id no longer matches its entry holds another spool:
# the old entry is logged and a new one starts with remaining_g unknown.
J = use "std/jsondoc".
P = use "sol/lib/proc".
Bambu = use "bambu".

ledgerPath root = "{root}/models/printer-filament.json".
logPath root = "{root}/models/printer-filament-log.jsonl".
round1 : F64 -> F64 .
round1 g = Bambu.rounded 10 g.
load root = if Bambu.pathExists (ledgerPath root) then unwrap (J.parse (Bambu.readText (ledgerPath root)))
  else J.JObj [("schema", J.JNum 1), ("updated", J.JStr ""), ("printers", J.JArr [])].
printersOf ledger = Bambu.items "printers" ledger.
spoolsOf id ledger = List.fold (fn acc q -> if Bambu.text "id" q == id then Bambu.items "spools" q else acc) [] (printersOf ledger).
withSpools id spools ledger =
  row = J.JObj [("id", J.JStr id), ("spools", J.JArr spools)];
  known = List.any (fn q -> Bambu.text "id" q == id) (printersOf ledger);
  rows = if known then List.map (fn q -> if Bambu.text "id" q == id then row else q) (printersOf ledger) else printersOf ledger + [row];
  J.set "printers" (J.JArr rows) ledger.

# feed: {unit, slot, external, material, colour, idx} as Bambu.feeds gives it.
label p f = if f.external then (if List.len p.physical > 1 then "External spool {f.unit}" else "External spool") else "AMS {f.unit + 1} slot {f.slot + 1}".
isFeed f e = Bambu.num "unit" e == f.unit and Bambu.num "slot" e == f.slot.
sameSpool f e = Str.upper (Bambu.text "material" e) == Str.upper f.material and Str.upper (Bambu.text "colour" e) == Str.upper f.colour and Bambu.text "idx" e == f.idx.
fresh p f when = J.JObj [("feed", J.JStr (label p f)), ("unit", J.JNum f.unit), ("slot", J.JNum f.slot), ("external", J.JBool f.external),
  ("material", J.JStr f.material), ("colour", J.JStr (Str.upper f.colour)), ("idx", J.JStr f.idx), ("remaining_g", J.JNull), ("used_g", J.JNum 0),
  ("since", J.JStr when), ("last_job", J.JStr ""), ("last_g", J.JNum 0), ("updated", J.JStr when)].
remaining e = case J.get "remaining_g" e |>? Bambu.realOf of Ok r -> [r] | Err _ -> [].
describe e = left = case remaining e of r :: _ -> "{Bambu.show r} g left, " | [] -> "mass not set, ";
  "{Bambu.text "feed" e}: {Bambu.text "material" e} {Bambu.text "colour" e} {Bambu.text "idx" e}: {left}used {Bambu.show (Bambu.real "used_g" e)} g since {Str.slice (Bambu.text "since" e) 0 10}".

event root fields = line = J.render (J.JObj fields) + Bambu.nl;
  ProcessResult code _ err = unwrap (Proc.query (P.withStdin line (P.spec ["sh", "-c", "cat >> \"$1\"", "filament-log", logPath root])));
  if code == 0 then Unit else error "cannot append to {logPath root}: {err}".
save root ledger when = Bambu.putNow (ledgerPath root) (J.pretty (J.set "updated" (J.JStr when) ledger) + Bambu.nl).

# The entry for feed f, and whether the spool on it changed since the entry was made.
entryFor p f spools when = case List.filter (isFeed f) spools of
    e :: _ -> (if sameSpool f e then (e, False) else (fresh p f when, True))
  | [] -> (fresh p f when, False).
take grams job when e =
  left = case remaining e of r :: _ -> Bambu.jreal (round1 (r - grams)) | [] -> J.JNull;
  J.set "updated" (J.JStr when) (J.set "last_g" (Bambu.jreal grams) (J.set "last_job" (J.JStr job)
    (J.set "used_g" (Bambu.jreal (round1 (Bambu.real "used_g" e + grams))) (J.set "remaining_g" left e)))).

# A job was started: take `grams` off each feed. uses: [(feed, grams)]. Returns what was recorded.
used root p job uses =
  when = Bambu.now Unit;
  ledger = load root;
  start = spoolsOf p.name ledger;
  (spools, notes) = List.fold (fn acc item ->
      (rows, said) = acc;
      (f, grams) = item;
      (e, swapped) = entryFor p f rows when;
      old = List.filter (isFeed f) rows;
      u = if swapped then event root [("date", J.JStr when), ("printer", J.JStr p.name), ("event", J.JStr "spool_changed"), ("was", old ! 0)] else Unit;
      e2 = take grams job when e;
      u2 = event root [("date", J.JStr when), ("printer", J.JStr p.name), ("event", J.JStr "job_sent"), ("job", J.JStr job),
        ("feed", J.JStr (label p f)), ("material", J.JStr f.material), ("colour", J.JStr (Str.upper f.colour)), ("idx", J.JStr f.idx),
        ("grams", Bambu.jreal grams), ("remaining_g", Bambu.get "remaining_g" e2), ("used_g", Bambu.get "used_g" e2)];
      (List.filter (fn x -> not (isFeed f x)) rows + [e2], said + [e2])) (start, []) uses;
  u3 = save root (withSpools p.name spools ledger) when;
  J.JArr notes.

# The owner weighed or loaded a spool: `grams` are on feed f now.
setMass root p f grams =
  when = Bambu.now Unit;
  ledger = load root;
  e = J.set "remaining_g" (Bambu.jreal (round1 grams)) (fresh p f when);
  spools = List.filter (fn x -> not (isFeed f x)) (spoolsOf p.name ledger) + [e];
  u = event root [("date", J.JStr when), ("printer", J.JStr p.name), ("event", J.JStr "mass_set"), ("feed", J.JStr (label p f)),
    ("material", J.JStr f.material), ("colour", J.JStr (Str.upper f.colour)), ("idx", J.JStr f.idx), ("remaining_g", Bambu.jreal (round1 grams))];
  u2 = save root (withSpools p.name spools ledger) when;
  e.

show root only = ledger = load root;
  rows = List.filter (fn q -> only == "" or Bambu.text "id" q == only) (printersOf ledger);
  lines = List.fold (fn acc q -> acc + List.map (fn e -> "{Bambu.text "id" q}  {describe e}") (Bambu.items "spools" q)) [] rows;
  if lines == [] then "no filament mass recorded yet" else Str.join Bambu.nl lines.

# Copy the ledger to the dashboard host. Never fails the caller: the print is already running.
push root =
  remote = Bambu.lookup "FILAMENT_LEDGER_REMOTE" (Bambu.dotenv "{Bambu.envValue "HOME"}/.config/bambu/dashboard.env");
  at = Str.find 58 remote;
  if not (Bambu.pathExists (ledgerPath root)) then "dashboard: nothing to copy yet"
  else if remote == "" then "dashboard: not updated (no FILAMENT_LEDGER_REMOTE in ~/.config/bambu/dashboard.env)"
  else if at < 1 then "dashboard: not updated (FILAMENT_LEDGER_REMOTE must be user@host:/path)"
  else
    host = Str.slice remote 0 at;
    path = Str.slice remote (at + 1) (Str.len remote);
    ProcessResult code _ err = Bambu.runCmd ["sh", "-c", "ssh -o BatchMode=yes -o ConnectTimeout=10 \"$1\" \"cat > '$2.tmp' && mv '$2.tmp' '$2'\" < \"$3\"", "filament-push", host, path, ledgerPath root];
    if code == 0 then "dashboard: ledger copied to {host}" else "dashboard: NOT updated (ssh {code}: {Str.trim err}); run `sol models/print.sol mass --push` later".
