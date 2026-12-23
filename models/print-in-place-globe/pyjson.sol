# JSON text as the deleted Python helpers wrote it with json.dumps, so files they wrote come
# out byte for byte the same: ensure_ascii escapes (\n, \t, ... and \uXXXX, with surrogate pairs
# past U+FFFF), ", " and ": " between items without an indent, "," and ": " with one, and every
# nested item on its own line at `indent` spaces a level. Numbers keep std/jsondoc's text
# (a JReal is the shortest round trip already, as Python's repr is).
J = use "std/jsondoc".

hexDigits = "0123456789abcdef".
hex4 : Int -> String .
hex4 n = String.join "" (List.map (fn s -> d = (n / s) % 16; String.slice hexDigits d (d + 1)) [4096, 256, 16, 1]).
codePoint : Int -> String .
codePoint cp = if cp < 65536 then "\\u" + hex4 cp else
  v = cp - 65536;
  "\\u" + hex4 (55296 + v / 1024) + "\\u" + hex4 (56320 + v % 1024).
control : Int -> String .
control b = if b == 10 then "\\n" else if b == 13 then "\\r" else if b == 9 then "\\t"
  else if b == 8 then "\\b" else if b == 12 then "\\f" else if b == 34 then "\\\"" else if b == 92 then "\\\\"
  else "\\u" + hex4 b.
# One byte of the string: (start of the plain run, pieces, continuation bytes left, code point).
stepByte : String -> (Int, List String, Int, Int) -> Int -> (Int, List String, Int, Int) .
stepByte s acc i =
  (start, out, left, cp) = acc;
  b = String.at s i;
  if left > 0 then
    next = cp * 64 + band b 63;
    if left == 1 then (i + 1, codePoint next :: out, 0, 0) else (start, out, left - 1, next)
  else if b < 32 or b == 34 or b == 92 then (i + 1, control b :: String.slice s start i :: out, 0, 0)
  else if b < 128 then acc
  else if b >= 240 then (start, String.slice s start i :: out, 3, band b 7)
  else if b >= 224 then (start, String.slice s start i :: out, 2, band b 15)
  else (start, String.slice s start i :: out, 1, band b 31).
quote : String -> String .
quote s =
  n = String.len s;
  (start, out, left, cp) = List.fold (stepByte s) (0, [], 0, 0) (List.range 0 (n - 1));
  "\"" + String.join "" (List.rev (String.slice s start n :: out)) + "\"".

spaces : Int -> String .
spaces n = String.join "" (List.map (fn i -> " ") (List.range 1 n)).
Tok = Type (Val level v | Raw s).
joinVals : String -> Int -> (xs : List J.Json | measure xs) -> List Tok -> List Tok .
joinVals sep level xs tail = case xs of
    [] -> tail
  | [x] -> Val level x :: tail
  | x :: rest -> Val level x :: Raw sep :: joinVals sep level rest tail.
joinKvs : String -> Int -> (kvs : List (String, J.Json) | measure kvs) -> List Tok -> List Tok .
joinKvs sep level kvs tail = case kvs of
    [] -> tail
  | [(k, x)] -> Raw (quote k + ": ") :: Val level x :: tail
  | (k, x) :: rest -> Raw (quote k + ": ") :: Val level x :: Raw sep :: joinKvs sep level rest tail.
# indent < 0 is Python's indent=None.
dumpAt : Int -> Int -> J.Json -> String .
dumpAt indent level0 v0 =
  (_, out) = Sys.loop ([Val level0 v0], []) (fn st ->
    (work, acc) = st;
    case work of
        [] -> (False, ([], acc))
      | Raw s :: rest -> (True, (rest, s :: acc))
      | Val level (J.JNull) :: rest -> (True, (rest, "null" :: acc))
      | Val level (J.JBool b) :: rest -> (True, (rest, (if b then "true" else "false") :: acc))
      | Val level (J.JNum n) :: rest -> (True, (rest, str n :: acc))
      | Val level (J.JReal t) :: rest -> (True, (rest, t :: acc))
      | Val level (J.JStr s) :: rest -> (True, (rest, quote s :: acc))
      | Val level (J.JArr []) :: rest -> (True, (rest, "[]" :: acc))
      | Val level (J.JArr xs) :: rest ->
          if indent < 0 then (True, (Raw "[" :: joinVals ", " (level + 1) xs (Raw "]" :: rest), acc))
          else
            inner = "\n" + spaces (indent * (level + 1));
            (True, (Raw ("[" + inner) :: joinVals ("," + inner) (level + 1) xs (Raw ("\n" + spaces (indent * level) + "]") :: rest), acc))
      | Val level (J.JObj []) :: rest -> (True, (rest, "\{}" :: acc))
      | Val level (J.JObj kvs) :: rest ->
          if indent < 0 then (True, (Raw "\{" :: joinKvs ", " (level + 1) kvs (Raw "}" :: rest), acc))
          else
            inner = "\n" + spaces (indent * (level + 1));
            (True, (Raw ("\{" + inner) :: joinKvs ("," + inner) (level + 1) kvs (Raw ("\n" + spaces (indent * level) + "}") :: rest), acc)));
  String.join "" (List.rev out).
# json.dumps(value) and json.dumps(value, indent=n).
compact : J.Json -> String .
compact v = dumpAt (0 - 1) 0 v.
indented : Int -> J.Json -> String .
indented n v = dumpAt n 0 v.

# Dict-style access for the flat preset objects.
fields : J.Json -> List (String, J.Json) .
fields v = case v of J.JObj kvs -> kvs | _ -> error "expected a JSON object".
lookup : String -> J.Json -> Option J.Json .
lookup key v = case List.filter (fn kv -> (k, x) = kv; k == key) (fields v) of
    (k, x) :: rest -> Some x
  | [] -> None.
# Python's dict.update: a key already present keeps its place, a new key goes last.
update : J.Json -> List (String, J.Json) -> J.Json .
update v kvs = List.fold (fn doc kv -> (k, x) = kv; J.set k x doc) v kvs.
str1 : String -> J.Json .
str1 s = J.JArr [J.JStr s].
