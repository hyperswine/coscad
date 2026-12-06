# JSON text as the deleted Python helpers wrote it with json.dumps, so files they wrote come
# out byte for byte the same: ensure_ascii escapes (\n, \t, ... and \uXXXX, with surrogate pairs
# past U+FFFF), ", " and ": " between items without an indent, "," and ": " with one, and every
# nested item on its own line at `indent` spaces a level. Numbers keep std/jsondoc's text
# (a JReal is the shortest round trip already, as Python's repr is).
J = use "std/jsondoc".

hexDigits = "0123456789abcdef".
hex4 : Int -> String .
hex4 n = Str.join "" (List.map (fn s -> d = (n / s) % 16; Str.slice hexDigits d (d + 1)) [4096, 256, 16, 1]).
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
  b = Str.at s i;
  if left > 0 then
    next = cp * 64 + band b 63;
    if left == 1 then (i + 1, codePoint next :: out, 0, 0) else (start, out, left - 1, next)
  else if b < 32 or b == 34 or b == 92 then (i + 1, control b :: Str.slice s start i :: out, 0, 0)
  else if b < 128 then acc
  else if b >= 240 then (start, Str.slice s start i :: out, 3, band b 7)
  else if b >= 224 then (start, Str.slice s start i :: out, 2, band b 15)
  else (start, Str.slice s start i :: out, 1, band b 31).
quote : String -> String .
quote s =
  n = Str.len s;
  (start, out, left, cp) = List.fold (stepByte s) (0, [], 0, 0) (List.range 0 (n - 1));
  "\"" + Str.join "" (List.rev (Str.slice s start n :: out)) + "\"".

spaces : Int -> String .
spaces n = Str.join "" (List.map (fn i -> " ") (List.range 1 n)).
# indent < 0 is Python's indent=None.
dumpAt : unsafe Int -> Int -> J.Json -> String .
dumpAt indent level v = case v of
    J.JNull -> "null"
  | J.JBool b -> if b then "true" else "false"
  | J.JNum n -> str n
  | J.JReal t -> t
  | J.JStr s -> quote s
  | J.JArr xs -> (case xs of
        [] -> "[]"
      | _ -> wrap indent level "[" "]" (List.map (dumpAt indent (level + 1)) xs))
  | J.JObj kvs -> (case kvs of
        [] -> "\{}"
      | _ -> wrap indent level "\{" "}" (List.map (fn kv -> (k, x) = kv; quote k + ": " + dumpAt indent (level + 1) x) kvs)).
wrap : Int -> Int -> String -> String -> List String -> String .
wrap indent level open close items =
  if indent < 0 then open + Str.join ", " items + close
  else
    inner = "\n" + spaces (indent * (level + 1));
    open + inner + Str.join ("," + inner) items + "\n" + spaces (indent * level) + close.
# json.dumps(value) and json.dumps(value, indent=n).
compact : unsafe J.Json -> String .
compact v = dumpAt (0 - 1) 0 v.
indented : unsafe Int -> J.Json -> String .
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
