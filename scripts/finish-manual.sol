# Shared navigation, link rewriting and render verification for the CoScad manual.
P = use "sol/lib/proc".
B = use "sol/lib/base".
J = use "std/jsondoc".
pages = [("index","Overview"),("langextension","Language"),("topological","Topological"),
         ("manufacturing","Manufacturing"),("plan","Build plans"),("lessons","Lessons"),("syntax","Syntax modes"),
         ("examples","Examples"),("tesseract","Tesseract"),("changelog","Changelog"),("man","man coscad"),("orbit-tower","Orbit Tower notes")].
navigation prefix =
  links = List.map (fn p -> (name,title) = p; "<a href=\"{prefix}{name}.html\">{title}</a>") pages;
  "<nav class=\"top\" aria-label=\"Main navigation\"><div class=\"nav-inner\"><a class=\"brand\" href=\"{prefix}index.html\">CoScad</a>" +
  "<a href=\"{prefix}builds/index.html\">Builds</a><details class=\"nav-menu\"><summary>Manual</summary><div class=\"nav-links\">" +
  String.join "" links + "</div></details></div></nav>".
observer = "<script>(()=>\{const nav=document.querySelector('nav.top');const update=()=>document.documentElement.style.setProperty('--nav-height',nav.offsetHeight+'px');update();if(window.ResizeObserver)new ResizeObserver(update).observe(nav);\})();</script>".
xml s = s |> String.replace "&" "&amp;" |> String.replace "<" "&lt;" |> String.replace ">" "&gt;" |> String.replace "\"" "&quot;" |> String.replace "'" "&#x27;".
suffixFrom s i = String.slice s i (String.len s).
relativePath path =
  absolute = String.startsWith "/" path;
  add parts part = if List.has part ["","."] then parts else if part != ".." then part :: parts else
    case parts of [] -> (if absolute then [] else [".."]) | ".." :: others -> ".." :: parts | x :: others -> others;
  components = List.fold add [] (String.split 47 path) |> List.rev;
  prefix = if String.startsWith "//" path and not (String.startsWith "///" path) then "//" else if absolute then "/" else "";
  if and (components == []) (prefix == "") then "." else prefix + String.join "/" components.
sourceLink filename href =
  if List.any (fn prefix -> String.startsWith prefix href) ["https:","http:","#","mailto:"] then href else
    i = String.indexOf "#" href;
    target = if i < 0 then href else String.slice href 0 i;
    fragment = if i < 0 then "" else suffixFrom href i;
    leaf = B.baseName target;
    doc = String.lower (String.slice leaf 0 (Numeric.max 0 (String.len leaf - 3)));
    known = List.map (fn p -> (name,title) = p; name) pages;
    if and (String.endsWith ".md" target) (List.has doc ("readme" :: known)) then
      (if doc == "readme" then "index" else doc) + ".html" + fragment
    else if or (List.any (fn ext -> String.endsWith ext target) [".md",".coscad",".assemble",".json",".py",".hs"])
               (List.any (fn p -> String.startsWith p target) ["docs/","../","examples/","models/","experiments/"]) then
      context = if or (String.startsWith "/" target) (List.has filename ["index.html","changelog.html","man.html"]) then "" else "docs/";
      "https://github.com/hyperswine/coscad/blob/main/" + xml (relativePath (context + target)) + fragment
    else href.
# Replace quoted href values in document order without interpreting other HTML.
rewriteLinks : String -> String -> String.
rewriteLinks filename s0 =
  marker = "href=\"";
  (_, out) = Sys.loop (s0, []) (fn st ->
    (s, acc) = st;
    i = String.indexOf marker s;
    if i < 0 then (False, ("", s :: acc)) else
      tail = suffixFrom s (i + String.len marker);
      j = String.indexOf "\"" tail;
      if j < 0 then (False, ("", s :: acc)) else
        chunk = String.slice s 0 i + marker + sourceLink filename (String.slice tail 0 j) + "\"";
        (True, (suffixFrom tail (j + 1), chunk :: acc)));
  String.join "" (List.rev out).
wordCode c = or (and (c >= 48) (c <= 57)) (or (and (c >= 65) (c <= 90)) (or (and (c >= 97) (c <= 122)) (c == 95))).
navTag tag = if String.startsWith "<nav class=top" tag then not (wordCode (String.at tag 14))
             else String.startsWith "<nav class=\"top\"" tag.
manualCss : String -> Bool.
manualCss value0 =
  res = Sys.loop value0 (fn v -> if String.startsWith "../" v then (True, suffixFrom v 3) else (False, v));
  res == "manual.css".
cssTag : String -> Bool.
cssTag tag =
  suffix = suffixFrom tag 5;
  i = String.indexOf "href=\"" suffix;
  if or (wordCode (String.at tag 5)) (i < 0) then False else value = suffixFrom suffix (i + 6);
    end = String.indexOf "\"" value; and (end >= 0) (manualCss (String.slice value 0 end)).
# Only replace the navigation and style tags owned by the manual generators.
stripTags : String -> String -> (String -> Bool) -> String -> String.
stripTags prefix keepEnd matches s0 =
  (_, out) = Sys.loop (s0, []) (fn st ->
    (s, acc) = st;
    i = String.indexOf prefix s;
    if i < 0 then (False, ("", s :: acc)) else
      tail = suffixFrom s i; j = String.indexOf ">" tail;
      if j < 0 then (False, ("", s :: acc)) else
        tag = String.slice tail 0 (j + 1); after = suffixFrom tail (j + 1);
        k = if keepEnd == "" then 0 else String.indexOf keepEnd after;
        skipped = and (matches tag) (k >= 0);
        head = String.slice s 0 i + (if skipped then "" else tag);
        remaining = if skipped then suffixFrom after (k + String.len keepEnd) else after;
        (True, (remaining, head :: acc)));
  String.join "" (List.rev out).
finishPage : String -> String -> String.
finishPage relative source =
  parts = String.split 47 relative;
  prefix = String.join "" (List.map (fn x -> "../") (List.drop 1 parts));
  build = String.startsWith "builds/" relative;
  css = "<link rel=\"stylesheet\" href=\"{prefix}manual.css\">";
  cleaned = source |> stripTags "<nav class=" "</nav>" navTag |> stripTags "<link" "" cssTag |> String.replace "</head>" (css + "</head>");
  page = if build then cleaned else rewriteLinks (B.baseName relative) cleaned;
  start = String.indexOf "<body" page;
  tail = if start < 0 then "" else suffixFrom page start;
  end = String.indexOf ">" tail;
  content = if end < 0 then page else
    offset = start + end + 1;
    body = suffixFrom page offset;
    close = String.indexOf "</body>" body;
    wrap = not build and close >= 0 and not (String.contains "<main class=\"manual-content\">" page);
    inside = if wrap then "<main class=\"manual-content\">" + String.slice body 0 close + "</main>" + suffixFrom body close else body;
    String.slice page 0 offset + navigation prefix + inside;
  if String.contains "new ResizeObserver" content then content else String.replace "</body>" (observer + "</body>") content.
findFiles argv = unwrap (P.output (Proc.query (P.spec (["find"] + argv)))) |> String.split 0 |> List.filter (fn path -> path != "").
verifyPlan path =
  plan = unwrap (J.parse (readPath path));
  steps = unwrap (J.get "steps" plan |>? J.items);
  stem = String.slice path 0 (String.len path - String.len "_plan.json");
  _ = List.map (fn n -> image = "{stem}_step{n}.png";
    if and (P.succeeded (Proc.query (P.spec ["test","-f",image]))) (P.succeeded (Proc.query (P.spec ["test","-s",image])))
    then Unit else error "Missing instruction image: {image}") (List.range 1 (List.len steps));
  Unit.
finish : String -> Unit.
finish directory =
  root = String.trim (unwrap (P.output (Proc.query (P.spec ["realpath",directory]))));
  builds = "{root}/builds";
  plans = if isDir builds then findFiles [builds,"-mindepth","2","-maxdepth","2","-name","*_plan.json","-print0"] else [];
  _ = List.map verifyPlan plans;
  html = findFiles [root,"-name","*.html","-print0"];
  _ = List.map (fn path -> relative = suffixFrom path (String.len root + 1);
    writePath path (finishPage relative (readPath path |> String.replace "\r\n" "\n" |> String.replace "\r" "\n"))) html;
  Unit.
> case args Unit of [dir] -> finish dir | _ -> error "usage: finish-manual.sol SITE-DIR".
