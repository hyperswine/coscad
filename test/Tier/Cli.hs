-- | CLI tier, and the export-list guard.
module Tier.Cli
  ( exportListTier
  , cliTier
  )
where

import Control.Monad (forM, forM_)
import Coscad.Json (JValue (..), asArray, asNumber, asString, decode, lookupKey)
import qualified Coscad.Json
import Coscad.Mesh (meshBounds, parseStlAscii)
import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust, fromMaybe)
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import System.Environment (getEnvironment)
import Harness
import Tier.Manufacturing
import Tier.Assembly

-- | Every library module states its interface: no `module X (module X)`
-- self-export, which would defeat -Wmissing-export-lists.
exportListTier :: T -> IO ()
exportListTier t = do
  section "export lists"
  let walk d = do
        es <- listDirectory d
        fmap concat $ forM es $ \e -> do
          let p = d </> e
          isDir <- doesDirectoryExist p
          if isDir then walk p else return [p | takeExtension p == ".hs"]
  -- src-internal/ holds the CLI's private sublibrary; the same rules apply.
  files <- (++) <$> walk "src/Coscad" <*> walk "src-internal/Coscad"
  selfExports <- fmap concat $ forM files $ \f -> do
    src <- readFile f
    return [f | l <- lines src, "module " `isPrefixOf` l, let ws = words l, length ws > 2, "(module" `elem` ws, (ws !! 1) `elem` map (filter (`notElem` ",)")) (drop 2 ws)]
  assertT t "every module under src/Coscad and src-internal/Coscad has an explicit export list" (null selfExports) (show selfExports)
  -- library code never exits or prints diagnostics: commands return a
  -- Failure and take an Emit for warnings; only app/Main.hs prints and exits
  offenders <- fmap concat $ forM files $ \f -> do
    src <- readFile f
    let exits = ["exitWith", "exitFailure", "exitSuccess"]
        prints = if takeFileName f == "Report.hs" then [] else ["hPutStrLn stderr", "hPutStr stderr"]
    return [f ++ ": " ++ l | l <- lines src, any (`isInfixOf` l) (exits ++ prints)]
  assertT t "no library module exits, and only Coscad.Report writes to stderr" (null offenders) (unlines offenders)
  assertT t "coscad plan is split into Model, Search and Render"
    (all (`elem` files) ["src/Coscad/Plan/Model.hs", "src/Coscad/Plan/Search.hs", "src/Coscad/Plan/Render.hs"]) (show files)

cliTier :: T -> IO ()
cliTier t = do
  section "cli"
  exe <- findExecutable "coscad"
  case exe of
    Nothing -> failT t "coscad executable on PATH" "cabal puts it there via build-tool-depends; run the suite with `cabal test`"
    Just bin -> do
      dir <- tempDir "cli"
      let run args = readProcessWithExitCode bin args ""
          firstLine = takeWhile (/= '\n')
      let model = dir </> "plates.coscad"
          plate = dir </> "spare.stl"
      writeFile model "size = 2\nspare = cube size |> move 8 0 0\nflat = ⭘ 2\nmain = cube 4\n"
      (pc, _, pe) <- run ["stl", model, "--plate", "spare"]
      assertT t "named plate renders at its declared pose" (pc == ExitSuccess) pe
      plateExists <- doesFileExist plate
      if plateExists then do
        mesh <- readFile plate
        assertT t "named plate bounds" (fmap meshBounds (parseStlAscii mesh) == Right ((7,-1,-1),(9,1,1))) ""
        else failT t "named plate default filename" plate
      forM_ ["missing", "size", "flat"] $ \name -> do
        (code, _, err) <- run ["stl", model, "--plate", name, "-o", dir </> "refused.stl"]
        exists <- doesFileExist (dir </> "refused.stl")
        assertT t ("invalid plate " ++ name) (code == ExitFailure 1 && name `isInfixOf` err && not exists) err
      (c0, o0, _) <- run ["--version"]
      assertT t "--version exits 0 and names the version" (c0 == ExitSuccess && "coscad " `isPrefixOf` o0) (show (c0, o0))
      (c1, _, e1) <- run []
      assertT t "no arguments is a usage error (exit 1)" (c1 == ExitFailure 1 && not (null e1)) (show (c1, e1))
      (c2, o2, e2) <- run ["export", "--openscad", dir </> "missing.coscad"]
      assertT t "missing file: exit 1, Error: on stderr, nothing on stdout" (c2 == ExitFailure 1 && "Error: " `isPrefixOf` e2 && "not found" `isInfixOf` e2 && null o2) (show (c2, o2, e2))
      (c2v, o2v, e2v) <- run ["validate", dir </> "missing.coscad"]
      assertT t "validate missing file: exit 1, Error: on stderr" (c2v == ExitFailure 1 && "Error: " `isPrefixOf` e2v && "not found" `isInfixOf` e2v && null o2v) (show (c2v, o2v, e2v))
      let variantsDir = dir </> "variants"
      writeVariantCollisions variantsDir
      (cv, _, ev) <- run ["design", variantsDir </> "top.assemble"]
      design <- manifestVariants "scad" <$> readFile (variantsDir </> "top_design.json")
      scads <- mapM (doesFileExist . (variantsDir </>)) ["top_part_a_base_asis.scad", "top_part_b_base_asis.scad"]
      assertT t "design stage: same part name in two subassemblies gets two variant ids and scads"
        (cv == ExitSuccess && and scads && design == Right (["a_base_asis", "b_base_asis"], ["top_part_a_base_asis.scad", "top_part_b_base_asis.scad"], ["b_base_asis", "a_base_asis"]))
        (show (cv, ev, design))
      -- design stage and the plate's max height / size
      writeFile (dir </> "post.coscad") "main = box 10 10 200\n"
      writeFile (dir </> "tallplate.assemble") "plate 180 180 6 180\npost ← post.coscad ×1 ▽bot\n"
      (ch, _, eh) <- run ["design", dir </> "tallplate.assemble"]
      dh <- readJson (dir </> "tallplate_design.json")
      assertT t "design stage: a part over the plate's max height warns (exit 0) and plate.max_z is recorded"
        (ch == ExitSuccess && any (\l -> "Warning: post_bot: about 200 mm tall standing on ▽bot, over the plate's max height of 180 mm" `isPrefixOf` l) (lines eh)
          && either (const False) (\v -> (asNumber =<< lookupKey "max_z" =<< lookupKey "plate" v) == Just 180) dh)
        (show (ch, eh))
      writeFile (dir </> "wide.coscad") "main = box 300 20 5\n"
      writeFile (dir </> "wide.assemble") "plate 180 180 6\nwide ← wide.coscad ×1\n"
      (cw, _, ew) <- run ["design", dir </> "wide.assemble"]
      assertT t "design stage: a footprint bigger than the plate either way is a design error (exit 2) naming the file and part"
        (cw == ExitFailure 2 && ("Error: " ++ dir </> "wide.assemble: wide_1 footprint") `isPrefixOf` firstLine ew && "even turned 90 degrees" `isInfixOf` ew) (show (cw, ew))
      writeFile (dir </> "ok.coscad") "r = 5\nmain = ● r\n"
      (c3, o3, e3) <- run ["validate", dir </> "ok.coscad"]
      assertT t "validate good part: exit 0, Valid part, empty stderr" (c3 == ExitSuccess && o3 == "Valid part\n" && null e3) (show (c3, o3, e3))
      writeFile (dir </> "bad.coscad") "main = ■ 10 |> mov 1 2 3\n"
      (c4, o4, e4) <- run ["validate", dir </> "bad.coscad"]
      let want4 = "Error: " ++ dir </> "bad.coscad" ++ ":1:16: unknown pipeline stage 'mov'"
      assertT t "validate bad part: exit 1, first stderr line is Error: file:line:col: reason" (c4 == ExitFailure 1 && want4 `isPrefixOf` firstLine e4 && "did you mean 'move'" `isInfixOf` firstLine e4 && null o4) (show (c4, o4, e4))
      assertT t "validate bad part: the excerpt follows the reason" (any ("| main = " `isInfixOf`) (lines e4) && any ("^" `isInfixOf`) (lines e4)) e4
      writeFile (dir </> "syntax.coscad") "main = box 10 20\n"
      (c5, _, e5) <- run ["validate", dir </> "syntax.coscad"]
      assertT t "validate syntax error: position and reason on one line" (c5 == ExitFailure 1 && ("Error: " ++ dir </> "syntax.coscad" ++ ":1:") `isPrefixOf` firstLine e5 && "height" `isInfixOf` firstLine e5) (show (c5, e5))
      -- constraint design errors exit 2 from every command that loads an assembly; input errors exit 1
      let loops = dir </> "loops"
      createDirectoryIfMissing True loops
      writeLink loops
      writeFile (loops </> "ring.assemble") (ringAssembly " gap=0.000002")
      writeFile (loops </> "float.assemble") "l1 ← link.coscad ×1\nl2 ← link.coscad ×1\nl3 ← link.coscad ×1\nfixed l1\nmate l2 @a l1 @b\n"
      writeFile (loops </> "roots.assemble") "l1 ← link.coscad ×1\nl2 ← link.coscad ×1\nfixed l1\nfixed l2\nmate l2 @a l1 @b\n"
      writeFile (loops </> "typo.assemble") "l1 ← link.coscad ×1\nl2 ← link.coscad ×1\nfixed l1\nmate l9 @a l1 @b\n"
      let ring = loops </> "ring.assemble"
          ringFirst = "Error: " ++ ring ++ ":17:1: conflicting assembly constraints"
      forM_ [ (["validate", ring], "validate"), (["design", ring], "design stage"), (["next", ring], "next")
            , (["plan", ring], "plan"), (["check", ring], "check"), (["site", loops </> "site", ring], "site") ] $ \(args, label) -> do
        (c, o, e) <- run args
        assertT t (label ++ ": constraint loop conflict exits 2 with the closing mate first and every mate as a note")
          (c == ExitFailure 2 && ringFirst `isPrefixOf` firstLine e && length (filter ("  note: " `isPrefixOf`) (lines e)) == 8 && not ("Wrote" `isInfixOf` o))
          (show (c, o, e))
      forM_ [("float.assemble", ":3:1: underconstrained"), ("roots.assemble", ":5:1: conflicting assembly constraints")] $ \(f, want) -> do
        (c, o, e) <- run ["validate", loops </> f]
        assertT t ("validate " ++ f ++ ": design error exits 2 at the right line") (c == ExitFailure 2 && ("Error: " ++ loops </> f ++ want) `isPrefixOf` firstLine e && null o) (show (c, o, e))
      forM_ [["validate"], ["design"], ["next"], ["plan"], ["check"]] $ \cmd -> do
        (c, o, e) <- run (cmd ++ [loops </> "typo.assemble"])
        assertT t (unwords ("coscad" : cmd) ++ " with an unknown instance: input error exits 1")
          (c == ExitFailure 1 && ("Error: " ++ loops </> "typo.assemble" ++ ":4:1: unknown constrained instance") `isPrefixOf` firstLine e && not ("Wrote" `isInfixOf` o)) (show (c, o, e))
      writeFile (dir </> "nopart.assemble") "a ← gone.coscad ×1\nasm = a\n"
      (c6, _, e6) <- run ["validate", dir </> "nopart.assemble"]
      assertT t "validate assembly with a missing part names the file" (c6 == ExitFailure 1 && ("Error: " ++ dir </> "gone.coscad" ++ ": part file not found") `isPrefixOf` firstLine e6) (show (c6, e6))
      (c7, _, e7) <- run ["next", dir </> "ok.coscad"]
      assertT t "next on a .coscad is a usage error" (c7 == ExitFailure 1 && "Error: " `isPrefixOf` e7) (show (c7, e7))
      (c7s, _, e7s) <- run ["next", "--strict"]
      assertT t "next --strict without a file is a usage error pointing at next --help" (c7s == ExitFailure 1 && "next takes <spec.assemble>" `isInfixOf` e7s && "coscad next --help" `isInfixOf` e7s) (show (c7s, e7s))
      (_, helpOut, _) <- run ["--help"]
      (_, nextHelp, _) <- run ["next", "--help"]
      assertT t "--help documents next --strict and its exit 2" ("--strict" `isInfixOf` nextHelp && "exit 2 when any part has a printability warning" `isInfixOf` nextHelp && "next --strict printability warnings" `isInfixOf` helpOut) (helpOut ++ nextHelp)
      cli2Tier t bin dir
      -- design stage + plan on the corner pair fixture, read back as JSON
      planFiles <- listDirectory "examples/assemble/plan"
      forM_ ("corner_pair.assemble" : filter ((== ".coscad") . takeExtension) planFiles) $ \f -> copyFile ("examples/assemble/plan" </> f) (dir </> f)
      (c8, o8, e8) <- run ["design", dir </> "corner_pair.assemble"]
      mf <- readJson (dir </> "corner_pair_design.json")
      noNext <- not <$> doesFileExist (dir </> "corner_pair_manifest.json")
      assertT t "design stage: exit 0, corner_pair_design.json parses with schema, plate and placements; no _manifest.json" (c8 == ExitSuccess && null e8 && noNext && ("Wrote " ++ dir </> "corner_pair_design.json") `isInfixOf` o8 && either (const False) (\v -> (asString =<< lookupKey "schema" v) == Just "coscad.design/1" && isJust (lookupKey "plate" v) && maybe False (not . null) (asArray =<< lookupKey "placements" v)) mf) (show (c8, o8, e8, noNext, either id (const "parsed") mf))
      -- a design manifest left under the old name by coscad 1.2 gets a migration note, and is kept
      let legacy = "{\"source\": \"corner_pair.assemble\", \"plate\": {\"w\": 220, \"d\": 220}, \"placements\": []}\n"
      writeFile (dir </> "corner_pair_manifest.json") legacy
      (c8b, _, e8b) <- run ["design", dir </> "corner_pair.assemble"]
      kept <- readFile (dir </> "corner_pair_manifest.json")
      assertT t "design stage: old design manifest under _manifest.json gets a migration note on stderr and is left in place"
        (c8b == ExitSuccess && "Note: " `isPrefixOf` e8b && "corner_pair_design.json" `isInfixOf` e8b && "coscad next" `isInfixOf` e8b && kept == legacy) (show (c8b, e8b))
      removeFile (dir </> "corner_pair_manifest.json")
      (c9, o9, e9) <- run ["plan", dir </> "corner_pair.assemble"]
      pj <- readJson (dir </> "corner_pair_plan.json")
      let nuts v = [n | st <- fromMaybe [] (asArray =<< lookupKey "steps" v), f <- fromMaybe [] (asArray =<< lookupKey "fasteners" st), Just n <- [asString =<< lookupKey "nut" f]]
          steps v = fromMaybe [] (asArray =<< lookupKey "steps" v)
      step1 <- readFile (dir </> "corner_pair_step1.scad")
      assertT t "plan: step scene draws the bench as a solid slab, no background modifier" ("color(\"Gainsboro\") translate(" `isInfixOf` step1 && not ("\n%" `isInfixOf` step1) && "color(\"Orange\")" `isInfixOf` step1) (take 600 step1)
      assertT t "plan: exit 0, plan JSON parses, nut kinds use the nut= words" (c9 == ExitSuccess && null e9 && "Wrote" `isInfixOf` o9 && either (const False) (\v -> not (null (steps v)) && all (`elem` ["dropin", "slidein", "hex", "none"]) (nuts v) && not (null (nuts v))) pj) (show (c9, e9, either id (const "parsed") pj))
      -- site saves a build.json per build; site --index rewrites the index from those without planning
      let siteDir = dir </> "site-index"
      (cs1, _, es1) <- run ["site", siteDir, dir </> "corner_pair.assemble"]
      summaryOk <- doesFileExist (siteDir </> "corner_pair" </> "build.json")
      assertT t "site writes <name>/build.json" (cs1 == ExitSuccess && summaryOk) (show (cs1, es1))
      removeFile (siteDir </> "index.html")
      (cs2, os2, es2) <- run ["site", "--index", siteDir, "corner_pair"]
      indexText <- readFile (siteDir </> "index.html")
      assertT t "site --index rewrites the index from build.json" (cs2 == ExitSuccess && "(1 builds)" `isInfixOf` os2 && "\"name\": \"corner_pair\"" `isInfixOf` indexText) (show (cs2, os2, es2))
      (cs3, _, es3) <- run ["site", "--index", siteDir, "missing"]
      assertT t "site --index with an unbuilt name is an input error" (cs3 == ExitFailure 1 && "build.json does not exist" `isInfixOf` es3) (show (cs3, es3))
      -- a design error: two screws at the same spot. Exit 2, stderr, files still written.
      srcPair <- readFile (dir </> "corner_pair.assemble")
      let fastLines = [l | l <- lines srcPair, "fastener " `isPrefixOf` l]
      case fastLines of
        (fl : _) -> do
          writeFile (dir </> "collide.assemble") (srcPair ++ "\n" ++ fl ++ "\n")
          (c10, o10, e10) <- run ["validate", dir </> "collide.assemble"]
          assertT t "validate design error: exit 2, Error: on stderr" (c10 == ExitFailure 2 && "Error: " `isPrefixOf` e10 && "collide" `isInfixOf` e10 && null o10) (show (c10, o10, e10))
          (c11, _, e11) <- run ["plan", dir </> "collide.assemble"]
          pj2 <- readJson (dir </> "collide_plan.json")
          assertT t "plan design error: exit 2, design: on stderr, design_errors in the JSON" (c11 == ExitFailure 2 && (": design: " `isInfixOf` e11) && either (const False) (maybe False (not . null) . (asArray =<<) . lookupKey "design_errors") pj2) (show (c11, e11, either id (const "parsed") pj2))
        [] -> failT t "corner_pair has a fastener line" srcPair
      -- the STL reader diagnoses what OpenSCAD can hand back
      let nanStl = "solid x\n facet normal 0 0 1\n outer loop\n vertex 0 0 0\n vertex 1 0 0\n vertex nan 1 0\n endloop\n endfacet\nendsolid x\n"
          binStl = "solid bin" ++ replicate 80 '\0' ++ "\1\0\0\0"
      assertT t "STL: non-finite vertex is an error naming the line" (either ("line 6" `isInfixOf`) (const False) (parseStlAscii nanStl)) (show (parseStlAscii nanStl))
      assertT t "STL: binary file is an error, not a crash" (either ("not ASCII" `isInfixOf`) (const False) (parseStlAscii binStl)) (show (parseStlAscii binStl))
      assertT t "STL: empty solid parses to no triangles" (parseStlAscii "solid e\nendsolid e\n" == Right []) (show (parseStlAscii "solid e\nendsolid e\n"))
      assertT t "STL: bounds of the empty mesh are a point" (meshBounds [] == ((0, 0, 0), (0, 0, 0))) ""
      -- JSON round trip of awkward strings
      let awkward = JObject [("s", JString "quote\" back\\ nl\n tab\t uni\x2028 </script>"), ("n", JArray [JNumber 1.5, JNumber (-2), JNull, JBool True])]
      assertT t "Coscad.Json round-trips escapes" (decode (Coscad.Json.encode awkward) == Right awkward) (Coscad.Json.encode awkward)
      _ <- return (asNumber JNull)
      return ()


-- | The 2.0 command surface: no bare-file modes, analyses under `analyze`,
-- no `--backend`, help on every command, unknown options refused
-- everywhere, both `--flag VALUE` and `--flag=VALUE`, and the optional
-- OpenSCAD line in doctor.
cli2Tier :: T -> FilePath -> FilePath -> IO ()
cli2Tier t bin dir = do
  let run args = readProcessWithExitCode bin args ""
  writeFile (dir </> "cube.coscad") "main = box 4 5 6\n"
  writeFile (dir </> "pair.assemble") "c ← cube.coscad ×1\nasm = c\n"
  (cb, ob, eb) <- run [dir </> "cube.coscad"]
  assertT t "2.0: a bare .coscad is an error naming coscad export --openscad"
    (cb == ExitFailure 1 && null ob && ("coscad export --openscad " ++ dir </> "cube.coscad") `isInfixOf` eb) (show (cb, eb))
  (ca, _, ea) <- run [dir </> "pair.assemble"]
  assertT t "2.0: a bare .assemble is an error naming coscad design"
    (ca == ExitFailure 1 && ("coscad design " ++ dir </> "pair.assemble") `isInfixOf` ea) (show (ca, ea))
  forM_ ["gears", "belt", "float", "flight", "mass", "printcheck"] $ \name -> do
    (c, _, e) <- run [name, dir </> "cube.coscad"]
    assertT t ("2.0: top-level " ++ name ++ " names coscad analyze " ++ name)
      (c == ExitFailure 1 && ("coscad analyze " ++ name) `isInfixOf` e) (show (c, e))
  (cu, _, eu) <- run ["frobnicate"]
  assertT t "an unknown command is exit 1 pointing at --help" (cu == ExitFailure 1 && "unknown command 'frobnicate'" `isInfixOf` eu) eu
  let everyCommand = map (: []) ["validate", "stl", "export", "words", "design", "next", "plan", "site", "calibrate", "instances", "stress", "check", "doctor", "capabilities"]
        ++ map (\a -> ["analyze", a]) ["gears", "belt", "float", "flight", "mass", "printcheck"]
  forM_ everyCommand $ \cmd -> do
    (ch, oh, eh) <- run (cmd ++ ["--help"])
    assertT t ("coscad " ++ unwords cmd ++ " --help: exit 0, usage on stdout")
      (ch == ExitSuccess && null eh && ("Usage: coscad " ++ unwords cmd) `isPrefixOf` oh && "--help" `isInfixOf` oh) (show (ch, oh, eh))
    (cp, op, _) <- run ("help" : cmd)
    assertT t ("coscad help " ++ unwords cmd ++ " prints the same help") (cp == ExitSuccess && op == oh) op
    (cx, _, ex) <- run (cmd ++ ["--bogus", dir </> "cube.coscad"])
    assertT t ("coscad " ++ unwords cmd ++ " refuses an unknown option")
      (cx == ExitFailure 1 && ("Error: " ++ unwords cmd ++ ": unknown option --bogus") `isPrefixOf` ex && "--help" `isInfixOf` ex) ex
  (cah, oah, _) <- run ["analyze", "--help"]
  assertT t "coscad analyze --help lists the six analyses"
    (cah == ExitSuccess && all (`isInfixOf` oah) ["gears", "belt", "float", "flight", "mass", "printcheck"]) oah
  -- --flag VALUE, --flag=VALUE and -o, before or after the file, are the same
  forM_ [ (["stl", dir </> "cube.coscad", "-o", dir </> "a.stl"], "a.stl")
        , (["stl", "-o", dir </> "b.stl", dir </> "cube.coscad"], "b.stl")
        , (["stl", "--output=" ++ dir </> "c.stl", dir </> "cube.coscad"], "c.stl")
        , (["stl", "--output", dir </> "d.stl", dir </> "cube.coscad"], "d.stl") ] $ \(args, out) -> do
    (c, _, e) <- run args
    made <- doesFileExist (dir </> out)
    assertT t ("stl writes " ++ out ++ " with " ++ unwords (take 2 (drop 1 args))) (c == ExitSuccess && made) e
  (cd, _, ed) <- run ["stl", dir </> "cube.coscad", "-o", dir </> "x.stl", "-o", dir </> "y.stl"]
  assertT t "an option given twice is refused" (cd == ExitFailure 1 && "given more than once" `isInfixOf` ed) ed
  (cm, _, em) <- run ["stl", dir </> "cube.coscad", "-o"]
  assertT t "an option without its value is refused" (cm == ExitFailure 1 && "needs FILE" `isInfixOf` em) em
  (cs, _, es) <- run ["plan", "--png=yes", dir </> "pair.assemble"]
  assertT t "a switch given a value is refused" (cs == ExitFailure 1 && "takes no value" `isInfixOf` es) es
  -- export: OpenSCAD source with no OpenSCAD installed; a format is required
  (ce, _, ee) <- run ["export", "--openscad", dir </> "cube.coscad", "-o", dir </> "cube-out.scad"]
  scad <- readFile (dir </> "cube-out.scad")
  assertT t "export --openscad writes .scad source" (ce == ExitSuccess && "cuboid(" `isInfixOf` scad) (show (ce, ee, take 200 scad))
  (cn, _, en) <- run ["export", dir </> "cube.coscad"]
  assertT t "export without a format names --openscad" (cn == ExitFailure 1 && "--openscad" `isInfixOf` en) en
  -- design keeps --layout, in both forms
  forM_ [["--layout", "compact"], ["--layout=compact"]] $ \flag -> do
    (c, _, e) <- run (["design", dir </> "pair.assemble"] ++ flag)
    assertT t ("design accepts " ++ unwords flag) (c == ExitSuccess) e
  (cl, _, el) <- run ["design", "--layout=sideways", dir </> "pair.assemble"]
  assertT t "design refuses an unknown layout" (cl == ExitFailure 1 && "sideways" `isInfixOf` el) el
  -- stress on a part: flags before the file
  (cpf, _, epf) <- run ["stress", "--bonded", "x.json", dir </> "cube.coscad"]
  assertT t "stress refuses --bonded on a .coscad part" (cpf == ExitFailure 1 && "--bonded" `isInfixOf` epf) epf
  -- capabilities keeps the fields older tools validate, and advertises 2.0
  (cc, oc, _) <- run ["capabilities"]
  assertT t "capabilities: schema /1, constant native backend, 2.0 features"
    (cc == ExitSuccess && case decode oc of
      Right j -> lookupKey "backends" j == Just (JArray [JString "native"])
        && all (\f -> maybe False (JString f `elem`) (asArray =<< lookupKey "features" j)) ["design-command", "export-openscad", "analyze-group", "command-help"]
      _ -> False) oc
  -- doctor reports OpenSCAD as optional and never fails because of it
  environment <- getEnvironment
  let fake = dir </> "fake-openscad"
      without = filter ((/= "COSCAD_OPENSCAD") . fst) environment
      doctorWith v = readCreateProcessWithExitCode ((proc bin ["doctor"]) {env = Just (("COSCAD_OPENSCAD", v) : without)}) ""
      openscadLines = filter ("openscad " `isPrefixOf`) . lines
  writeFile fake "#!/bin/sh\nexit 0\n"
  perms <- getPermissions fake
  setPermissions fake (setOwnerExecutable True perms)
  (cf, of', _) <- doctorWith fake
  assertT t "doctor: OpenSCAD found via COSCAD_OPENSCAD is reported, exit 0"
    (cf == ExitSuccess && case openscadLines of' of
      [l] -> ("found    " ++ fake ++ " (COSCAD_OPENSCAD)") `isInfixOf` l && "export --openscad" `isInfixOf` l
      _ -> False) of'
  (cg, og, _) <- doctorWith (dir </> "no-such-openscad")
  assertT t "doctor: a missing OpenSCAD is an optional line, still exit 0"
    (cg == ExitSuccess && "all good" `isInfixOf` og && case openscadLines og of
      [l] -> "optional" `isInfixOf` l && "not an executable file" `isInfixOf` l && "brew install --cask openscad" `isInfixOf` l
      _ -> False) og

-- ------------------------------------------------------------------
