-- | CLI entry point. All real logic lives in the Coscad.* library
-- modules; this file parses arguments, dispatches, prints warnings and
-- failures, and is the only place that exits the process.
module Main (main) where

import Coscad.Assemble (processAssembleLayout)
import Coscad.Backend (backendName, parseBackend)
import Coscad.Check (processCheckWith)
import Coscad.Doctor (runDoctor)
import Coscad.Next (processNextTo)
import Coscad.Variants (Layout, layoutNames, parseLayout)
import Coscad.Part (compilePart, renderPart)
import Coscad.Plan (processPlan)
import Coscad.Plan.Calibrate (runCalibrate)
import Coscad.Diagnose (validateProjectJson, validateProject, projectSources)
import Coscad.Json
import Coscad.Stress.Material (Material (..), materialTable)
import Coscad.Report (Failure (..), runCommand, collecting, stderrEmit)
import Coscad.Site (processSite, processSiteIndex)
import Coscad.Stress.Command (processStressView)
import Coscad.Stress.Timing (enableTimings)
import Coscad.Assembly.Instances
import Coscad.Stress.Assembly (processAssemblyStress, processAssemblyRegions)
import Coscad.Mass.Command (massArgs, processMass)
import Coscad.PrintCheck (processPrintCheckWith)
import Coscad.Belt (processBelt)
import Coscad.Gear (processGears)
import Coscad.Hydro (processFloat)
import Coscad.Flight (processFlight)
import System.Directory (canonicalizePath)
import Coscad.Words (renderWords)
import Coscad.IO (readFileUtf8, writeFileUtf8, writeFileUtf8Atomic)
import Data.List (intercalate, isInfixOf, isPrefixOf, partition)
import Data.Maybe (fromMaybe)
import Data.Version (showVersion)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Paths_coscad (version)
import System.Environment (getArgs, lookupEnv)
import Control.Monad (unless)
import System.Exit (ExitCode (..), exitFailure, exitSuccess, exitWith)
import System.FilePath (takeExtension)
import System.IO (Handle, getContents', hPutStrLn, hSetEncoding, stderr, stdin, stdout)
import System.IO.Error (catchIOError, ioeGetFileName)

main :: IO ()
main = runCLI `catchIOError` reportIO
  where
    reportIO err
      | "cannot decode byte sequence" `isInfixOf` show err =
          bad (maybe "source" id (ioeGetFileName err) ++ ": source is not valid UTF-8; save .coscad and .assemble files as UTF-8")
      | otherwise = bad (show err)

runCLI :: IO ()
runCLI = do
  setLocaleEncoding utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  -- FEA_TIMINGS=1: solver phase timings on stderr (see Coscad.Stress.Timing)
  timings <- lookupEnv "FEA_TIMINGS"
  if maybe False (not . null) timings then enableTimings (hPutStrLn stderr) else return ()
  hSetEncoding stdin utf8
  args <- getArgs
  case args of
    [] -> usage stderr >> exitFailure
    (a : _) | a `elem` ["--help", "-h", "help"] -> usage stdout >> exitSuccess
    (a : _) | a `elem` ["--version", "-V", "version"] -> putStrLn ("coscad " ++ showVersion version)
    ["capabilities", "--json"] -> putStrLn (encode (jobj
      [("schema",JString "coscad.capabilities/1"), ("version",JString (showVersion version))
      ,("default_backend",JString backendName)
      ,("backends",JArray [JString backendName])
      ,("features",JArray (map JString ["validate-json", "project-buffers", "stress", "stress-view", "assembly-bonded-stress", "instances", "mass", "printcheck", "gears", "belt", "float", "flight", "stl", "check", "next", "plan", "image-backends", "native-images", "openscad-retired", "plan-geometry", "plan-joints", "calibrate", "functions", "repeat", "let", "shape-defs", "sweep", "sections", "in-frame", "edge-chamfer"]))
      ,("materials",JArray [jobj [("name",JString (matName m)),("young_mpa",JNumber (matYoungMPa m))]
          | m <- materialTable])]))
    ["doctor"] -> runDoctor >>= finish
    ("validate" : rest) -> case partitionFlags ["--json", "--stdin", "--project-stdin"] rest of
      Right (flags, [f]) -> do
        let json = "--json" `elem` flags
        unless (takeExtension f `elem` [".coscad", ".assemble"]) (bad "validate needs a .coscad or .assemble file")
        unless (not ("--stdin" `elem` flags && "--project-stdin" `elem` flags))
          (bad "choose --stdin or --project-stdin, not both")
        sources <- if "--project-stdin" `elem` flags
          then getContents' >>= either (\e -> bad e >> return []) return . projectSources
          else if "--stdin" `elem` flags then (\t -> [(f,t)]) <$> getContents' else return []
        if json
          then do
            (emit, collected) <- collecting
            (outcome,deps) <- validateProject emit f sources
            diags <- collected
            putStrLn (validateProjectJson f outcome diags deps)
            either (\(Failure code _) -> exitWith (ExitFailure (if code == 0 then 1 else code))) (const (return ())) outcome
          else do
            (outcome,_) <- validateProject stderrEmit f sources
            either (finish . Left) putStrLn outcome
      Right _ -> bad "validate needs one .coscad or .assemble file. Usage: coscad validate [--json] [--stdin] file"
      Left flag -> bad ("validate: unknown option " ++ flag ++ " (use --json, --stdin, --project-stdin)")
    ("stl" : rest) -> do
      remaining <- backendArgs "stl" rest
      withInOut "stl" remaining
        (\f o -> renderPart stderrEmit f o >>= finish)
    ("words" : rest) -> withInOut "words" rest $ \f o -> do
      src <- readFileUtf8 f
      case renderWords f src of
        Left err -> bad err
        Right txt -> case o of
          Just out -> writeFileUtf8 out txt
          Nothing -> putStr txt
    ("next" : rest) -> do
      remaining0 <- backendArgs "next" rest
      (layout,remaining) <- layoutArgs "next" remaining0
      let strict = "--strict" `elem` remaining
          nextUsage = "next needs one .assemble file. Usage: coscad next [--strict] [--layout=NAME] [-o BASE] model.assemble"
      case filter (/= "--strict") remaining of
        [f] -> needExt ".assemble" f >> processNextTo stderrEmit layout strict Nothing f >>= finish
        [f, "-o", o] -> needExt ".assemble" f >> processNextTo stderrEmit layout strict (Just o) f >>= finish
        ["-o", o, f] -> needExt ".assemble" f >> processNextTo stderrEmit layout strict (Just o) f >>= finish
        _ -> bad nextUsage
    ("site" : rest) -> do
      remaining <- backendArgs "site" rest
      case remaining of
        ("--index" : dir : names) | not (null names) -> processSiteIndex dir names >>= finish
        ("--index" : _) -> bad "site --index takes an output directory and one or more build names"
        (dir : specs) | not (null specs) -> mapM_ (needExt ".assemble") specs >> processSite stderrEmit dir specs >>= finish
        _ -> bad "site takes an output directory and one or more .assemble files"
    ("plan" : rest) -> do
      remaining <- backendArgs "plan" rest
      let png = "--png" `elem` remaining
      case filter (/= "--png") remaining of
        [f] -> needExt ".assemble" f >> processPlan stderrEmit png f >>= finish
        _ -> bad "plan takes one .assemble file (and optionally --png)"
    ["calibrate", f] -> needExt ".json" f >> runCalibrate f >>= finish
    ("calibrate" : _) -> bad "calibrate takes one JSON file of timed builds (see docs/2026-10-29-PLAN-EASE.md)"
    ("instances" : rest) -> do
      (f,out) <- case rest of
        [path] -> pure (path,Nothing)
        [path,"-o",target] -> pure (path,Just target)
        _ -> bad "usage: coscad instances model.assemble [-o instances.json]" >> exitFailure
      needExt ".assemble" f
      snapshot <- loadInstances stderrEmit f
      case snapshot of
        Left e -> finish (Left e)
        Right snap -> case out of
          Nothing -> putStrLn (encodePretty (instancesJson snap))
          Just target -> runCommand (do
            protectInputs (map fst (isSources snap)) target
            writeFileUtf8Atomic target (encodePretty (instancesJson snap) ++ "\n")) >>= finish
    ("stress" : f : "--bonded" : config : rest) -> do
      needExt ".assemble" f
      (preview,out) <- case rest of
        [] -> pure (False,Nothing)
        ["-o",target] -> pure (False,Just target)
        ["--preview"] -> pure (True,Nothing)
        ["--preview","-o",target] -> pure (True,Just target)
        _ -> bad "usage: coscad stress model.assemble --bonded analysis.json [--preview] [-o report.json]" >> exitFailure
      (if preview then processAssemblyRegions else processAssemblyStress) stderrEmit f config out >>= finish
    ("gears" : rest) -> do
      (f,out) <- either (\e -> bad e >> exitFailure) pure (reportArgs "gears <mesh.json>" rest)
      reportCommand f out (processGears f) $ \report -> do
        case lookupKey "notices" report of
          Just (JArray ls) -> mapM_ (hPutStrLn stderr . ("Note: " ++)) [ l | JString l <- ls ]
          _ -> pure ()
        case lookupKey "verdict" report >>= asString of
          Just "ok" -> pure ()
          v -> hPutStrLn stderr ("Error: gears: " ++ fromMaybe "no verdict" v) >> exitWith (ExitFailure 2)
    ("belt" : rest) -> do
      (f,out) <- either (\e -> bad e >> exitFailure) pure (reportArgs "belt <drive.json>" rest)
      reportCommand f out (processBelt f) $ \report -> do
        let texts k = case lookupKey k report of
              Just (JArray ls) -> [ l | JString l <- ls ]
              _ -> []
        mapM_ (hPutStrLn stderr . ("Note: " ++)) (texts "notices")
        mapM_ (hPutStrLn stderr . ("Warning: " ++)) (texts "warnings")
        case lookupKey "verdict" report >>= asString of
          Just "ok" -> pure ()
          _ -> hPutStrLn stderr ("Error: belt: " ++ show (length (texts "warnings")) ++ " warning(s)") >> exitWith (ExitFailure 2)
    ("float" : rest) -> do
      (f,out) <- either (\e -> bad e >> exitFailure) pure (reportArgs "float <part.coscad|float.json>" rest)
      reportCommand f out (processFloat f) (const (pure ()))
    ("flight" : rest) -> do
      (f,out) <- either (\e -> bad e >> exitFailure) pure (reportArgs "flight <flight.json>" rest)
      reportCommand f out (processFlight f) $ \report ->
        case lookupKey "verdict" report >>= asString of
          Just "ok" -> pure ()
          v -> hPutStrLn stderr ("Error: flight: " ++ fromMaybe "no verdict" v) >> exitWith (ExitFailure 2)
    ("mass" : rest) -> do
      (f,density,out) <- either (\e -> bad e >> exitFailure) pure (massArgs rest)
      reportCommand f out (processMass f density) (const (pure ()))
    ("printcheck" : rest) -> do
      let use = "printcheck <part.coscad|mesh.stl> [--gcode plate.gcode [--at X Y]]"
          pull ("--gcode" : g : more) (_, at, keep) = pull more (Just g, at, keep)
          pull ("--at" : x : y : more) (g, _, keep) = pull more (g, Just (x, y), keep)
          pull (a : more) (g, at, keep) = pull more (g, at, keep ++ [a])
          pull [] acc = acc
          (gfile, atText, plain) = pull rest (Nothing, Nothing, [])
          real t = case reads t :: [(Double, String)] of
            [(v, "")] -> Just v
            _ -> Nothing
      at <- case atText of
        Nothing -> pure (0, 0)
        Just (x, y) -> case (real x, real y) of
          (Just vx, Just vy) | gfile /= Nothing -> pure (vx, vy)
          _ -> bad ("usage: coscad " ++ use ++ " (--at takes two numbers and needs --gcode)") >> exitFailure
      (f,out) <- either (\e -> bad e >> exitFailure) pure (reportArgs use plain)
      reportCommand f out (processPrintCheckWith (fmap (\g -> (g, at)) gfile) f) $ \report ->
        case lookupKey "summary" report of
          Just (JArray ls) -> mapM_ (hPutStrLn stderr) [ l | JString l <- ls ]
          _ -> pure ()
    ("stress" : rest) -> do
      remaining <- backendArgs "stress" rest
      let full = "--full" `elem` remaining
          view = "--view" `elem` remaining
      withInOut "stress" (filter (`notElem` ["--full", "--view"]) remaining)
        (\f o -> processStressView stderrEmit full view f o >>= finish)
    ("check" : rest) -> do
      remaining <- backendArgs "check" rest
      let keep = "--keep-temp" `elem` remaining
      case filter (/= "--keep-temp") remaining of
        [f] -> needExt ".assemble" f >> processCheckWith stderrEmit keep f >>= finish
        _ -> bad "check takes one .assemble file (and optionally --keep-temp)"
    _ | [f] <- filter (not . isPrefixOf "--layout=") args, takeExtension f == ".assemble" -> do
      (layout,_) <- layoutArgs "design stage" args
      processAssembleLayout stderrEmit layout f >>= finish
    rest -> withInOut "compile" rest (\f o -> compilePart stderrEmit f o >>= finish)

-- | The arguments of the analysis commands that print a JSON report: one input, optionally `-o report.json`.
reportArgs :: String -> [String] -> Either String (FilePath, Maybe FilePath)
reportArgs _ [f] = Right (f, Nothing)
reportArgs _ [f,"-o",o] = Right (f, Just o)
reportArgs form _ = Left ("usage: coscad " ++ form ++ " [-o report.json]")

-- | `--layout=NAME` overrides the file's `plate … layout=`.
layoutArgs :: String -> [String] -> IO (Maybe Layout,[String])
layoutArgs command args = do
  let prefix="--layout="
      (flags,remaining)=partition (isPrefixOf prefix) args
  case flags of
    [] -> return (Nothing,remaining)
    [flag] -> case parseLayout (drop (length prefix) flag) of
      Right l -> return (Just l,remaining)
      Left e -> bad (command ++ ": " ++ e) >> return (Nothing,remaining)
    _ -> bad (command ++ ": specify --layout only once (" ++ intercalate ", " layoutNames ++ ")") >> return (Nothing,remaining)

-- | `--backend=` is still parsed so scripts that pass `--backend=native` (or
-- the earlier `native-experimental`) keep working; `--backend=openscad`
-- names the retired backend and is an error that says what to do instead.
-- There is only one backend, so the flag is checked and stripped; the
-- remaining arguments are returned.
backendArgs :: String -> [String] -> IO [String]
backendArgs command args = do
  let prefix="--backend="
      choices=[drop (length prefix) a | a<-args, prefix `isPrefixOf` a]
  case choices of
    [] -> return ()
    [name] -> either (\err -> bad (command ++ ": " ++ err)) return (parseBackend name)
    _ -> bad (command ++ ": specify --backend only once")
  return (filter (not . isPrefixOf prefix) args)

-- | A command's outcome: nothing to do on success; on failure print its
-- lines to stderr and exit with its status (1 could not run, 2 design).
finish :: Either Failure () -> IO ()
finish r = case r of
  Right () -> return ()
  Left (Failure code ls) -> mapM_ (hPutStrLn stderr) ls >> exitWith (if code == 0 then ExitFailure 1 else ExitFailure code)

-- | Split known @--flags@ from the other arguments; an unknown @--flag@
-- is reported.
partitionFlags :: [String] -> [String] -> Either String ([String], [String])
partitionFlags known args = case [a | a <- args, "--" `isPrefixOf` a, a `notElem` known] of
  bad' : _ -> Left bad'
  [] -> Right ([a | a <- args, a `elem` known], [a | a <- args, a `notElem` known])

-- | `<file> [-o out]` in either order.
withInOut :: String -> [String] -> (FilePath -> Maybe FilePath -> IO ()) -> IO ()
withInOut what rest run = case rest of
  [f] -> go f Nothing
  [f, "-o", o] -> go f (Just o)
  ["-o", o, f] -> go f (Just o)
  _ -> bad (what ++ " takes one .coscad file and an optional -o <output>")
  where
    go f o = needExt ".coscad" f >> run f o

needExt :: String -> FilePath -> IO ()
needExt ext f
  | takeExtension f == ext = return ()
  | otherwise = bad ("expected a " ++ ext ++ " file, got " ++ f ++ " (see coscad --help)")

-- | Exit 1: the command could not run (usage, missing file, syntax or
-- geometry error, kernel failure).
bad :: String -> IO ()
bad msg = hPutStrLn stderr ("Error: " ++ msg) >> exitFailure

usage :: Handle -> IO ()
usage h =
  mapM_
    (hPutStrLn h)
    [ "coscad " ++ showVersion version ++ " - glyph/pipeline CAD language -> native geometry -> STL, beds, plans, stress"
    , ""
    , "Usage:"
    , "  coscad <part.coscad> [-o part.scad]     export one part as OpenSCAD source (for use in OpenSCAD; not needed by coscad)"
    , "  coscad capabilities --json               build features, backends and materials for tools"
    , "  coscad validate [--json] [--stdin|--project-stdin] <part.coscad|spec.assemble>"
    , "                                          validate source, mating constraints and hardware without writing artifacts;"
    , "                                          --json prints diagnostics as JSON, --stdin reads the file's text from stdin"
    , "  coscad stl <part.coscad> [-o part.stl]  compile and render to STL (prints volume + bounds)"
    , "  coscad words <part.coscad> [-o out.coscad]  render the file back as the word (!simple) vocabulary"
    , "  coscad [--layout=NAME] <spec.assemble>  design stage: assembled view, packed plate(s), spec_design.json"
    , "  coscad next [--strict] [--layout=NAME] [-o BASE] <spec.assemble>  manufacturing: orient, pack beds, bedN.stl + spec_manifest.json;"
    , "                                          --strict exits 2 when any part has a printability warning;"
    , "                                          --layout=shelf|compact|removable|elegant arranges the beds (default shelf,"
    , "                                          or the file's `plate ... layout=NAME`); -o BASE writes BASE_manifest.json,"
    , "                                          BASE_bedN.stl and BASE_next_*.stl instead of beside the assembly"
    , "  coscad plan <spec.assemble> [--png]     build instructions: ordered steps, preload sheet, BOM"
    , "  coscad calibrate <times.json>           fit the plan cost weights to timed builds (seconds)"
    , "  coscad site <dir> <spec.assemble>...    static phone-friendly site: step images, search across builds"
    , "  coscad site --index <dir> <name>...     rewrite the site index from each build's build.json, no planning"
    , "  coscad instances <model.assemble> [-o instances.json]  resolved physical leaves and transforms"
    , "  coscad stress <model.assemble> --bonded analysis.json [--preview] [-o report.json]  experimental bonded FEA"
    , "  coscad mass <part.coscad|components.json> [--density g/cm3] [-o report.json]"
    , "                                          solid geometry or explicit component mass and centre of mass"
    , "  coscad gears <mesh.json> [-o report.json]"
    , "                                          gear mesh sweep on the real meshes: interference, gap, backlash,"
    , "                                          contact pairs, optional Lewis tooth stress; exit 2 unless the verdict is ok"
    , "  coscad belt <drive.json> [-o report.json]"
    , "                                          toothed belt drive by arithmetic: path, teeth in mesh, tensioner range,"
    , "                                          span tensions, tooth hold, drag that makes the belt jump; exit 2 on warnings"
    , "  coscad float <part.coscad|float.json> [-o report.json]"
    , "                                          static hydrostatics: draft, trim, righting-arm curve over heel, downflooding"
    , "  coscad flight <flight.json> [-o report.json]"
    , "                                          vortex-lattice flight model: lift slope, neutral point, static margin,"
    , "                                          trim speed, induced drag, glide ratio; exit 2 unless the verdict is ok"
    , "  coscad printcheck <part.coscad|mesh.stl> [--gcode plate.gcode [--at X Y]] [-o report.json]"
    , "                                          a mesh in print position: per body, bed contact, growth in the first millimetre,"
    , "                                          height against footprint (tip index) and overhang by angle; flags with what could"
    , "                                          be done; no verdict. --gcode adds the sliced plate's brim and supports, with the"
    , "                                          mesh origin at X Y on the plate"
    , "  coscad stress <part.coscad> [-o part_stress.json] [--full] [--view]"
    , "                                          stress and deflection of a part under its support/load lines;"
    , "                                          exit 2 when the requested safety factor is not met; --full adds every node and cell"
    , "                                          --view also writes REPORT.html (a page that shows the stress and the deformed shape),"
    , "                                          REPORT-field.json (the surface field) and one REPORT-CASE.png per load case"
    , "  coscad check <spec.assemble> [--keep-temp]"
    , "                                          interference / clearance check on real meshes"
    , "  coscad doctor                           report the linked kernel and renderer and run a native round trip"
    , "  coscad --version | --help"
    , ""
    , "Geometry is always native (CoScad tessellation + the pinned Manifold kernel); OpenSCAD and BOSL2"
    , "are not used. --backend=native is accepted for older scripts; --backend=openscad is an error."
    , ""
    , "Exit status: 0 ok; 1 could not run (usage, missing file, syntax/geometry error, kernel"
    , "failure, unknown instance or frame); 2 the design has a problem (plan/validate design errors,"
    , "check overlaps, next --strict printability warnings, a part that does not fit the plate (design stage, next),"
    , "and for every command that loads an assembly: constraint loops that do not"
    , "close, parts no fixed root reaches, an instance fixed twice)."
    , "Diagnostics go to stderr as `Error: file:line:col: reason`, optionally followed by an excerpt."
    , ""
    , "Language (one definition per line; `main` is rendered; // comments):"
    , "  numbers      w = 20      t = w / 5 - 1      box w (w / 2) t      χ -r part"
    , "  shapes       ■ s  ▬ x y z  ● r  ◎ r h  ▻ r h  ⎏ n r h            (corner/bottom anchored)"
    , "               ▣ x y z c  ◙ x y z r  ⌭ r h c  ⌽ r h r2  ⊚ or ir h  ⏢ x1 y1 x2 y2 h  ◉ R r  ⊿ x y z"
    , "               cube s  box x y z  sphere r  cyl r h  xcyl/ycyl/zcyl r l  tube or ir h  torus R r  wedge x y z"
    , "  2D           △ r  ⬠ r  ⭘ r  ✎ x y x y ... (bezier)     extrude: ⮕ h p  |> extrude h  revolve: ⟲ d p [s]"
    , "  loft         loft z0 p0 z1 p1 ...   ⟰ ...   p0 |> loft z1 p1      (2D profiles -> solid)"
    , "  booleans     ⊕ union  ⊖ difference  ∩ intersection  ⇓ hull  ⊞ minkowski  ↯ offset(2D)"
    , "  transforms   χ ψ ζ d (translate)  θ ϕ ω deg (rotate)  ⬈ sx sy sz  ⇋ nx ny nz (mirror)  ⚓ anchor"
    , "  pipelines    a |> add b |> cut c |> x 5 |> rotz 90 |> at top [dx dy dz] b |> on rt b |> cutat top 0 0 -2 c"
    , "  anchors      top bot lft rt fwd bak ctr, combinable: top+rt  lft+fwd   (a ⌖ top b, a ⋈ rt b)"
    , "  modes        first line !glyph or !simple (ASCII words: Box, Translate.x, Hull, * union, - difference)"
    , "  stress       support bot | support @foot bot      load top 0 0 -20 | load @tip 0 0 -20"
    , "               stress material=pla safety=2 cell=1   (materials: pla petg abs asa pa tpu aluminium steel)"
    , "               case NAME starts a load case: the load lines after it are solved as one case, all cases in one run"
    , ""
    , "Manual: man coscad   Docs: docs/2025-07-14-LANGEXTENSION.md, docs/2026-07-24-TOPOLOGICAL.md, docs/2026-07-24-MANUFACTURING.md"
    ]

-- | Run a read-only report command: print the JSON or write it atomically,
-- refusing to overwrite the input, then let the caller set the exit status.
reportCommand :: FilePath -> Maybe FilePath -> IO (Either Failure JValue) -> (JValue -> IO ()) -> IO ()
reportCommand f out run after = do
  case out of
    Just target -> do
      src <- canonicalizePath f
      dest <- canonicalizePath target
      unless (src /= dest) (bad "output must not overwrite the input")
    Nothing -> pure ()
  result <- run
  case result of
    Left err -> finish (Left err)
    Right report -> do
      case out of
        Nothing -> putStrLn (encodePretty report)
        Just target -> writeFileUtf8Atomic target (encodePretty report ++ "\n")
      after report
