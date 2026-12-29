-- | CLI entry point. All real logic lives in the Coscad.* library
-- modules; this file parses arguments (with the shared parser in "Args"),
-- dispatches, prints warnings and failures, and is the only place that
-- exits the process.
--
-- Exit status contract: 0 ok; 1 the command could not run (usage, missing
-- file, syntax or geometry error, kernel failure); 2 the design has a
-- problem. Help is printed on stdout with exit 0.
module Main (main) where

import Args
import Coscad.Assemble (processAssemble)
import Coscad.Backend (backendName)
import Coscad.Mechanism.Command (processMotion)
import Coscad.Check (CheckOptions (..), defaultCheckOptions, processCheck)
import Coscad.Doctor (runDoctor)
import Coscad.Next (NextOptions (..), processNext)
import Coscad.Variants (Layout, layoutNames, parseLayout)
import Coscad.Part (compilePart, renderPlate)
import Coscad.Dxf (DxfOptions (..), exportDxf)
import Coscad.ThreeMF (exportThreeMF)
import Coscad.Plan (processPlan)
import Coscad.Plan.Calibrate (runCalibrate)
import Coscad.Diagnose (validateProjectJson, validateProject, projectSources)
import Coscad.Json
import Coscad.Stress.Material (Material (..), materialTable)
import Coscad.Report (Failure (..), runCommand, collecting, stderrEmit)
import Coscad.Site (processSite, processSiteIndex)
import Coscad.Stress.Command (processStressCoupled)
import Coscad.Thermal.Command (processThermalView)
import Coscad.Stress.Timing (enableTimings)
import Coscad.Assembly.Instances
import Coscad.Stress.Assembly (processAssemblyStress, processAssemblyRegions)
import Coscad.Mass.Command (processMass)
import Coscad.PrintCheck (processPrintCheckWith)
import Coscad.Belt (processBelt)
import Coscad.Gear (processGears)
import Coscad.Hydro (processFloat)
import Coscad.Flight (processFlight)
import Coscad.Validate (readFinite)
import System.Directory (canonicalizePath)
import Coscad.Words (renderWords)
import Coscad.IO (readFileUtf8, writeFileUtf8, writeFileUtf8Atomic)
import Data.List (find, intercalate, isInfixOf, isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Version (showVersion)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Paths_coscad (version)
import System.Environment (getArgs, lookupEnv)
import Control.Monad (unless, when)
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
    (a : _) | a `elem` ["--help", "-h"] -> usage stdout >> exitSuccess
    ["help"] -> usage stdout >> exitSuccess
    ("help" : name : more) -> case lookupEntry (name : more) of
      Just (Entry cmd _) -> mapM_ putStrLn (commandHelp cmd)
      Nothing | name == "analyze" -> analyzeHelp stdout
      Nothing -> bad ("help: unknown command '" ++ unwords (name : more) ++ "' (see coscad --help)")
    (a : _) | a `elem` ["--version", "-V", "version"] -> putStrLn ("coscad " ++ showVersion version)
    ("analyze" : rest) -> case rest of
      [] -> analyzeHelp stderr >> exitFailure
      (h : _) | h `elem` ["--help", "-h"] -> analyzeHelp stdout
      (name : more) -> case find ((== name) . entryWord) analyses of
        Just entry -> runEntry entry more
        Nothing -> bad ("analyze: unknown analysis '" ++ name ++ "'; one of " ++ intercalate ", " (map entryWord analyses))
    (name : more) -> case find ((== name) . entryWord) commands of
      Just entry -> runEntry entry more
      Nothing -> bad (unknownCommand name)

-- | What a word that is not a command means, so that coscad 1.x habits get
-- the 2.0 spelling instead of a bare "unknown command".
unknownCommand :: String -> String
unknownCommand name
  | name `elem` map entryWord analyses =
      "'coscad " ++ name ++ "' moved to 'coscad analyze " ++ name ++ "' in coscad 2.0"
  | takeExtension name == ".assemble" =
      "coscad 2.0 has no bare-file mode; run the design stage with 'coscad design " ++ name ++ "'"
  | takeExtension name == ".coscad" =
      "coscad 2.0 has no bare-file mode; export OpenSCAD source with 'coscad export --openscad " ++ name
        ++ "' (or render an STL with 'coscad stl " ++ name ++ "')"
  | "--backend" `isPrefixOf` name =
      "--backend was removed in coscad 2.0; geometry is always native, so drop the flag"
  | "-" `isPrefixOf` name = "unknown option " ++ name ++ " (see coscad --help)"
  | otherwise = "unknown command '" ++ name ++ "' (see coscad --help)"

-- | A command's parser description and what it runs.
data Entry = Entry Command (Parsed -> IO ())

entryWord :: Entry -> String
entryWord (Entry cmd _) = last (words (cmdName cmd))

lookupEntry :: [String] -> Maybe Entry
lookupEntry ws = case ws of
  ["analyze", name] -> find ((== name) . entryWord) analyses
  [name] -> find ((== name) . entryWord) commands
  _ -> Nothing

runEntry :: Entry -> [String] -> IO ()
runEntry (Entry cmd run) args = case parseCommand cmd args of
  Left err -> bad err
  Right ShowHelp -> mapM_ putStrLn (commandHelp cmd)
  Right (Run p) -> run p

-- | The only input file of a one-file command.
theFile :: Parsed -> FilePath
theFile p = case positionals p of
  (f : _) -> f
  [] -> ""

outputOpt :: String -> Opt
outputOpt what = Opt ["--output", "-o"] ["FILE"] what

commands :: [Entry]
commands =
  [ Entry (Command "validate" "<part.coscad|spec.assemble>" (1, Just 1)
      [ Opt ["--json"] [] "print diagnostics as one JSON document (schema coscad.validate/1)"
      , Opt ["--stdin"] [] "read the file's text from stdin (an unsaved editor buffer)"
      , Opt ["--project-stdin"] [] "read every open file of the project as JSON from stdin" ]
      "validate source, mating constraints and hardware without writing anything"
      ["Exit 0 valid (warnings on stderr), 1 the input cannot be read, 2 a design error."])
      $ \p -> do
        let f = theFile p
            json = switch "--json" p
        unless (takeExtension f `elem` [".coscad", ".assemble"]) (bad "validate needs a .coscad or .assemble file")
        when (switch "--stdin" p && switch "--project-stdin" p) (bad "choose --stdin or --project-stdin, not both")
        sources <- if switch "--project-stdin" p
          then getContents' >>= either (\e -> bad e >> return []) return . projectSources
          else if switch "--stdin" p then (\t -> [(f,t)]) <$> getContents' else return []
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
  , Entry (Command "stl" "<part.coscad>" (1, Just 1) [Opt ["--plate"] ["NAME"] "render this top-level solid in its model coordinates", outputOpt "where to write the STL (default: beside the part)"]
      "compile and render one part to STL; prints its volume and bounds" [])
      $ \p -> needExt ".coscad" (theFile p) >> renderPlate stderrEmit (theFile p) (value "--plate" p) (value "--output" p) >>= finish
  -- The usage line is the 2.0.0.0 one, word for word: the release check counts a reworded usage
  -- line as a breaking change, and --3mf and --dxf are additions. Their forms are the first detail lines.
  , Entry (Command "export" "--openscad <part.coscad>" (1, Just 1)
      [ Opt ["--openscad"] [] "write OpenSCAD source (.scad) from a .coscad part"
      , Opt ["--3mf"] [] "write a 3MF archive (.3mf) from a .coscad part or .assemble assembly"
      , Opt ["--dxf"] [] "write a DXF (.dxf) of a flat plate for a CNC router, from a .coscad part"
      , Opt ["--tool"] ["MM"] "(--dxf) bit diameter: list the corners, arcs and holes it cannot cut as drawn"
      , Opt ["--stock"] ["MM"] "(--dxf) sheet thickness: say when the part is not that thick"
      , Opt ["--no-arcs"] [] "(--dxf) keep every curve as the straight facets of the mesh"
      , outputOpt "where to write it (default: beside the input with .scad, .3mf or .dxf)" ]
      "export a part or assembly to another tool's format"
      [ "Also: coscad export --3mf <part.coscad|spec.assemble> [options]"
      , "      coscad export --dxf <plate.coscad> [options]"
      , ""
      , "--openscad writes .scad source for people who continue in OpenSCAD. coscad does not"
      , "need or run OpenSCAD; install it separately only to open the exported file."
      , "--3mf writes a native 3MF package (multi-object with filament/colour metadata for"
      , ".assemble files using part hints such as filament=, colour=, material=, extruder=)."
      , "--dxf writes the plate seen from above, in mm, for a CAM program: layer THROUGH holds"
      , "the outline and through holes, a layer POCKET_<depth> each floor that far below the top."
      , "Inscribed polygons are written as circles and arcs. Every face of the part must be"
      , "horizontal or vertical, with nothing undercut from above; otherwise exit 2." ])
      $ \p -> do
        let scad = switch "--openscad" p
            threemf = switch "--3mf" p
            dxf = switch "--dxf" p
            -- a length in mm given to a --dxf option
            mm name = case value name p of
              Nothing -> pure Nothing
              Just v -> case readFinite v of
                Just d | d > 0 -> pure (Just d)
                _ -> bad ("export: " ++ name ++ " must be a positive number of mm") >> pure Nothing
        when (length (filter id [scad, threemf, dxf]) > 1) (bad "export: choose one of --openscad, --3mf and --dxf")
        unless (scad || threemf || dxf) (bad "export needs a format: --openscad, --3mf or --dxf (see coscad export --help)")
        unless dxf $ case filter (`switch` p) ["--tool", "--stock", "--no-arcs"] of
          name : _ -> bad ("export: " ++ name ++ " goes with --dxf")
          [] -> pure ()
        if scad
          then needExt ".coscad" (theFile p) >> compilePart stderrEmit (theFile p) (value "--output" p) >>= finish
          else if threemf
            then exportThreeMF stderrEmit (theFile p) (value "--output" p) >>= finish
            else do
              needExt ".coscad" (theFile p)
              tool <- mm "--tool"
              stock <- mm "--stock"
              exportDxf stderrEmit (DxfOptions tool stock (not (switch "--no-arcs" p))) (theFile p) (value "--output" p) >>= finish
  , Entry (Command "words" "<part.coscad>" (1, Just 1) [outputOpt "where to write the result (default: stdout)"]
      "print the part in the word (!simple) spelling; the glyph spelling stays equally valid" [])
      $ \p -> do
        let f = theFile p
        needExt ".coscad" f
        src <- readFileUtf8 f
        case renderWords f src of
          Left err -> bad err
          Right txt -> maybe (putStr txt) (\out -> writeFileUtf8 out txt) (value "--output" p)
  , Entry (Command "design" "<spec.assemble>" (1, Just 1) [layoutOpt]
      "design stage: assembled view, packed plate(s) and spec_design.json"
      ["Exit 2 when a part does not fit the plate or the assembly constraints do not close."])
      $ \p -> do
        let f = theFile p
        needExt ".assemble" f
        layout <- layoutOf "design" p
        processAssemble stderrEmit layout f >>= finish
  , Entry (Command "next" "<spec.assemble>" (1, Just 1)
      [ Opt ["--strict"] [] "exit 2 when any part has a printability warning"
      , layoutOpt
      , Opt ["--output", "-o"] ["BASE"] "write BASE_manifest.json, BASE_bedN.stl and BASE_next_*.stl instead of beside the assembly" ]
      "manufacturing: orient parts, pack beds, write bedN.stl and spec_manifest.json" [])
      $ \p -> do
        let f = theFile p
        needExt ".assemble" f
        layout <- layoutOf "next" p
        processNext stderrEmit NextOptions {nextLayout = layout, nextStrict = switch "--strict" p, nextOutput = value "--output" p} f >>= finish
  , Entry (Command "plan" "<spec.assemble>" (1, Just 1) [Opt ["--png"] [] "also render one PNG per step"]
      "build instructions: ordered steps, preload sheet, bill of materials" [])
      $ \p -> needExt ".assemble" (theFile p) >> processPlan stderrEmit (switch "--png" p) (theFile p) >>= finish
  , Entry (Command "site" "<dir> <spec.assemble>..." (2, Nothing)
      [Opt ["--index"] [] "rewrite <dir>/index.html from each named build's build.json, without planning"]
      "static phone-friendly site of build plans with step images and search"
      ["With --index the arguments are <dir> <build-name>... instead of .assemble files."])
      $ \p -> case positionals p of
        (dir : rest)
          | switch "--index" p -> processSiteIndex dir rest >>= finish
          | otherwise -> mapM_ (needExt ".assemble") rest >> processSite stderrEmit dir rest >>= finish
        [] -> bad "site takes an output directory and one or more .assemble files"
  , Entry (Command "calibrate" "<times.json>" (1, Just 1) []
      "fit the plan cost weights to timed builds (seconds)" ["See docs/2026-10-29-PLAN-EASE.md for the input."])
      $ \p -> needExt ".json" (theFile p) >> runCalibrate (theFile p) >>= finish
  , Entry (Command "instances" "<model.assemble>" (1, Just 1) [outputOpt "write the JSON here instead of stdout"]
      "resolved physical leaves and their transforms, as JSON" [])
      $ \p -> do
        let f = theFile p
        needExt ".assemble" f
        snapshot <- loadInstances stderrEmit f
        case snapshot of
          Left e -> finish (Left e)
          Right snap -> case value "--output" p of
            Nothing -> putStrLn (encodePretty (instancesJson snap))
            Just target -> runCommand (do
              protectInputs (map fst (isSources snap)) target
              writeFileUtf8Atomic target (encodePretty (instancesJson snap) ++ "\n")) >>= finish
  , Entry (Command "stress" "<part.coscad|model.assemble>" (1, Just 1)
      [ outputOpt "where to write the JSON report"
      , Opt ["--full"] [] "(.coscad) include every node and cell in the report"
      , Opt ["--view"] [] "(.coscad) also write REPORT.html, REPORT-field.json and one REPORT-CASE.png per load case"
      , Opt ["--thermal"] ["REPORT"] "(.coscad) transfer a matching thermal --full report"
      , Opt ["--ref-temp"] ["C"] "stress-free temperature in C, required with --thermal"
      , Opt ["--bonded"] ["FILE"] "(.assemble, required) the bonded analysis JSON"
      , Opt ["--preview"] [] "(.assemble) show the bonded regions instead of solving" ]
      "stress and deflection; the input's file type chooses the analysis"
      [ "A .coscad part is solved under its own support/load lines; exit 2 when the"
      , "requested safety factor is not met. A .assemble model needs --bonded FILE and"
      , "runs the experimental bonded assembly FEA." ])
      $ \p -> do
        let f = theFile p
            out = value "--output" p
        case takeExtension f of
          ".coscad" -> do
            when (switch "--bonded" p || switch "--preview" p)
              (bad "stress: --bonded and --preview apply to a .assemble model, not a .coscad part")
            processStressCoupled (value "--thermal" p) (value "--ref-temp" p) stderrEmit (switch "--full" p) (switch "--view" p) f out >>= finish
          ".assemble" -> do
            when (switch "--thermal" p || switch "--ref-temp" p)
              (bad "stress: thermal coupling applies only to a .coscad part")
            when (switch "--full" p || switch "--view" p)
              (bad "stress: --full and --view apply to a .coscad part, not a .assemble model")
            config <- maybe (bad "stress: a .assemble model needs --bonded analysis.json" >> return "") return (value "--bonded" p)
            (if switch "--preview" p then processAssemblyRegions else processAssemblyStress) stderrEmit f config out >>= finish
          _ -> bad ("stress needs a .coscad part or a .assemble model, got " ++ f)
  , Entry (Command "thermal" "<part.coscad>" (1, Just 1)
      [ outputOpt "where to write the JSON report"
      , Opt ["--full"] [] "include the temperature at every corner of the mesh in the report"
      , Opt ["--view"] [] "also write REPORT.html, REPORT-field.json and REPORT.png" ]
      "temperatures from heat conduction, steady or stepped in time"
      [ "A .coscad part is solved under its own hold/heat/convect lines. With"
      , "`thermal time=SECONDS` the part is stepped from a uniform start instead."
      , "Exit 2 when the hottest point is over the limit (the material's softening"
      , "temperature unless the model gives limit=)." ])
      $ \p -> needExt ".coscad" (theFile p) >> processThermalView stderrEmit (switch "--full" p) (switch "--view" p) (theFile p) (value "--output" p) >>= finish
  , Entry (Command "run" "<study.analysis>" (1, Just 1)
      [outputOpt "study report JSON", Opt ["--view"] [] "write an interactive motion animation"]
      "evaluate fit bands or run a driven mechanism study"
      ["Use mechanism FILE.kinematics for motion or model FILE.assemble for fits."])
      $ \p -> needExt ".analysis" (theFile p) >> processMotion stderrEmit (switch "--view" p) (theFile p) (value "--output" p) >>= finish
  , Entry (Command "motion" "<spec.assemble>" (1, Just 1)
      [outputOpt "motion report JSON", Opt ["--view"] [] "write an interactive HTML animation"]
      "sweep a named hinge or slide, measure gaps and calculate driving effort"
      ["Exit 2 for collisions or joint limits. Closure or tangent failures exit 1."])
      $ \p -> needExt ".assemble" (theFile p) >> processMotion stderrEmit (switch "--view" p) (theFile p) (value "--output" p) >>= finish
  , Entry (Command "check" "<spec.assemble>" (1, Just 1) [Opt ["--keep-temp"] [] "keep the temporary meshes for inspection"]
      "interference and clearance check on the real meshes"
      ["Exit 2 when parts overlap."])
      $ \p -> needExt ".assemble" (theFile p) >> processCheck stderrEmit defaultCheckOptions {checkKeepTemp = switch "--keep-temp" p} (theFile p) >>= finish
  , Entry (Command "doctor" "" (0, Just 0) []
      "report the linked kernel, the image renderer and optional tools, and run a native round trip"
      ["Exit 1 only when the native round trip disagrees; optional tools never fail doctor."])
      $ \_ -> runDoctor >>= finish
  , Entry (Command "capabilities" "" (0, Just 0) [Opt ["--json"] [] "JSON output (the only format)"]
      "build features and materials for tools, as JSON (schema coscad.capabilities/1)" [])
      $ \_ -> putStrLn capabilitiesJson
  ]
  where
    layoutOpt = Opt ["--layout"] ["NAME"] ("bed arrangement: " ++ intercalate ", " layoutNames ++ " (default: the file's plate ... layout=, else shelf)")

-- | The domain analyses, grouped under @coscad analyze@ in 2.0 so that the
-- top level lists the CAD pipeline and the specialist reports sit together.
analyses :: [Entry]
analyses =
  [ Entry (analysis "gears" "<mesh.json>" []
      "gear mesh sweep on the real meshes: interference, gap, backlash, contact pairs, optional Lewis tooth stress"
      ["Exit 2 unless the verdict is ok."])
      $ \p -> let f = theFile p in reportCommand f (value "--output" p) (processGears f) $ \report -> do
        case lookupKey "notices" report of
          Just (JArray ls) -> mapM_ (hPutStrLn stderr . ("Note: " ++)) [ l | JString l <- ls ]
          _ -> pure ()
        case lookupKey "verdict" report >>= asString of
          Just "ok" -> pure ()
          v -> hPutStrLn stderr ("Error: gears: " ++ fromMaybe "no verdict" v) >> exitWith (ExitFailure 2)
  , Entry (analysis "belt" "<drive.json>" []
      "toothed belt drive by arithmetic: path, teeth in mesh, tensioner range, span tensions, tooth hold"
      ["Exit 2 on warnings."])
      $ \p -> let f = theFile p in reportCommand f (value "--output" p) (processBelt f) $ \report -> do
        let texts k = case lookupKey k report of
              Just (JArray ls) -> [ l | JString l <- ls ]
              _ -> []
        mapM_ (hPutStrLn stderr . ("Note: " ++)) (texts "notices")
        mapM_ (hPutStrLn stderr . ("Warning: " ++)) (texts "warnings")
        case lookupKey "verdict" report >>= asString of
          Just "ok" -> pure ()
          _ -> hPutStrLn stderr ("Error: belt: " ++ show (length (texts "warnings")) ++ " warning(s)") >> exitWith (ExitFailure 2)
  , Entry (analysis "float" "<part.coscad|float.json>" []
      "static hydrostatics: draft, trim, righting-arm curve over heel, downflooding" [])
      $ \p -> let f = theFile p in reportCommand f (value "--output" p) (processFloat f) (const (pure ()))
  , Entry (analysis "flight" "<flight.json>" []
      "vortex-lattice flight model: lift slope, neutral point, static margin, trim speed, induced drag, glide ratio"
      ["Exit 2 unless the verdict is ok."])
      $ \p -> let f = theFile p in reportCommand f (value "--output" p) (processFlight f) $ \report ->
        case lookupKey "verdict" report >>= asString of
          Just "ok" -> pure ()
          v -> hPutStrLn stderr ("Error: flight: " ++ fromMaybe "no verdict" v) >> exitWith (ExitFailure 2)
  , Entry (analysis "mass" "<part.coscad|components.json>"
      [Opt ["--density"] ["G_PER_CM3"] "material density for a .coscad solid; without it mass_g is null"]
      "solid geometry or explicit component mass and centre of mass" [])
      $ \p -> do
        let f = theFile p
        density <- case value "--density" p of
          Nothing -> pure Nothing
          Just v -> case readFinite v of
            Just d | d > 0 -> pure (Just d)
            _ -> bad "analyze mass: --density must be a positive number of g/cm3" >> pure Nothing
        reportCommand f (value "--output" p) (processMass f density) (const (pure ()))
  , Entry (analysis "printcheck" "<part.coscad|mesh.stl>"
      [ Opt ["--gcode"] ["FILE"] "add the sliced plate's brim and supports from this G-code"
      , Opt ["--at"] ["X", "Y"] "where the mesh origin sits on the plate, in mm (needs --gcode)" ]
      "a mesh in print position: bed contact, first-millimetre growth, tip index and overhang by angle"
      ["Reports flags with what could be done; there is no verdict."])
      $ \p -> do
        let f = theFile p
            gfile = value "--gcode" p
            real t = case reads t :: [(Double, String)] of
              [(v, "")] -> Just v
              _ -> Nothing
        at <- case values "--at" p of
          Nothing -> pure (0, 0)
          Just [x, y] | Just vx <- real x, Just vy <- real y, gfile /= Nothing -> pure (vx, vy)
          Just _ -> bad "analyze printcheck: --at takes two numbers and needs --gcode" >> pure (0, 0)
        reportCommand f (value "--output" p) (processPrintCheckWith (fmap (\g -> (g, at)) gfile) f) $ \report ->
          case lookupKey "summary" report of
            Just (JArray ls) -> mapM_ (hPutStrLn stderr) [ l | JString l <- ls ]
            _ -> pure ()
  ]
  where
    analysis name synopsis opts summary details =
      Command ("analyze " ++ name) synopsis (1, Just 1) (opts ++ [outputOpt "write the JSON report here instead of stdout"]) summary details

analyzeHelp :: Handle -> IO ()
analyzeHelp h = mapM_ (hPutStrLn h) $
  [ "Usage: coscad analyze <analysis> <input> [options]"
  , ""
  , "  read-only domain analyses that print a JSON report (or write it with -o)"
  , ""
  , "Analyses:" ]
  ++ [ "  " ++ entryWord e ++ replicate (12 - length (entryWord e)) ' ' ++ cmdSummary c | e@(Entry c _) <- analyses ]
  ++ [ "", "coscad analyze <analysis> --help shows each one's input and options." ]

-- | The JSON tools read to learn what this build can do.
--
-- @default_backend@ and @backends@ are kept, constant at @native@, even
-- though @--backend@ is gone in 2.0: the 0.7.x VS Code extension rejects a
-- capabilities document whose @backends@ is not an array, and would then
-- silently disable stress and image commands for anyone who updates the
-- compiler before the VSIX. Keeping two constant fields costs nothing and
-- keeps the schema at coscad.capabilities/1 (no field was removed).
capabilitiesJson :: String
capabilitiesJson = encode (jobj
  [("schema",JString "coscad.capabilities/1"), ("version",JString (showVersion version))
  ,("default_backend",JString backendName)
  ,("backends",JArray [JString backendName])
  ,("features",JArray (map JString ["validate-json", "project-buffers", "stress", "stress-view", "thermal", "motion", "thermal-view", "stress-thermal", "assembly-bonded-stress", "instances", "mass", "printcheck", "gears", "belt", "float", "flight", "stl", "named-plate", "check", "next", "plan", "image-backends", "native-images", "openscad-retired", "plan-geometry", "plan-joints", "calibrate", "functions", "repeat", "let", "shape-defs", "sweep", "sections", "in-frame", "edge-chamfer", "design-command", "export-openscad", "export-3mf", "export-dxf", "analyze-group", "command-help"]))
  ,("materials",JArray [jobj [("name",JString (matName m)),("young_mpa",JNumber (matYoungMPa m))]
      | m <- materialTable])])

layoutOf :: String -> Parsed -> IO (Maybe Layout)
layoutOf command p = case value "--layout" p of
  Nothing -> return Nothing
  Just name -> case parseLayout name of
    Right l -> return (Just l)
    Left e -> bad (command ++ ": " ++ e) >> return Nothing

-- | A command's outcome: nothing to do on success; on failure print its
-- lines to stderr and exit with its status (1 could not run, 2 design).
finish :: Either Failure () -> IO ()
finish r = case r of
  Right () -> return ()
  Left (Failure code ls) -> mapM_ (hPutStrLn stderr) ls >> exitWith (if code == 0 then ExitFailure 1 else ExitFailure code)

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
    ([ "coscad " ++ showVersion version ++ " - glyph/word CAD language -> native geometry -> STL, beds, plans, stress"
     , ""
     , "Usage: coscad <command> [arguments] [options]"
     , ""
     , "Commands:" ]
     ++ [ line (cmdName c ++ " " ++ cmdSynopsis c) (cmdSummary c) | Entry c _ <- commands ]
     ++ [ line "analyze <analysis> <input>" ("domain reports: " ++ intercalate ", " (map entryWord analyses)) ]
     ++ [ line "--version | --help" "" ]
     ++
     [ ""
     , "coscad <command> --help (or coscad help <command>) shows a command's options."
     , "Options take --flag VALUE or --flag=VALUE and may come before or after the files."
     , ""
     , "Geometry is always native (CoScad tessellation + the pinned Manifold kernel); OpenSCAD and"
     , "BOSL2 are not used. 'coscad export --openscad' writes .scad without needing OpenSCAD."
     , ""
     , "Exit status: 0 ok; 1 could not run (usage, missing file, syntax/geometry error, kernel"
     , "failure, unknown instance or frame); 2 the design has a problem (plan/validate design errors,"
     , "check overlaps, next --strict printability warnings, a part that does not fit the plate (design, next),"
     , "and for every command that loads an assembly: constraint loops that do not"
     , "close, parts no fixed root reaches, an instance fixed twice)."
     , "Diagnostics go to stderr as `Error: file:line:col: reason`, optionally followed by an excerpt."
     , ""
     , "Language (one definition per line; `main` is rendered; // comments). Glyphs and words are equal spellings:"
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
     , "  thermal      hold bot 60 | heat top 2 | heat @chip 2 | heat everywhere 3 | convect everywhere 10 25"
     , "               thermal material=petg cell=1 limit=70   thermal time=600 steps=60 start=25"
     , "               case NAME starts a load case: the load lines after it are solved as one case, all cases in one run"
     , ""
     , "Manual: man coscad   Reference: docs/REFERENCE.md   https://hyperswine.github.io/coscad"
     ])
  where
    line l r = "  " ++ l ++ (if null r then "" else replicate (max 2 (40 - length l)) ' ' ++ r)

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
