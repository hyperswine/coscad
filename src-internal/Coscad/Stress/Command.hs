-- | Analyse before publishing. A stable JSON report references immutable
-- generation files; replacing that one JSON file is the publication point.
module Coscad.Stress.Command (processStress, processStressView, processStressCoupled) where

import Control.Exception (mask, onException, try, throwIO)
import qualified Crypto.Hash.SHA256 as SHA256
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Numeric (showHex)
import Coscad.Backend (backendName, renderShape)
import Coscad.Geometry (anchorWarnings, formatAnchorWarning)
import Coscad.IO (writeFileUtf8)
import Codec.Picture (writePng)
import Coscad.Json (JValue (..), encode, encodePretty, decode, lookupKey)
import Coscad.Stress.Field (casePicture, fieldJson)
import Coscad.Stress.View (viewHtml)
import Coscad.Parser (parseProgramFull)
import Coscad.Report (Emit, Diag (..), Failure, abort, designFailures, inputFailure, runCommand)
import Coscad.Stress.Part
import Coscad.Stress.Material (matName)
import Coscad.Thermal.Transfer (expansionCoefficient)
import Text.Read (readMaybe)
import System.Directory (createDirectory, createDirectoryIfMissing, doesFileExist,
                         canonicalizePath, removeDirectoryRecursive, renameFile)
import System.FilePath (dropExtension, takeDirectory, takeExtension, takeFileName, (</>))
import System.IO.Error (isAlreadyExistsError)

processStress :: Emit -> Bool -> FilePath -> Maybe FilePath -> IO (Either Failure ())
processStress emit full = processStressView emit full False

-- | As `processStress`; with `view`, also write, beside the report, the
-- surface field (`NAME-field.json`), a page that shows it (`NAME.html`) and
-- one picture per load case (`NAME-CASE.png`, or `NAME.png` for a part
-- without cases). They are written after the report is published and before
-- the safety verdict, so a part that misses its safety factor still gets them.
processStressView :: Emit -> Bool -> Bool -> FilePath -> Maybe FilePath -> IO (Either Failure ())
processStressView = processStressCoupled Nothing Nothing

processStressCoupled :: Maybe FilePath -> Maybe String -> Emit -> Bool -> Bool -> FilePath -> Maybe FilePath -> IO (Either Failure ())
processStressCoupled fieldPath reference emit full view input out = runCommand $ do
  exists <- doesFileExist input
  if exists then return () else die ("file not found: " ++ input)
  if takeExtension input == ".coscad" then return () else die ("expected a .coscad file, got " ++ input)
  -- One byte snapshot supplies both the parser and provenance; a concurrent
  -- edit of the input cannot make the saved source/hash describe another run.
  sourceBytes <- BS.readFile input
  src <- either (die . ("invalid UTF-8: " ++) . show) (return . Text.unpack) (Text.decodeUtf8' sourceBytes)
  (shape, analysis) <- case parseProgramFull input src of
    Left err -> die err
    Right (_, shape, analysis, _) -> return (shape, analysis)
  mapM_ (emit . Warning . formatAnchorWarning input) (anchorWarnings shape)
  setup <- either die return (setupFrom analysis)
  let jsonF = maybe (dropExtension input ++ "_stress.json") id out
  sourcePath <- canonicalizePath input
  outputPath <- canonicalizePath jsonF
  if sourcePath == outputPath then die "stress: report path must not overwrite the source" else return ()
  (coupling,metadata,thermalOverLimit) <- case (fieldPath,reference >>= readMaybe) of
    (Nothing,Nothing) | reference == Nothing -> pure (Nothing,[],False)
    (Just path,Just ref) -> do
      existsReport <- doesFileExist path
      if existsReport then pure () else die ("stress: thermal report missing: " ++ path)
      reportPath <- canonicalizePath path
      if reportPath == outputPath then die "stress: output would overwrite the thermal report" else pure ()
      bytes <- BS.readFile path
      text <- either (die . show) (pure . Text.unpack) (Text.decodeUtf8' bytes)
      field <- either (die . ("stress: invalid thermal JSON: " ++)) pure (decode text)
      alpha <- either die pure (expansionCoefficient (matName (suMaterial setup)))
      -- The thermal report says pass when it judged no limit at all (a
      -- material with no softening temperature and no limit=). Carry a
      -- verdict over only when a limit temperature was judged.
      let judged = case lookupKey "limit" field >>= lookupKey "temperature_c" of
            Just (JNumber _) -> True
            _ -> False
          limitPass = if judged then lookupKey "limit" field >>= lookupKey "pass" else Nothing
          overLimit = limitPass == Just (JBool False)
          info = JObject [("source",JString path), ("sha256",JString (digest bytes)),
                          ("reference_c",JNumber ref), ("linear_expansion_per_k",JNumber alpha),
                          ("field",JString "final"), ("interpolation",JString "Hex8 at Hex20 Gauss points"),
                          ("thermal_limit_pass",maybe JNull id limitPass)]
      if overLimit
        then emit (Warning (input ++ ": thermal report '" ++ path ++ "' exceeded its temperature limit; constant room-temperature stiffness is unreliable near or above softening"))
        else pure ()
      pure (Just (field,ref),[("thermal",info)],overLimit)
    _ -> die "stress: supply --thermal REPORT and --ref-temp C together with a numeric stress-free temperature"
  createDirectoryIfMissing True (takeDirectory jsonF)
  -- Deferred async exceptions cannot remove a generation after the report
  -- starts referencing it. Before publication, failures clean up only this run.
  (reports, stlF) <- mask $ \restore -> do
    dir <- generationDir jsonF
    let cleanup = removeDirectoryRecursive dir
        stlF = dir </> "mesh.stl"
        scadF = dir </> "model.scad"
        sourceF = dir </> "source.coscad"
        tempReport = dir </> "report.tmp"
        relative path = takeFileName dir </> takeFileName path
        artifact path bytes = JObject [("path",JString (relative path)),("sha256",JString (digest bytes))]
    reports <- restore (do
      tris <- renderShape scadF stlF shape >>= either die return
      solved <- either die return (analyseThermalCases coupling analysis setup shape tris)
      let annotate r = r { srNotes = srNotes r ++
            ["Final temperature field only. Constant isotropic expansion and stiffness. Check the thermal limit separately before trusting stress near softening."] ++
            ["Thermal report exceeded its temperature limit; constant room-temperature stiffness is unreliable near or above softening." | thermalOverLimit] ++
            ["Unrestrained expansion. Displacements are relative to six constraints removing rigid motion." | null (srSupports r)] }
          reports = case coupling of
            Nothing -> solved
            Just _ -> [(name,annotate r) | (name,r) <- solved]
      BS.writeFile sourceF sourceBytes
      meshBytes <- BS.readFile stlF
      scadBytes <- BS.readFile scadF
      let provenance = JObject [("source",artifact sourceF sourceBytes),
                                ("mesh",artifact stlF meshBytes),("scad",artifact scadF scadBytes)]
          -- A part without `case` lines keeps the single-report schema.
          body = case reports of
            [(Nothing, report)] -> reportJson full input backendName report
            _ -> casesJson full input backendName [ (maybe "" id name, report) | (name, report) <- reports ]
          result = case body of
            JObject fields -> JObject (fields ++ metadata ++ [("artifacts",provenance)])
            other -> other
      writeFileUtf8 tempReport (encodePretty result)
      return reports) `onException` cleanup
    renameFile tempReport jsonF `onException` cleanup
    return (reports, stlF)
  let caseLabel name = maybe "" (\n -> "case " ++ n ++ ": ") name
  mapM_ (\(name, report) -> do
           maybe (return ()) (\n -> putStrLn ("case " ++ n)) name
           mapM_ putStrLn (reportSummary report)) reports
  putStrLn ("Wrote " ++ jsonF ++ " (mesh analysed: " ++ stlF ++ ")")
  if not view then return () else do
    let base = dropExtension jsonF
        named = [ (maybe "" id name, report) | (name, report) <- reports ]
        field = encode (fieldJson input named)
    writeFileUtf8 (base ++ "-field.json") (field ++ "\n")
    writeFileUtf8 (base ++ ".html") (viewHtml field)
    putStrLn ("Wrote " ++ base ++ ".html (open it in a browser) and " ++ base ++ "-field.json")
    mapM_ (\(name, report) -> do
             let png = base ++ (if null name then "" else "-" ++ name) ++ ".png"
             case casePicture report of
               Left e -> die ("stress: picture " ++ png ++ ": " ++ e)
               Right (image, top, factor) -> do
                 writePng png image
                 putStrLn ("Wrote " ++ png ++ " (colours 0 to " ++ show (fromIntegral (round (top * 100) :: Integer) / 100 :: Double)
                           ++ " MPa of corner-mean von Mises; shape exaggerated x" ++ show (round factor :: Integer) ++ ")")) named
  case [ input ++ ": " ++ caseLabel name ++ "safety factor " ++ show (minimum [srSafetyInPlane report, srSafetyAcross report]) ++ " is below the requested " ++ show (suSafety (srSetup report))
       | (name, report) <- reports, not (passes report) ] of
    [] -> return ()
    failures -> abort (designFailures failures)
  where
    die :: String -> IO a
    die = abort . inputFailure

-- Atomic mkdir claims a generation even with concurrent runs. Existing
-- generations remain immutable for readers holding an older report.
generationDir :: FilePath -> IO FilePath
generationDir report = go (1 :: Int)
  where
    go n = do
      let path = report ++ ".assets-" ++ show n
      result <- try (createDirectory path)
      case result of
        Right () -> return path
        Left e | isAlreadyExistsError e && n < 100000 -> go (n+1)
        Left e -> throwIO e

digest :: BS.ByteString -> String
digest = concatMap hex . BS.unpack . SHA256.hash
  where hex x = let s = showHex x "" in replicate (2-length s) '0' ++ s
