-- | Analyse before publishing. A stable JSON report references immutable
-- generation files; replacing that one JSON file is the publication point.
module Coscad.Stress.Command (processStress, processStressView) where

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
import Coscad.Json (JValue (..), encode, encodePretty)
import Coscad.Stress.Field (casePicture, fieldJson)
import Coscad.Stress.View (viewHtml)
import Coscad.Parser (parseProgramFull)
import Coscad.Report (Emit, Diag (..), Failure, abort, designFailures, inputFailure, runCommand)
import Coscad.Stress.Part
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
processStressView emit full view input out = runCommand $ do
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
      reports <- either die return (analyseCases analysis setup shape tris)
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
            JObject fields -> JObject (fields ++ [("artifacts",provenance)])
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
