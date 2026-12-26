-- | `coscad thermal`: read a part and its hold/heat/convect lines, solve,
-- write the JSON report atomically and print the summary. With `view`, also
-- write `REPORT.html`, `REPORT-field.json` and `REPORT.png` beside the report.
-- Exit 2 when the hottest point is over the limit.
module Coscad.Thermal.Command (processThermal, processThermalView) where

import Codec.Picture (writePng)
import Control.Exception (bracket)
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Numeric (showFFloat)
import Coscad.Backend (backendName, renderShape)
import Coscad.Geometry (anchorWarnings, formatAnchorWarning)
import Coscad.IO (scratchDir, writeFileUtf8, writeFileUtf8Atomic)
import Coscad.Json (encode, encodePretty)
import Coscad.Parser (parseProgramThermal)
import Coscad.Report (Emit, Diag (..), Failure, abort, designFailures, inputFailure, runCommand)
import Coscad.Stress.Field (thermalFieldJson, thermalPicture)
import Coscad.Stress.View (viewHtml)
import Coscad.Thermal.Part
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, removeDirectoryRecursive)
import System.FilePath (dropExtension, takeDirectory, takeExtension, (</>))

processThermal :: Emit -> Bool -> FilePath -> Maybe FilePath -> IO (Either Failure ())
processThermal emit full = processThermalView emit full False

-- | As `processThermal`; with `view`, also write, beside the report, the
-- surface field (`NAME-field.json`), a page that shows it (`NAME.html`) and
-- a headless picture (`NAME.png`). They are written after the report is
-- published and before the limit verdict, so an over-limit part still gets them.
processThermalView :: Emit -> Bool -> Bool -> FilePath -> Maybe FilePath -> IO (Either Failure ())
processThermalView emit full view input out = runCommand $ do
  exists <- doesFileExist input
  if exists then return () else die ("file not found: " ++ input)
  if takeExtension input == ".coscad" then return () else die ("thermal needs a .coscad part, got " ++ input)
  sourceBytes <- BS.readFile input
  src <- either (die . ("invalid UTF-8: " ++) . show) (return . Text.unpack) (Text.decodeUtf8' sourceBytes)
  (shape, thermal) <- case parseProgramThermal input src of
    Left err -> die err
    Right (_, shape, _, thermal, _) -> return (shape, thermal)
  mapM_ (emit . Warning . formatAnchorWarning input) (anchorWarnings shape)
  setup <- either die return (thermalSetupFrom thermal)
  let jsonF = maybe (dropExtension input ++ "_thermal.json") id out
  sourcePath <- canonicalizePath input
  createDirectoryIfMissing True (takeDirectory jsonF)
  outputPath <- canonicalizePath jsonF
  if sourcePath == outputPath then die "thermal: report path must not overwrite the source" else return ()
  -- The mesh is only an intermediate here; it lives in a scratch folder.
  (report, surface) <- bracket (scratchDir "thermal") removeDirectoryRecursive $ \dir -> do
    tris <- renderShape (dir </> "model.scad") (dir </> "mesh.stl") shape >>= either die return
    either die return (analyseThermalSurface thermal setup shape tris)
  writeFileUtf8Atomic jsonF (encodePretty (thermalJson full input backendName report) ++ "\n")
  mapM_ putStrLn (thermalSummary report)
  putStrLn ("Wrote " ++ jsonF)
  if not view then return () else do
    field <- either die (return . encode) (thermalFieldJson input report surface)
    let base = dropExtension jsonF
        fmt x = showFFloat (Just (if abs x >= 100 then 0 else if abs x >= 10 then 1 else 2)) x ""
    writeFileUtf8 (base ++ "-field.json") (field ++ "\n")
    writeFileUtf8 (base ++ ".html") (viewHtml field)
    putStrLn ("Wrote " ++ base ++ ".html (open it in a browser) and " ++ base ++ "-field.json")
    let png = base ++ ".png"
    case thermalPicture report surface of
      Left e -> die ("thermal: picture " ++ png ++ ": " ++ e)
      Right (image, tMin, tMax) -> do
        writePng png image
        putStrLn ("Wrote " ++ png ++ " (colours " ++ fmt tMin ++ " to " ++ fmt tMax ++ " C)")
  if thermalPasses report then return () else
    abort (designFailures [ input ++ ": the hottest point is over the limit of " ++ maybe "" show (limitOf (rpSetup report)) ++ " C" ])
  where
    die :: String -> IO a
    die = abort . inputFailure
