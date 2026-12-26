-- | `coscad thermal`: read a part and its hold/heat/convect lines, solve,
-- write the JSON report atomically and print the summary. Exit 2 when the
-- hottest point is over the limit.
module Coscad.Thermal.Command (processThermal) where

import Control.Exception (bracket)
import qualified Data.ByteString as BS
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Coscad.Backend (backendName, renderShape)
import Coscad.Geometry (anchorWarnings, formatAnchorWarning)
import Coscad.IO (scratchDir, writeFileUtf8Atomic)
import Coscad.Json (encodePretty)
import Coscad.Parser (parseProgramThermal)
import Coscad.Report (Emit, Diag (..), Failure, abort, designFailures, inputFailure, runCommand)
import Coscad.Thermal.Part
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, removeDirectoryRecursive)
import System.FilePath (dropExtension, takeDirectory, takeExtension, (</>))

processThermal :: Emit -> Bool -> FilePath -> Maybe FilePath -> IO (Either Failure ())
processThermal emit full input out = runCommand $ do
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
  report <- bracket (scratchDir "thermal") removeDirectoryRecursive $ \dir -> do
    tris <- renderShape (dir </> "model.scad") (dir </> "mesh.stl") shape >>= either die return
    either die return (analyseThermal thermal setup shape tris)
  writeFileUtf8Atomic jsonF (encodePretty (thermalJson full input backendName report) ++ "\n")
  mapM_ putStrLn (thermalSummary report)
  putStrLn ("Wrote " ++ jsonF)
  if thermalPasses report then return () else
    abort (designFailures [ input ++ ": the hottest point is over the limit of " ++ maybe "" show (limitOf (rpSetup report)) ++ " C" ])
  where
    die :: String -> IO a
    die = abort . inputFailure
