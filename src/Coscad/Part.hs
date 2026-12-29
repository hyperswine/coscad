-- | Single-part commands: `coscad export --openscad part.coscad` (to .scad) and
-- `coscad stl part.coscad` (to .stl, with the numbers a human would
-- otherwise check by hand).
module Coscad.Part (compilePart, renderPart, renderPlate, scadPathFor) where

import Coscad.Backend (renderShape)
import Coscad.Codegen (renderScad)
import Coscad.Geometry (anchorWarnings, formatAnchorWarning)
import Coscad.IO (readFileUtf8, writeFileUtf8)
import Coscad.Mesh (doubledSheetWarnings, meshBounds, meshVolume)
import Coscad.Parser (parseProgramFull)
import Coscad.Dim (Dim (D2), dimOf)
import Coscad.Report (Emit, Diag (..), Failure, abort, inputFailure, runCommand)
import Coscad.Shape (Shape)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (replaceExtension, takeDirectory, takeExtension, (</>), (<.>))
import Text.Printf (printf)

scadPathFor :: FilePath -> Maybe FilePath -> FilePath
scadPathFor input out = maybe (replaceExtension input ".scad") id out

die' :: String -> IO a
die' = abort . inputFailure

loadPart :: Emit -> FilePath -> Maybe String -> IO Shape
loadPart emit input selected = do
  exists <- doesFileExist input
  if not exists then die' ("file not found: " ++ input) else return ()
  if takeExtension input /= ".coscad" then die' ("expected a .coscad file, got " ++ input) else return ()
  src <- readFileUtf8 input
  case parseProgramFull input src of
    Left err -> die' err
    Right (_, mainShape, _, defs) -> do
      shape <- case selected of
        Nothing -> pure mainShape
        Just name -> case lookup name defs of
          Nothing -> die' (input ++ ": no plate binding named " ++ show name)
          Just (Left _) -> die' (input ++ ": plate " ++ show name ++ " is a number")
          Just (Right solid) -> case dimOf solid of
            Left err -> die' err
            Right D2 -> die' (input ++ ": plate " ++ show name ++ " is a 2D profile")
            Right _ -> pure solid
      mapM_ (emit . Warning . formatAnchorWarning input) (anchorWarnings shape)
      return shape

-- | .coscad -> .scad
compilePart :: Emit -> FilePath -> Maybe FilePath -> IO (Either Failure ())
compilePart emit input out = runCommand $ do
  shape <- loadPart emit input Nothing
  let scadF = scadPathFor input out
  createDirectoryIfMissing True (takeDirectory scadF)
  writeFileUtf8 scadF (renderScad shape)
  putStrLn ("Wrote " ++ scadF)

-- | .coscad -> .scad -> .stl, printing triangle count, volume, and bounds.
renderPart :: Emit -> FilePath -> Maybe FilePath -> IO (Either Failure ())
renderPart emit input = renderPlate emit input Nothing

-- | Render a named top-level solid in its model coordinates.
renderPlate :: Emit -> FilePath -> Maybe String -> Maybe FilePath -> IO (Either Failure ())
renderPlate emit input selected out = runCommand $ do
  shape <- loadPart emit input selected
  let defaultPath = maybe (replaceExtension input ".stl") (\name -> takeDirectory input </> name <.> "stl") selected
      stlF = maybe defaultPath id out
      scadF = replaceExtension stlF ".scad"
  createDirectoryIfMissing True (takeDirectory stlF)
  r <- renderShape scadF stlF shape
  case r of
    Left err -> die' err
    Right tris -> do
      let ((x0, y0, z0), (x1, y1, z1)) = meshBounds tris
      putStrLn ("Wrote " ++ scadF)
      printf "Wrote %s: %d triangles, volume %.3f mm^3, bounds [%.2f %.2f %.2f] .. [%.2f %.2f %.2f]\n"
        stlF (length tris) (meshVolume tris) x0 y0 z0 x1 y1 z1
      mapM_ (emit . Warning) (doubledSheetWarnings tris)
