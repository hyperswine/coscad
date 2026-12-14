-- | `coscad doctor`: is this binary able to run the whole pipeline? Reports
-- the linked geometry kernel and the image renderer, then runs one boolean
-- part through the native geometry path against its known volume. Since 1.6.0.0 nothing external is needed:
-- no OpenSCAD, no BOSL2, no display. Exit 1 if a round trip disagrees.
--
-- It also reports OpenSCAD as an optional tool (see 'openscadLine'), which
-- never affects the exit status.
module Coscad.Doctor (runDoctor, openscadLine) where

import Coscad.Backend (backendName, nativeCSGMesh)
import Coscad.Manifold (manifoldKernelVersion)
import Coscad.Mesh (Tri, meshVolume)
import Coscad.Parser (parseProgramNamed)
import Coscad.Report (Failure (..))
import Data.Version (showVersion)
import Paths_coscad (version)
import System.Directory (doesFileExist, executable, findExecutable, getPermissions)
import System.Environment (lookupEnv)
import System.Info (os)
import Text.Printf (printf)

runDoctor :: IO (Either Failure ())
runDoctor = do
  putStrLn ("coscad " ++ showVersion version)
  putStrLn ("geometry    " ++ backendName ++ "   CoScad tessellation + Manifold " ++ maybe "?" id manifoldKernelVersion
            ++ " kernel, linked statically (pinned by native-kernel.lock.json, with CrossSection)")
  putStrLn "images      native   built-in CPU renderer for plan --png and site (no display or GPU needed)"
  putStrLn "external    none     OpenSCAD and BOSL2 are not used by any command"
  setting <- lookupEnv "COSCAD_OPENSCAD"
  openscadLine setting >>= putStrLn
  okNative <- case parseProgramNamed "doctor.coscad" "main = box 10 10 10 ⊖ zcyl 2 20\n" of
    Left e -> putStrLn ("trip native BROKEN   compiler: " ++ e) >> return False
    Right (_, shape) -> nativeCSGMesh shape >>= report "trip native"
  if okNative
    then putStrLn "all good" >> return (Right ())
    else return (Left (Failure 1 []))
  where
    -- 10^3 minus a 50-gon prism of radius 2 through the full height
    want = let k = (50 / (2 * pi)) * sin (2 * pi / 50) in 1000 - k * pi * 4 * 10
    report :: String -> Either String [Tri] -> IO Bool
    report label r = case r of
      Left e -> putStrLn (label ++ " BROKEN   " ++ e) >> return False
      Right tris -> do
        let got = meshVolume tris
            ok = abs (got - want) < 0.01 * want
        printf "%s %s   box 10 10 10 ⊖ zcyl 2 20 -> %.2f mm^3 (expected %.2f), %d triangles\n" label (if ok then "ok    " else "BROKEN") got want (length tris)
        return ok

-- | The optional OpenSCAD line, given the value of `COSCAD_OPENSCAD`.
--
-- OpenSCAD is only useful for opening what `coscad export --openscad`
-- writes, so doctor reports it but never fails on it, and the Homebrew
-- formula does not depend on it. The lookup is the same one the test
-- suite's OpenSCAD oracle uses (`COSCAD_OPENSCAD`, then PATH, then the macOS
-- app bundle), so the line says which copy a user would get. `none` is the
-- test suite's "no OpenSCAD" setting and reads as not set. Doctor only
-- checks that the file exists and is executable; it does not launch it,
-- because on macOS the app bundle binary opens a window.
openscadLine :: Maybe String -> IO String
openscadLine setting = do
  found <- case setting of
    Just p | not (null p) && p /= "none" -> do
      ok <- isExecutable p
      return (if ok then Right (p ++ " (COSCAD_OPENSCAD)") else Left ("COSCAD_OPENSCAD=" ++ p ++ " is not an executable file"))
    _ -> do
      onPath <- findExecutable "openscad"
      bundle <- if os == "darwin" then isExecutable macApp else return False
      return $ case onPath of
        Just p -> Right (p ++ " (PATH)")
        Nothing | bundle -> Right macApp
        _ -> Left "not found"
  return $ case found of
    Right where' -> "openscad    found    " ++ where' ++ "; optional, only needed to open `coscad export --openscad` output"
    Left why -> "openscad    optional " ++ why ++ "; only needed to open `coscad export --openscad` output"
      ++ " (macOS: brew install --cask openscad; Linux: your package manager or openscad.org)"
  where
    macApp = "/Applications/OpenSCAD.app/Contents/MacOS/OpenSCAD"
    isExecutable p = do
      exists <- doesFileExist p
      if exists then executable <$> getPermissions p else return False
