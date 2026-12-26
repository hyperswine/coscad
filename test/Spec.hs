-- | CoScad regression suite: the entry point. Each tier lives in its own
-- module under test/Tier/ (shared helpers in test/Harness.hs) and runs
-- in the order below. The main tiers:
--
--   1. diagnostics   pure: error messages carry file:line:col and say
--                    what is wrong (syntax, undefined, circular,
--                    duplicate, 2D/3D mismatch)
--   2. examples      pure: every example compiles, every .assemble
--                    loads, and the emitted .scad matches the snapshot
--                    under test/golden/scad/
--   3. geometry      every example renders natively and its mesh volume
--                    + bounds match test/golden/geometry.txt; plus pipeline
--                    cross-checks (tbracket == bracket, `coscad next`
--                    conserves volume, `coscad check` passes on bow3).
--                    With OpenSCAD 2025.05+ installed it also runs the
--                    independent OpenSCAD oracle checks; without it they
--                    are skipped and say so. COSCAD_RENDER=0 skips the tier.
--
-- COSCAD_UPDATE_GOLDEN=1 rewrites the snapshots from the current output
-- (review the diff before committing). Geometry entries within tolerance
-- keep their recorded values; only drifted or missing ones are rewritten.
-- Missing .scad snapshots are created on first run.
module Main (main) where

import Control.Monad (unless, when)
import Oracle.OpenScad (findOpenscad)
import Data.IORef
import GHC.IO.Encoding (setLocaleEncoding)
import System.Environment (getArgs, lookupEnv)
import System.Exit (exitFailure)
import System.IO
import Text.Printf (printf)
import Harness
import Tier.Diagnostics
import Tier.Examples
import Tier.Experiments
import Tier.Geometry
import Tier.Assembly
import Tier.Plan
import Tier.Language
import Tier.PrintCheck
import Tier.Image
import Tier.Manufacturing
import Tier.Cli
import Tier.Linalg
import Tier.Resolution
import Tier.Silence
import Tier.Bonded
import Tier.Mass
import Tier.Analysis
import Tier.Instances
import Tier.Stress
import Tier.Thermal
import Tier.Motion
import Tier.Stdlib
import Tier.Dxf
import Tier.ThreeMF
import Tier.Validate
import Tier.Words

main :: IO ()
main = do
  setLocaleEncoding utf8
  hSetEncoding stdout utf8
  hSetBuffering stdout LineBuffering
  t <- T <$> newIORef 0 <*> newIORef []
  update <- (== Just "1") <$> lookupEnv "COSCAD_UPDATE_GOLDEN"
  args <- getArgs
  unless (null args || args `elem` [["--experiments-only"], ["--images-only"], ["--plan-only"], ["--stdlib-only"], ["--simulation-only"], ["--oracle-only"]]) $ do
    hPutStrLn stderr "usage: coscad-test [--experiments-only|--images-only|--plan-only|--stdlib-only|--simulation-only|--oracle-only]"
    exitFailure
  let focused = args == ["--experiments-only"]
  -- only the tiers that compare with OpenSCAD, for CI's second pass after the
  -- full suite has run without it; an absent oracle is a failure here
  when (args == ["--oracle-only"]) $ do
    bin <- findOpenscad
    case bin of
      Nothing -> failT t "--oracle-only needs OpenSCAD" "none found; set COSCAD_OPENSCAD to its path"
      Just _ -> geometry t update bin >> backendOracleTier t
  when (args == ["--simulation-only"]) $ do
    stressTier t
    thermalTier t
    motionTier t
  when (args == ["--stdlib-only"]) (stdlibTier t)
  when (args == ["--images-only"]) (imageTier t)
  -- the build planner's tiers alone, for working on the planner
  when (args == ["--plan-only"]) $ do
    tesseractTier t
    planTier t
    framedFastenerTier t
    planEaseTier t
  unless (args `elem` [["--images-only"], ["--plan-only"], ["--stdlib-only"], ["--simulation-only"], ["--oracle-only"]]) $ do
    unless focused (coreTiers t update)
    experimentsTier t
    massTier t
    printCheckTier t
    languageTier t
    analysisTier t
    instancesTier t
    stressTier t
    thermalTier t
    motionTier t
    bondedTier t
    render <- lookupEnv "COSCAD_RENDER"
    -- OpenSCAD is only the test suite's independent oracle; the compiler
    -- never uses it. Its checks are skipped, loudly, when it is absent.
    bin <- findOpenscad
    case render of
      Just "0" -> putStrLn "\n(geometry tier skipped: COSCAD_RENDER=0)"
      _ -> do
        unless focused (geometry t update bin)
        case bin of
          Nothing -> putStrLn "\nSKIP native backend compared with OpenSCAD: OpenSCAD not found (it is only the test oracle; set COSCAD_OPENSCAD to run these)"
          Just _ -> backendOracleTier t
  n <- readIORef (tPassed t)
  fails <- readIORef (tFailed t)
  putStrLn ""
  printf "%d passed, %d failed\n" n (length fails)
  unless (null fails) $ do
    mapM_ (putStrLn . ("  - " ++)) fails
    exitFailure

coreTiers :: T -> Bool -> IO ()
coreTiers t update = do
  stdlibTier t
  diagnostics t
  remainingDiagnostics t
  resolutionTier t
  printabilityTier t
  brimTier t
  packTier t
  variantNameTier t
  goldenMergeTier t
  linalgTier t
  topologyTier t
  frameTier t
  cubeTier t
  migrationTier t
  tesseractTier t
  examples t update
  planTier t
  imageTier t
  framedFastenerTier t
  planEaseTier t
  cliTier t
  threeMFTier t
  dxfTier t
  silenceTier t
  validateTier t
  exportListTier t
  wordsTier t
