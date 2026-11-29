{-# LANGUAGE BangPatterns #-}
-- | Phase timings for the stress solver, switched on by the environment
-- variable @FEA_TIMINGS@ (any non-empty value). The solver is pure, so a
-- phase is timed by forcing its result at a 'stamp': the line printed to
-- stderr is the wall time since the previous stamp. With the variable unset
-- a stamp is the identity apart from the same forcing to weak head normal
-- form, which the solver would do next anyway. Results are unaffected.
module Coscad.Stress.Timing (timingsEnabled, stamp, stampNote, timeAction) where

import Control.Exception (evaluate)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import System.IO.Unsafe (unsafePerformIO)

timingsEnabled :: Bool
timingsEnabled = unsafePerformIO (maybe False (not . null) <$> lookupEnv "FEA_TIMINGS")
{-# NOINLINE timingsEnabled #-}

lastStamp :: IORef Double
lastStamp = unsafePerformIO (now >>= newIORef)
{-# NOINLINE lastStamp #-}

now :: IO Double
now = (\t -> fromIntegral t / 1e9) <$> getMonotonicTimeNSec

-- | Force the value, then report the time since the previous stamp.
stamp :: String -> a -> a
stamp label value
  | not timingsEnabled = value
  | otherwise = unsafePerformIO $ do
      previous <- readIORef lastStamp
      !forced <- evaluate value
      t <- now
      writeIORef lastStamp t
      hPutStrLn stderr ("fea-timing " ++ label ++ " " ++ showFFloat (Just 3) (t - previous) "" ++ " s")
      return forced
{-# NOINLINE stamp #-}

-- | Print a fact (a count, a size) next to the timings.
stampNote :: String -> a -> a
stampNote text value
  | not timingsEnabled = value
  | otherwise = unsafePerformIO (hPutStrLn stderr ("fea-timing " ++ text) >> return value)
{-# NOINLINE stampNote #-}

-- | Best wall time of several runs of an action whose result is forced. The
-- run number is passed in so each run can work on a distinct input; a
-- constant expression would be evaluated once and then shared.
timeAction :: Int -> (Int -> IO a) -> IO Double
timeAction runs action = minimum <$> mapM once [1 .. max 1 runs]
  where once i = do
          start <- now
          _ <- action i >>= evaluate
          stop <- now
          return (stop - start)
