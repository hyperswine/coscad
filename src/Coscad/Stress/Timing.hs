{-# LANGUAGE BangPatterns #-}
-- | Phase timings for the stress solver. The solver is pure, so a phase is
-- timed by forcing its result at a 'stamp': the line reported is the wall
-- time since the previous stamp. Library code does not print, so the lines go
-- to a sink the program installs with 'enableTimings' (the CLI does so when
-- the environment variable @FEA_TIMINGS@ is set, and prints them to stderr).
-- Without a sink a stamp is the identity apart from the same forcing to weak
-- head normal form, which the solver would do next anyway. Results are
-- unaffected.
module Coscad.Stress.Timing (enableTimings, timingsEnabled, stamp, stampNote, timeAction) where

import Control.Exception (evaluate)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric (showFFloat)
import System.IO.Unsafe (unsafePerformIO)

sink :: IORef (Maybe (String -> IO ()))
sink = unsafePerformIO (newIORef Nothing)
{-# NOINLINE sink #-}

-- | Send timing lines to this action. Call it before the first solve: whether
-- timings are on is read once, at the first stamp.
enableTimings :: (String -> IO ()) -> IO ()
enableTimings = writeIORef sink . Just

timingsEnabled :: Bool
timingsEnabled = unsafePerformIO (maybe False (const True) <$> readIORef sink)
{-# NOINLINE timingsEnabled #-}

report :: String -> IO ()
report line = readIORef sink >>= maybe (return ()) ($ line)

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
      report ("fea-timing " ++ label ++ " " ++ showFFloat (Just 3) (t - previous) "" ++ " s")
      return forced
{-# NOINLINE stamp #-}

-- | Print a fact (a count, a size) next to the timings.
stampNote :: String -> a -> a
stampNote text value
  | not timingsEnabled = value
  | otherwise = unsafePerformIO (report ("fea-timing " ++ text) >> return value)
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
