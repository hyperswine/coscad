-- | Small, dense loop systems. Each column is one passive joint (radians
-- or mm). Each residual component is scaled by its own closure tolerance.
-- Damping picks a step, never a verdict: convergence requires the actual
-- constraints to close. Failure is numerical, not proof of interference.
module Coscad.Mechanism.Closure (closeLoop, tangent) where

import Coscad.Validate (finite)
import Data.List (transpose)
import Control.Monad (unless)

type Vector = [Double]

inner :: Vector -> Vector -> Double
inner a b = sum (zipWith (*) a b)

norm :: Vector -> Double
norm x = sqrt (inner x x)

-- Central differences scaled to each joint unit, independent of the
-- number of samples requested for the animation.
derivative :: (Double -> Vector) -> Double -> Vector
derivative f x = zipWith (\a b -> (a-b)/(2*h)) (f (x+h)) (f (x-h))
  where h = 1e-5

jacobian :: (Vector -> Vector) -> Vector -> [Vector]
jacobian f x = [derivative (\v -> f (take i x ++ v : drop (i+1) x)) q | (i,q) <- zip [0..] x]

-- Eliminate the leading variable with partial pivoting. Columns have been
-- normalised, so a tiny pivot on an undamped solve diagnoses a singular
-- tangent rather than silently picking a velocity.
eliminate :: [Vector] -> Either String Vector
eliminate [] = Right []
eliminate rows = case pick rows of
  Just (p:row, rest) | finite p && abs p > 1e-12 && not (null row) -> do
    let reduce (v:vs) = zipWith (\a b -> a-v*b/p) vs row
        reduce [] = []
    tailX <- eliminate (map reduce rest)
    let x = (last row - inner (init row) tailX) / p
    if finite x then Right (x:tailX) else Left "nonfinite joint correction"
  _ -> Left "singular loop Jacobian (check for a free joint or toggle)"
  where
    pick [] = Nothing
    pick [r@(_:_)] = Just (r, [])
    pick (r@(a:_):rs) = case pick rs of
      Just (best@(b:_), others)
        | abs a >= abs b -> Just (r, best:others)
        | otherwise -> Just (best, r:others)
      _ -> Nothing
    pick _ = Nothing

leastSquares :: Double -> [Vector] -> Vector -> Either String Vector
leastSquares damping columns rhs = do
  let scales = map (max 1e-15 . norm) columns
      unit = zipWith (\v s -> map (/s) v) columns scales
      system = [[inner a b + (if i == j then damping else 0) | (j,b) <- numbered]
                 ++ [inner a rhs] | (i,a) <- numbered]
      numbered = zip [0::Int ..] unit
  solution <- eliminate system
  pure (zipWith (/) solution scales)

closeLoop :: (Vector -> Vector) -> Vector -> Either String Vector
closeLoop residual = go (0::Int) 1e-5
  where
    go n damping x = do
      let r = residual x
          worst = maximum (0:map abs r)
      unless (all finite (x++r)) (Left "nonfinite joint coordinate or residual")
      if worst <= 1 then Right x
      else if n >= 80 || null x || damping > 1e10
        then Left ("loop failed to converge, largest residual " ++ show worst ++ " times tolerance")
        else do
          step <- leastSquares damping (jacobian residual x) (map negate r)
          let trial = zipWith (+) x step
              next = residual trial
          if all finite (trial++next) && norm next < norm r
            then go (n+1) (max 1e-12 (damping / 5)) trial
            else go (n+1) (damping * 10) x

-- | Differentiate F(drive, passive) = 0. Least squares also produces an
-- answer for inconsistent equations, so check the velocity residual.
tangent :: (Double -> Vector -> Vector) -> Double -> Vector -> Either String Vector
tangent f drive x = do
  let cols = jacobian (f drive) x
      rhs = map negate (derivative (\a -> f a x) drive)
  v <- leastSquares 0 cols rhs
  let predicted = if null cols then replicate (length rhs) 0 else map (inner v) (transpose cols)
      err = norm (zipWith (-) predicted rhs)
  unless (err <= 1e-5 * max 1 (norm rhs)) (Left "drive velocity is incompatible with the loop at this pose")
  pure v
