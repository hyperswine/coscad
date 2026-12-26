{-# LANGUAGE BangPatterns, FlexibleContexts #-}
-- | Unboxed sparse linear algebra for the part stress solver: CSR matrices,
-- flat vectors and a Jacobi-preconditioned conjugate-gradient solve whose
-- result is only accepted after the true residual has been recomputed.
module Coscad.Stress.Sparse
  ( Vec, CSR (..)
  , vecFromList, vecToList, vecSize, vecAt, vecDot, vecNorm, vecLin, vecZero, vecMask
  , csrFromRows, csrApply, csrDiagonal, csrNonzeros
  , pcgSolve, pcgKernelProbe
  , Mat (..), csrLeading, csrDecoupled, matApply, matDiagonal, matNonzeros, vecTake, vecPad
  , ssorPreconditioner, pcgRun, curvatureLost
  ) where

import Control.Monad (forM_, when)
import Data.Array.ST (newArray, writeArray, runSTUArray)
import Data.Array.Unboxed (UArray, (!), bounds, elems, listArray)
import Data.Array.Base (unsafeAt, unsafeRead, unsafeWrite)
import Data.Int (Int32)
import Coscad.Validate (finite)
import Coscad.Stress.Timing (timeAction)

type Vec = UArray Int Double

-- | Compressed sparse rows. Within each row the columns are strictly
-- ascending; both builders (`csrFromRows` and the element assembly) keep
-- that, and the preconditioner checks it once per solve. Column indices are
-- 32-bit: they are most of the index traffic, and 12 bytes per nonzero
-- instead of 16 is a quarter less memory to read on every product and sweep.
data CSR = CSR { csrN :: !Int, csrPtr :: !(UArray Int Int), csrCol :: !(UArray Int Int32), csrVal :: !(UArray Int Double) }

vecFromList :: [Double] -> Vec
vecFromList xs = listArray (0, length xs-1) xs

vecToList :: Vec -> [Double]
vecToList = elems

vecSize :: Vec -> Int
vecSize v = let (lo,hi)=bounds v in hi-lo+1

vecAt :: Vec -> Int -> Double
vecAt = (!)

vecZero :: Int -> Vec
vecZero n = listArray (0,n-1) (replicate n 0)

vecDot :: Vec -> Vec -> Double
vecDot a b = go 0 0
  where
    n = vecSize a
    go !i !acc | i >= n = acc
               | otherwise = go (i+1) (acc + unsafeAt a i * unsafeAt b i)

vecNorm :: Vec -> Double
vecNorm v = sqrt (vecDot v v)

-- | alpha*x + beta*y
vecLin :: Double -> Vec -> Double -> Vec -> Vec
vecLin alpha x beta y = runSTUArray $ do
  let n = vecSize x
  out <- newArray (0, n-1) 0
  forM_ [0 .. n-1] $ \i -> writeArray out i (alpha * unsafeAt x i + beta * unsafeAt y i)
  return out

-- | Zero the entries whose mask is False.
vecMask :: UArray Int Bool -> Vec -> Vec
vecMask free x = runSTUArray $ do
  let n = vecSize x
  out <- newArray (0, n-1) 0
  forM_ [0 .. n-1] $ \i -> when (free!i) (writeArray out i (x!i))
  return out

-- | Rows given as column/value pairs; duplicates are summed and columns sorted.
csrFromRows :: Int -> [[(Int,Double)]] -> CSR
csrFromRows n rows = CSR n ptr col val
  where
    merged = map (mergeSorted . sortPairs) rows
    counts = map length merged
    ptr = listArray (0,n) (scanl (+) 0 counts)
    nnz = sum counts
    col = listArray (0, nnz-1) (concatMap (map (fromIntegral . fst)) merged)
    val = listArray (0, nnz-1) (concatMap (map snd) merged)
    sortPairs = foldr insertPair []
    insertPair p [] = [p]
    insertPair p@(j,_) (q@(k,_):rest) | j <= k = p:q:rest
                                      | otherwise = q : insertPair p rest
    mergeSorted ((j,a):(k,b):rest) | j == k = mergeSorted ((j,a+b):rest)
    mergeSorted (p:rest) = p : mergeSorted rest
    mergeSorted [] = []

csrNonzeros :: CSR -> Int
csrNonzeros m = csrPtr m ! csrN m

-- | Matrix-vector product. The arrays are forced before the loops and the
-- loops are plain recursion, so the inner loop is three loads, a multiply and
-- an add; each row is summed left to right.
csrApply :: CSR -> Vec -> Vec
csrApply (CSR n !ptr !col !val) !x = runSTUArray $ do
  out <- newArray (0, n-1) 0
  let dotRow !k !end !acc
        | k >= end = acc
        | otherwise = dotRow (k+1) end (acc + unsafeAt val k * unsafeAt x (fromIntegral (unsafeAt col k)))
      rows !i !start
        | i >= n = return ()
        | otherwise = do
            let end = unsafeAt ptr (i+1)
            unsafeWrite out i (dotRow start end (0 :: Double))
            rows (i+1) end
  when (n > 0) (rows (0 :: Int) (unsafeAt ptr 0))
  return out

-- | For each row, the position of its first entry at or right of the
-- diagonal (the row's end when there is none). Entries before it are the
-- strict lower triangle. Unsorted columns are an internal error.
csrDiagonalIndex :: CSR -> UArray Int Int
csrDiagonalIndex (CSR n !ptr !col _) = runSTUArray $ do
  out <- newArray (0, max 0 n - 1) 0
  let scan !i !k !end !previous !found
        | k >= end = return (if found < 0 then end else found)
        | otherwise =
            let j = fromIntegral (unsafeAt col k) :: Int
            in if j <= previous then error "FEA: internal CSR columns not ascending"
               else scan i (k+1) end j (if found < 0 && j >= i then k else found)
  forM_ [0 .. n-1] $ \i -> scan i (unsafeAt ptr i) (unsafeAt ptr (i+1)) (-1) (-1) >>= unsafeWrite out i
  return out

csrDiagonal :: CSR -> Vec
csrDiagonal (CSR n ptr col val) = runSTUArray $ do
  out <- newArray (0, n-1) 0
  forM_ [0 .. n-1] $ \i -> do
    let end = ptr!(i+1)
        go !k !acc | k >= end = acc
                   | fromIntegral (col!k) == i = go (k+1) (acc + val!k)
                   | otherwise = go (k+1) acc
    writeArray out i (go (ptr!i) 0)
  return out

-- | Solve K u = f on the free degrees of freedom (constrained ones stay zero).
-- Returns the solution, iterations used and the recomputed relative residual.
-- Nonconvergence within the limit or loss of positive curvature is an error.
-- Applied to everything but the right-hand side it gives a solver that can be
-- reused: the diagonal and the diagonal index are then built once.
pcgSolve :: Int -> Double -> CSR -> UArray Int Bool -> Vec -> Either String (Vec, Int, Double)
pcgSolve limit tol matrix free = diag `seq` diagIndex `seq` solve
  where
    n = csrN matrix
    apply v = vecMask free (csrApply matrix (vecMask free v))
    diag = csrDiagonal matrix
    precondition :: Vec -> Vec
    precondition v = ssor matrix diagIndex free diag v
    diagIndex = csrDiagonalIndex matrix
    solve rhs = pcgRun limit tol tol n apply precondition (vecMask free rhs)

-- | The failure of a conjugate gradient step: the operator or, more often,
-- the preconditioner is not positive definite on the vectors met.
curvatureLost :: String
curvatureLost = "FEA: solver lost positive curvature or numeric range (singular or badly scaled system)"

-- | Preconditioned conjugate gradients on n unknowns from a zero start, given
-- the operator and the preconditioner as functions. The result is accepted
-- only after the true residual has been recomputed. When the recurrence
-- reaches the tolerance but the true residual does not, the iteration
-- restarts from the true residual; three restarts in a row that do not bring
-- the true residual below nine tenths of the best one seen mean the
-- tolerance is under what double precision can reach for this system, and
-- the solve stops there instead of spending the whole iteration limit. The
-- best iterate is then accepted if its true residual is within the second,
-- looser tolerance, and refused otherwise; the residual returned is the one
-- reached, so a caller that passes a looser tolerance must report it. Pass
-- the tolerance itself to accept nothing above it.
pcgRun :: Int -> Double -> Double -> Int -> (Vec -> Vec) -> (Vec -> Vec) -> Vec -> Either String (Vec, Int, Double)
pcgRun limit tol stalledTol n apply precondition b
  | not (finite normB) || normB <= 0 = Left "FEA: invalid load vector"
  | otherwise = loop 0 (1/0) x0 (0 :: Int) x0 r0 z0 z0 (vecDot r0 z0)
  where
    normB = vecNorm b
    x0 = vecZero n
    r0 = b
    z0 = precondition r0
    trueResidual x = vecNorm (vecLin 1 b (-1) (apply x)) / normB
    loop :: Int -> Double -> Vec -> Int -> Vec -> Vec -> Vec -> Vec -> Double -> Either String (Vec, Int, Double)
    loop !it !best !bestX !stalls !x !r !_z !p !rz
      | vecNorm r / normB <= tol =
          let rel = trueResidual x
              improved = rel < 0.9 * best
              stalls' = if improved then 0 else stalls + 1
              (best', bestX') = if rel < best then (rel, x) else (best, bestX)
          in if finite rel && rel <= tol then Right (x, it, rel)
             else if it >= limit then exhausted
             else if stalls' >= 3 then (if finite best' && best' <= stalledTol then Right (bestX', it, best') else Left (floorMessage it best'))
             else let r' = vecLin 1 b (-1) (apply x); z' = precondition r' in loop (it+1) best' bestX' stalls' x r' z' z' (vecDot r' z')
      | it >= limit = exhausted
      | not (finite curvature) || curvature <= 0 || not (finite rz) || rz <= 0 =
          Left curvatureLost
      | otherwise =
          let alpha = rz / curvature
              x' = vecLin 1 x alpha p
              r' = vecLin 1 r (-alpha) q
              z' = precondition r'
              rz' = vecDot r' z'
              p' = vecLin 1 z' (rz'/rz) p
          in loop (it+1) best bestX stalls x' r' z' p' rz'
      where
        q = apply p
        curvature = vecDot p q
    floorMessage it rel = "FEA: solver reached the limit of double precision after " ++ show it ++ " iterations at relative residual " ++ show rel ++ ", above the tolerance " ++ show tol ++ (if stalledTol > tol then " and the limit " ++ show stalledTol ++ " for a stalled solve" else "") ++ "; no result accepted (the part is too slender for this cell: try a coarser cell)"
    exhausted = Left ("FEA: solver did not converge within " ++ show limit ++ " iterations; no result accepted (try a coarser cell or check the supports)")


-- | Symmetric Gauss-Seidel (SSOR with omega = 1) applied to a residual: a
-- forward substitution with the lower triangle, a diagonal scaling and a
-- backward substitution with the upper triangle. Constrained rows act as the
-- identity, so the preconditioner stays symmetric positive definite on the
-- free subspace. The columns of a row are ascending, so each sweep reads one
-- contiguous part of the row, found from the diagonal index; the terms are
-- taken in column order.
ssor :: CSR -> UArray Int Int -> UArray Int Bool -> Vec -> Vec -> Vec
ssor (CSR n !ptr !col !val) !diagIndex !free !diag !r = runSTUArray $ do
  z <- newArray (0, n-1) 0
  -- acc minus the sum of a_ij z_j over the free columns in [k, end)
  let sub !zz !k !end !acc
        | k >= end = return acc
        | otherwise = do
            let j = fromIntegral (unsafeAt col k) :: Int
            if unsafeAt free j then do zj <- unsafeRead zz j; sub zz (k+1) end (acc - unsafeAt val k * zj)
            else sub zz (k+1) end acc
      -- forward: y_i = (r_i - sum_{j<i} a_ij y_j) / a_ii
      forward !i
        | i >= n = return ()
        | otherwise = do
            when (unsafeAt free i) $ do
              acc <- sub z (unsafeAt ptr i) (unsafeAt diagIndex i) (unsafeAt r i)
              unsafeWrite z i (acc / unsafeAt diag i)
            forward (i+1)
      -- scale: w = D y
      scale !i
        | i >= n = return ()
        | otherwise = do
            when (unsafeAt free i) $ do yi <- unsafeRead z i; unsafeWrite z i (yi * unsafeAt diag i)
            scale (i+1)
      -- backward: z_i = (w_i - sum_{j>i} a_ij z_j) / a_ii
      backward !i
        | i < 0 = return ()
        | otherwise = do
            when (unsafeAt free i) $ do
              wi <- unsafeRead z i
              let d = unsafeAt diagIndex i
                  end = unsafeAt ptr (i+1)
                  start = if d < end && fromIntegral (unsafeAt col d) == i then d+1 else d
              acc <- sub z start end (wi :: Double)
              unsafeWrite z i (acc / unsafeAt diag i)
            backward (i-1)
  forward (0 :: Int)
  scale (0 :: Int)
  backward (n-1)
  return z


-- | A sparse matrix whose row i holds the entries [start i, end i) of the
-- column and value arrays. It is either a matrix of its own or a view of part
-- of a 'CSR': with the free unknowns numbered first, the free-free block of
-- the stiffness matrix is the leading rows and, columns being ascending, the
-- leading part of each row, so it needs no copy and no mask.
data Mat = Mat { matRows :: !Int, matCols :: !Int, matStart :: !(UArray Int Int), matEnd :: !(UArray Int Int)
               , matCol :: !(UArray Int Int32), matVal :: !(UArray Int Double) }

-- | The leading n by n block of a matrix with ascending columns, as a view.
csrLeading :: Int -> CSR -> Mat
csrLeading n (CSR total !ptr !col !val)
  | n < 0 || n > total = error "FEA: internal leading block out of range"
  | otherwise = Mat n n starts ends col val
  where
    starts = listArray (0, max 0 n - 1) [ unsafeAt ptr i | i <- [0 .. n-1] ]
    ends = runSTUArray $ do
      out <- newArray (0, max 0 n - 1) 0
      -- first position in the row whose column is not below n
      let search !lo !hi | lo >= hi = lo
                         | fromIntegral (unsafeAt col mid) < n = search (mid+1) hi
                         | otherwise = search lo mid
            where mid = (lo + hi) `div` 2
      forM_ [0 .. n-1] $ \i -> unsafeWrite out i (search (unsafeAt ptr i) (unsafeAt ptr (i+1)))
      return out

-- | The whole matrix with the constrained unknowns cut loose: every
-- off-diagonal entry in a constrained row or column is zero and the diagonal
-- stays. It is positive definite once the constraints remove rigid motion,
-- and its nodal blocks are intact, so multigrid can be built on it when the
-- constraints hold single components rather than whole nodes.
csrDecoupled :: UArray Int Bool -> CSR -> Mat
csrDecoupled free (CSR n !ptr !col !val) = Mat n n starts ends col vals
  where
    starts = listArray (0, max 0 n - 1) [ unsafeAt ptr i | i <- [0 .. n-1] ]
    ends = listArray (0, max 0 n - 1) [ unsafeAt ptr (i+1) | i <- [0 .. n-1] ]
    vals = runSTUArray $ do
      out <- newArray (0, max 0 (unsafeAt ptr n) - 1) 0
      forM_ [0 .. n-1] $ \i -> forM_ [unsafeAt ptr i .. unsafeAt ptr (i+1) - 1] $ \k -> do
        let j = fromIntegral (unsafeAt col k)
        when (i == j || (unsafeAt free i && unsafeAt free j)) (unsafeWrite out k (unsafeAt val k))
      return out

matNonzeros :: Mat -> Int
matNonzeros (Mat n _ starts ends _ _) = sum [ unsafeAt ends i - unsafeAt starts i | i <- [0 .. n-1] ]

-- | Matrix-vector product; each row is summed in storage order.
matApply :: Mat -> Vec -> Vec
matApply (Mat n _ !starts !ends !col !val) !x = runSTUArray $ do
  out <- newArray (0, max 0 n - 1) 0
  let dotRow !k !end !acc
        | k >= end = acc
        | otherwise = dotRow (k+1) end (acc + unsafeAt val k * unsafeAt x (fromIntegral (unsafeAt col k)))
      rows !i
        | i >= n = return ()
        | otherwise = do
            unsafeWrite out i (dotRow (unsafeAt starts i) (unsafeAt ends i) (0 :: Double))
            rows (i+1)
  rows (0 :: Int)
  return out

matDiagonal :: Mat -> Vec
matDiagonal (Mat n _ !starts !ends !col !val) = runSTUArray $ do
  out <- newArray (0, max 0 n - 1) 0
  forM_ [0 .. n-1] $ \i -> do
    let go !k !acc | k >= unsafeAt ends i = acc
                   | fromIntegral (unsafeAt col k) == i = go (k+1) (acc + unsafeAt val k)
                   | otherwise = go (k+1) acc
    unsafeWrite out i (go (unsafeAt starts i) 0)
  return out

-- | For each row, the position of its first entry at or right of the
-- diagonal; unsorted columns are an internal error.
matDiagonalIndex :: Mat -> UArray Int Int
matDiagonalIndex (Mat n _ !starts !ends !col _) = runSTUArray $ do
  out <- newArray (0, max 0 n - 1) 0
  let scan !i !k !end !previous !found
        | k >= end = return (if found < 0 then end else found)
        | otherwise =
            let j = fromIntegral (unsafeAt col k) :: Int
            in if j <= previous then error "FEA: internal matrix columns not ascending"
               else scan i (k+1) end j (if found < 0 && j >= i then k else found)
  forM_ [0 .. n-1] $ \i -> scan i (unsafeAt starts i) (unsafeAt ends i) (-1) (-1) >>= unsafeWrite out i
  return out

-- | The first n entries of a vector.
vecTake :: Int -> Vec -> Vec
vecTake n v = listArray (0, max 0 n - 1) [ unsafeAt v i | i <- [0 .. n-1] ]

-- | A vector extended with zeros to length n.
vecPad :: Int -> Vec -> Vec
vecPad n v = runSTUArray $ do
  out <- newArray (0, max 0 n - 1) 0
  forM_ [0 .. min n (vecSize v) - 1] $ \i -> unsafeWrite out i (unsafeAt v i)
  return out

-- | Symmetric Gauss-Seidel on a matrix with ascending columns, as a
-- preconditioner: forward substitution, diagonal scaling, backward
-- substitution. The diagonal and its index are built once.
ssorPreconditioner :: Mat -> Vec -> Vec
ssorPreconditioner matrix@(Mat n _ !starts !ends !col !val) = diag `seq` diagIndex `seq` sweep
  where
    diag = matDiagonal matrix
    diagIndex = matDiagonalIndex matrix
    sweep !r = runSTUArray $ do
      z <- newArray (0, max 0 n - 1) 0
      let sub !zz !k !end !acc
            | k >= end = return acc
            | otherwise = do
                zj <- unsafeRead zz (fromIntegral (unsafeAt col k))
                sub zz (k+1) end (acc - unsafeAt val k * zj)
          forward !i
            | i >= n = return ()
            | otherwise = do
                acc <- sub z (unsafeAt starts i) (unsafeAt diagIndex i) (unsafeAt r i)
                unsafeWrite z i (acc / unsafeAt diag i)
                forward (i+1)
          scale !i
            | i >= n = return ()
            | otherwise = do
                yi <- unsafeRead z i
                unsafeWrite z i (yi * unsafeAt diag i)
                scale (i+1)
          backward !i
            | i < 0 = return ()
            | otherwise = do
                wi <- unsafeRead z i
                let d = unsafeAt diagIndex i
                    end = unsafeAt ends i
                    start = if d < end && fromIntegral (unsafeAt col d) == i then d+1 else d
                acc <- sub z start end (wi :: Double)
                unsafeWrite z i (acc / unsafeAt diag i)
                backward (i-1)
      forward (0 :: Int)
      scale (0 :: Int)
      backward (n-1)
      return z

-- | Wall time of each kernel of one preconditioned CG iteration, measured in
-- isolation on the free-free matrix (best of five). One iteration is one
-- product, one preconditioner apply (the symmetric Gauss-Seidel sweeps),
-- three vector updates and two dot products.
pcgKernelProbe :: Mat -> Vec -> IO [(String, Double)]
pcgKernelProbe matrix v = do
  let sweeps' = ssorPreconditioner matrix
      size x = vecAt x 0 `seq` vecSize x
      -- A distinct, already evaluated input per run, so no result is shared.
      input :: Int -> IO Vec
      input i = let w = vecLin 1 v (fromIntegral i * 1e-3) v in size w `seq` return w
      timed :: (Vec -> Double) -> IO Double
      timed kernel = do
        inputs <- mapM input [1 .. 5]
        timeAction 5 (\i -> return $! kernel (inputs !! (i - 1)))
      whole f = fromIntegral . size . f
  size (sweeps' v) `seq` return ()
  product' <- timed (whole (matApply matrix))
  sweeps <- timed (whole sweeps')
  update <- timed (whole (\w -> vecLin 1 w 0.5 w))
  dot <- timed (\w -> vecDot w w)
  return [ ("matrix-vector product", product'), ("gauss-seidel sweeps", sweeps)
         , ("three vector updates", 3*update), ("two dot products", 2*dot)
         , ("one iteration (sum)", product' + sweeps + 3*update + 2*dot) ]
