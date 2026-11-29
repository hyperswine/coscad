{-# LANGUAGE BangPatterns, FlexibleContexts, MonoLocalBinds #-}
-- | Smoothed-aggregation algebraic multigrid for elasticity, used as a
-- conjugate-gradient preconditioner (Vanek, Mandel and Brezina 1996).
--
-- The hierarchy is built from the assembled matrix and the six rigid-body
-- modes alone. On each level the unknowns come in nodal blocks (three
-- displacements on the finest level, six mode amplitudes below it):
--
-- 1. nodes are joined into aggregates along strong couplings;
-- 2. the rigid-body modes restricted to an aggregate, orthonormalized, give
--    the tentative prolongator, so every coarse level represents rigid motion
--    of each aggregate exactly;
-- 3. one damped Jacobi step smooths the prolongator;
-- 4. the coarse operator is P^T A P.
--
-- The coarsest level is solved exactly by a dense Cholesky factorization. The
-- smoother is a Chebyshev polynomial in D^-1 A, the same before and after the
-- coarse correction, so the cycle is symmetric positive definite and needs
-- only matrix-vector products.
--
-- The default for part analysis; `stress solver=ssor` selects symmetric
-- Gauss-Seidel instead.
module Coscad.Stress.Multigrid
  ( MultigridOptions (..), defaultMultigrid, Hierarchy, LevelInfo (..)
  , buildHierarchy, hierarchyInfo, vcycle, rigidBodyModes
  , matMultiply, matTranspose
  ) where

import Control.Monad (forM_, when)
import Control.Monad.ST (ST, runST)
import Data.Array.Base (unsafeAt, unsafeFreeze, unsafeRead, unsafeWrite)
import Data.Array.ST (STUArray, newArray, runSTUArray)
import Data.Array.Unboxed (UArray, listArray)
import Data.Int (Int32)
import Coscad.Stress.Sparse
import Coscad.Validate (finite)

data MultigridOptions = MultigridOptions
  { moTheta :: Double       -- ^ strength-of-connection threshold on nodal block norms
  , moDegree :: Int         -- ^ Chebyshev smoother degree (products per smoothing step)
  , moEigRatio :: Double    -- ^ the smoother damps eigenvalues from max/ratio to max
  , moCoarseMax :: Int      -- ^ solve directly once a level has at most this many unknowns
  , moMaxLevels :: Int
  , moFineBound :: Maybe Double  -- ^ a proven upper bound on the spectrum of D^-1 A on the finest level, when the caller has one
  }

defaultMultigrid :: MultigridOptions
defaultMultigrid = MultigridOptions 0.02 3 20 1500 8 Nothing

-- | One level: its operator, the inverse diagonal (zero where the diagonal is
-- zero, which marks an unused coarse unknown), the Chebyshev interval, and the
-- transfer to and from the next coarser level.
data Level = Level
  { lvA :: Mat
  , lvDiagInv :: Vec
  , lvLambdaMax :: Double
  , lvLambdaMin :: Double
  , lvP :: Mat
  , lvR :: Mat
  }

data Hierarchy = Hierarchy
  { hyLevels :: [Level]
  , hyCoarseN :: Int
  , hyCoarseFactor :: UArray Int Double   -- ^ lower Cholesky factor, row-major n by n
  , hyDegree :: Int
  , hyInfo :: [LevelInfo]
  }

data LevelInfo = LevelInfo { liUnknowns :: Int, liNonzeros :: Int, liAggregates :: Int } deriving (Eq, Show)

hierarchyInfo :: Hierarchy -> [LevelInfo]
hierarchyInfo = hyInfo

-- ---------------------------------------------------------------------------
-- small array helpers

newInts :: Int -> Int -> ST s (STUArray s Int Int)
newInts n v = newArray (0, max 0 n - 1) v

newDoubles :: Int -> ST s (STUArray s Int Double)
newDoubles n = newArray (0, max 0 n - 1) 0

newCols :: Int -> ST s (STUArray s Int Int32)
newCols n = newArray (0, max 0 n - 1) 0

freezeInts :: STUArray s Int Int -> ST s (UArray Int Int)
freezeInts = unsafeFreeze

freezeDoubles :: STUArray s Int Double -> ST s (UArray Int Double)
freezeDoubles = unsafeFreeze

freezeCols :: STUArray s Int Int32 -> ST s (UArray Int Int32)
freezeCols = unsafeFreeze

loop :: Int -> Int -> (Int -> ST s ()) -> ST s ()
loop !from !to body = go from
  where go !i | i >= to = return ()
              | otherwise = body i >> go (i+1)
{-# INLINE loop #-}

-- ---------------------------------------------------------------------------
-- sparse products

-- | C = A B. Two passes over the products: count the distinct columns of each
-- row, then fill. Columns within a row come out in first-touch order.
matMultiply :: Mat -> Mat -> Mat
matMultiply (Mat n _ !as !ae !ac !av) (Mat _ p !bs !be !bc !bv) = runST $ do
  marker <- newInts p (-1)
  ptr <- newInts (n+1) 0
  loop 0 n $ \i -> do
    let rowsB !k !end !count
          | k >= end = return count
          | otherwise = do
              let j = fromIntegral (unsafeAt bc k)
              m <- unsafeRead marker j
              if m == i then rowsB (k+1) end count
                else unsafeWrite marker j i >> rowsB (k+1) end (count+1)
        rowsA !k !count
          | k >= unsafeAt ae i = return count
          | otherwise = do
              let r = fromIntegral (unsafeAt ac k)
              count' <- rowsB (unsafeAt bs r) (unsafeAt be r) count
              rowsA (k+1) count'
    count <- rowsA (unsafeAt as i) (0 :: Int)
    before <- unsafeRead ptr i
    unsafeWrite ptr (i+1) (before + count)
  total <- unsafeRead ptr n
  col <- newCols total
  val <- newDoubles total
  loop 0 p $ \j -> unsafeWrite marker j (-1)
  loop 0 n $ \i -> do
    base <- unsafeRead ptr i
    let rowsB !a !k !end !next
          | k >= end = return next
          | otherwise = do
              let j = fromIntegral (unsafeAt bc k)
                  v = a * unsafeAt bv k
              m <- unsafeRead marker j
              if m >= base
                then do old <- unsafeRead val m; unsafeWrite val m (old + v); rowsB a (k+1) end next
                else do unsafeWrite marker j next; unsafeWrite col next (fromIntegral j); unsafeWrite val next v
                        rowsB a (k+1) end (next+1)
        rowsA !k !next
          | k >= unsafeAt ae i = return ()
          | otherwise = do
              let r = fromIntegral (unsafeAt ac k)
              next' <- rowsB (unsafeAt av k) (unsafeAt bs r) (unsafeAt be r) next
              rowsA (k+1) next'
    rowsA (unsafeAt as i) base
  ptr' <- freezeInts ptr
  col' <- freezeCols col
  val' <- freezeDoubles val
  return (Mat n p (listArray (0, max 0 n - 1) [ unsafeAt ptr' i | i <- [0 .. n-1] ])
                  (listArray (0, max 0 n - 1) [ unsafeAt ptr' (i+1) | i <- [0 .. n-1] ]) col' val')

-- | The transpose; its rows come out with ascending columns.
matTranspose :: Mat -> Mat
matTranspose (Mat n m !as !ae !ac !av) = runST $ do
  ptr <- newInts (m+2) 0
  loop 0 n $ \i -> loop (unsafeAt as i) (unsafeAt ae i) $ \k -> do
    let j = fromIntegral (unsafeAt ac k)
    c <- unsafeRead ptr (j+2)
    unsafeWrite ptr (j+2) (c+1)
  loop 0 m $ \j -> do
    a <- unsafeRead ptr (j+1)
    b <- unsafeRead ptr (j+2)
    unsafeWrite ptr (j+2) (a+b)
  total <- unsafeRead ptr (m+1)
  col <- newCols total
  val <- newDoubles total
  -- ptr (j+1) is the next free slot of row j while filling
  loop 0 n $ \i -> loop (unsafeAt as i) (unsafeAt ae i) $ \k -> do
    let j = fromIntegral (unsafeAt ac k)
    slot <- unsafeRead ptr (j+1)
    unsafeWrite col slot (fromIntegral i)
    unsafeWrite val slot (unsafeAt av k)
    unsafeWrite ptr (j+1) (slot+1)
  ptr' <- freezeInts ptr
  col' <- freezeCols col
  val' <- freezeDoubles val
  return (Mat m n (listArray (0, max 0 m - 1) [ unsafeAt ptr' j | j <- [0 .. m-1] ])
                  (listArray (0, max 0 m - 1) [ unsafeAt ptr' (j+1) | j <- [0 .. m-1] ]) col' val')

-- ---------------------------------------------------------------------------
-- strength of connection and aggregation

-- | Strong neighbours of each node (a block of `bs` unknowns): node j is a
-- strong neighbour of i when the Frobenius norm of block (i,j) is at least
-- theta times the geometric mean of the two diagonal block norms.
strongGraph :: Double -> Int -> Mat -> (UArray Int Int, UArray Int Int)
strongGraph theta bs (Mat n _ !as !ae !ac !av) = runST $ do
  let nodes = n `div` bs
  acc <- newDoubles nodes
  touched <- newInts nodes 0
  marker <- newInts nodes (-1)
  diagNorm <- newDoubles nodes
  -- squared block norms of node i's rows, per neighbouring node; returns how many
  let gather !i = do
        let entries !k !end !count
              | k >= end = return count
              | otherwise = do
                  let j = fromIntegral (unsafeAt ac k) `div` bs
                      v = unsafeAt av k
                  m <- unsafeRead marker j
                  if m == i
                    then do old <- unsafeRead acc j; unsafeWrite acc j (old + v*v); entries (k+1) end count
                    else do unsafeWrite marker j i; unsafeWrite acc j (v*v); unsafeWrite touched count j
                            entries (k+1) end (count+1)
            rows !r !count
              | r >= bs = return count
              | otherwise = do
                  let row = bs*i + r
                  count' <- entries (unsafeAt as row) (unsafeAt ae row) count
                  rows (r+1) count'
        rows (0 :: Int) (0 :: Int)
  loop 0 nodes $ \i -> do
    _ <- gather i
    m <- unsafeRead marker i
    d <- if m == i then unsafeRead acc i else return 0
    unsafeWrite diagNorm i (sqrt d)
  loop 0 nodes $ \j -> unsafeWrite marker j (-1)
  let strongOf !i !emit = do
        count <- gather i
        di <- unsafeRead diagNorm i
        let each !t !kept
              | t >= count = return kept
              | otherwise = do
                  j <- unsafeRead touched t
                  if j == i then each (t+1) kept else do
                    a <- unsafeRead acc j
                    dj <- unsafeRead diagNorm j
                    if a > 0 && a >= theta * theta * di * dj
                      then emit kept j >> each (t+1) (kept+1)
                      else each (t+1) kept
        kept <- each (0 :: Int) (0 :: Int)
        -- markers are compared with the node index, so a second gather of the
        -- same node needs them cleared
        loop 0 count $ \t -> unsafeRead touched t >>= \j -> unsafeWrite marker j (-1)
        return kept
  ptr <- newInts (nodes+1) 0
  loop 0 nodes $ \i -> do
    kept <- strongOf i (\_ _ -> return ())
    before <- unsafeRead ptr i
    unsafeWrite ptr (i+1) (before + kept)
  total <- unsafeRead ptr nodes
  adj <- newInts total 0
  loop 0 nodes $ \i -> do
    base <- unsafeRead ptr i
    _ <- strongOf i (\slot j -> unsafeWrite adj (base + slot) j)
    return ()
  ptr' <- freezeInts ptr
  adj' <- freezeInts adj
  return (ptr', adj')

-- | Greedy aggregation in three passes: a node whose strong neighbourhood is
-- untouched seeds an aggregate with all of it; leftover nodes join a
-- neighbouring seed aggregate; whatever remains forms aggregates of its own.
aggregate :: Int -> UArray Int Int -> UArray Int Int -> (UArray Int Int, Int)
aggregate nodes !ptr !adj = runST $ do
  agg <- newInts nodes (-1)
  let neighbours i body = loop (unsafeAt ptr i) (unsafeAt ptr (i+1)) (\k -> body (unsafeAt adj k))
      allFree !k !end
        | k >= end = return True
        | otherwise = do
            a <- unsafeRead agg (unsafeAt adj k)
            if a >= 0 then return False else allFree (k+1) end
      seed !i !next
        | i >= nodes = return next
        | otherwise = do
            a <- unsafeRead agg i
            free <- if a >= 0 then return False else allFree (unsafeAt ptr i) (unsafeAt ptr (i+1))
            if free
              then do unsafeWrite agg i next; neighbours i (\j -> unsafeWrite agg j next); seed (i+1) (next+1)
              else seed (i+1) next
  seeds <- seed 0 0
  seeded <- newInts nodes (-1)
  loop 0 nodes $ \i -> unsafeRead agg i >>= unsafeWrite seeded i
  let firstSeeded !k !end
        | k >= end = return (-1)
        | otherwise = do
            a <- unsafeRead seeded (unsafeAt adj k)
            if a >= 0 then return a else firstSeeded (k+1) end
  loop 0 nodes $ \i -> do
    a <- unsafeRead agg i
    when (a < 0) $ do
      joined <- firstSeeded (unsafeAt ptr i) (unsafeAt ptr (i+1))
      when (joined >= 0) (unsafeWrite agg i joined)
  let rest !i !next
        | i >= nodes = return next
        | otherwise = do
            a <- unsafeRead agg i
            if a >= 0 then rest (i+1) next else do
              unsafeWrite agg i next
              neighbours i $ \j -> do
                b <- unsafeRead agg j
                when (b < 0) (unsafeWrite agg j next)
              rest (i+1) (next+1)
  count <- rest 0 seeds
  agg' <- freezeInts agg
  return (agg', count)

-- ---------------------------------------------------------------------------
-- prolongation

-- | The tentative prolongator and the coarse near-null space. `modes` holds
-- six columns per unknown (row-major). Within each aggregate the columns are
-- orthonormalized by modified Gram-Schmidt: Q becomes the prolongator's
-- entries and R the aggregate's coarse modes. A column that is dependent on
-- the earlier ones (an aggregate too small to show that motion) is dropped:
-- its Q column and R row are zero, leaving an unused coarse unknown.
tentative :: Int -> Int -> UArray Int Int -> Int -> Vec -> (Mat, Vec)
tentative bs n !agg aggregates !modes = runST $ do
  let nodes = n `div` bs
  -- members of each aggregate, by counting sort
  start <- newInts (aggregates+2) 0
  loop 0 nodes $ \i -> do
    let a = unsafeAt agg i
    c <- unsafeRead start (a+2)
    unsafeWrite start (a+2) (c+1)
  loop 0 aggregates $ \a -> do
    x <- unsafeRead start (a+1)
    y <- unsafeRead start (a+2)
    unsafeWrite start (a+2) (x+y)
  members <- newInts nodes 0
  loop 0 nodes $ \i -> do
    let a = unsafeAt agg i
    slot <- unsafeRead start (a+1)
    unsafeWrite members slot i
    unsafeWrite start (a+1) (slot+1)
  -- start a .. start (a+1) now brackets aggregate a's members
  q <- newDoubles (6*n)
  loop 0 (6*n) $ \k -> unsafeWrite q k (unsafeAt modes k)
  coarse <- newDoubles (36*aggregates)
  loop 0 aggregates $ \a -> do
    from <- unsafeRead start a
    to <- unsafeRead start (a+1)
    -- every unknown (row of q) of the aggregate
    let rowsOf body = loop from to $ \t -> do
          i <- unsafeRead members t
          loop 0 bs $ \c -> body (bs*i + c)
        dot j k = do
          total <- newDoubles 1
          rowsOf $ \r -> do
            x <- unsafeRead q (6*r+j)
            y <- unsafeRead q (6*r+k)
            old <- unsafeRead total 0
            unsafeWrite total 0 (old + x*y)
          unsafeRead total 0
    loop 0 6 $ \k -> do
      original <- sqrt <$> dot k k
      loop 0 k $ \j -> do
        rjj <- unsafeRead coarse (36*a + 6*j + j)
        when (rjj > 0) $ do
          r <- dot j k
          unsafeWrite coarse (36*a + 6*j + k) r
          rowsOf $ \row -> do
            x <- unsafeRead q (6*row+j)
            y <- unsafeRead q (6*row+k)
            unsafeWrite q (6*row+k) (y - r*x)
      norm <- sqrt <$> dot k k
      if original > 0 && norm > 1e-8 * original
        then do unsafeWrite coarse (36*a + 6*k + k) norm
                rowsOf $ \row -> unsafeRead q (6*row+k) >>= \y -> unsafeWrite q (6*row+k) (y / norm)
        else rowsOf $ \row -> unsafeWrite q (6*row+k) 0
  col <- newCols (6*n)
  loop 0 n $ \r -> loop 0 6 $ \k -> unsafeWrite col (6*r+k) (fromIntegral (6 * unsafeAt agg (r `div` bs) + k))
  q' <- freezeDoubles q
  col' <- freezeCols col
  coarse' <- freezeDoubles coarse
  return ( Mat n (6*aggregates) (listArray (0, max 0 n - 1) [ 6*r | r <- [0 .. n-1] ])
                                (listArray (0, max 0 n - 1) [ 6*r + 6 | r <- [0 .. n-1] ]) col' q'
         , coarse' )

-- | P = (I - omega D^-1 A) T for the tentative prolongator T. The pattern of
-- A T contains T's, so P takes A T's pattern.
smoothProlongator :: Int -> Double -> Vec -> UArray Int Int -> Mat -> Mat -> Mat
smoothProlongator bs omega !diagInv !agg (Mat _ _ _ _ _ !tv) (Mat n m !ps !pe !pc !pv) =
  Mat n m ps pe pc values
  where
    values = runSTUArray $ do
      out <- newDoubles (if n == 0 then 0 else unsafeAt pe (n-1))
      loop 0 n $ \i -> do
        let scale = omega * unsafeAt diagInv i
            block = 6 * unsafeAt agg (i `div` bs)
        loop (unsafeAt ps i) (unsafeAt pe i) $ \k -> do
          let c = fromIntegral (unsafeAt pc k) :: Int
              own = if c >= block && c < block + 6 then unsafeAt tv (6*i + (c - block)) else 0
          unsafeWrite out k (own - scale * unsafeAt pv k)
      return out

-- ---------------------------------------------------------------------------
-- vectors

-- | alpha x + beta (d . r), with d applied entry by entry.
axpyScaled :: Double -> Vec -> Double -> Vec -> Vec -> Vec
axpyScaled alpha !x beta !d !r = runSTUArray $ do
  let n = vecSize x
  out <- newDoubles n
  loop 0 n $ \i -> unsafeWrite out i (alpha * unsafeAt x i + beta * unsafeAt d i * unsafeAt r i)
  return out

inverseDiagonal :: Mat -> Vec
inverseDiagonal a = runSTUArray $ do
  let d = matDiagonal a
      n = vecSize d
  out <- newDoubles n
  loop 0 n $ \i -> let v = unsafeAt d i in unsafeWrite out i (if v > 0 then 1 / v else 0)
  return out

-- | Largest eigenvalue of D^-1 A by power iteration from a fixed start. The
-- iteration approaches the eigenvalue from below and slowly (15 steps were
-- seen 15% short on a 734,400-unknown strip, which made the smoother
-- amplify and the cycle indefinite), so the callers add a margin of a fifth
-- to 40 steps (seen at most 3% short). An estimate that is still too low is
-- not silent: the conjugate gradient loop refuses an indefinite
-- preconditioner.
spectralRadius :: Mat -> Vec -> Double
spectralRadius a diagInv = go (40 :: Int) start 0
  where
    n = matRows a
    start = listArray (0, max 0 n - 1) [ 1 + 0.5 * sin (fromIntegral i * 0.7) | i <- [0 .. n-1] ] :: Vec
    zero = vecZero n
    go 0 _ lambda = lambda
    go k x _ =
      let y = axpyScaled 0 zero 1 diagInv (matApply a x)
          norm = vecNorm y
          lambda = norm / vecNorm x
      in if norm > 0 then go (k-1) (vecLin (1 / norm) y 0 y) lambda else 0

-- ---------------------------------------------------------------------------
-- setup

-- | Rigid-body modes of nodes at the given positions (x y z per node),
-- six columns per unknown: three translations, then rotations about x, y
-- and z through the centre of the positions.
rigidBodyModes :: Vec -> Vec
rigidBodyModes positions = listArray (0, 18*nodes - 1) (concat [ rows i | i <- [0 .. nodes-1] ])
  where
    nodes = vecSize positions `div` 3
    centre c = if nodes == 0 then 0 else sum [ unsafeAt positions (3*i+c) | i <- [0 .. nodes-1] ] / fromIntegral nodes
    (cx, cy, cz) = (centre 0, centre 1, centre 2)
    rows i =
      let x = unsafeAt positions (3*i) - cx; y = unsafeAt positions (3*i+1) - cy; z = unsafeAt positions (3*i+2) - cz
      in [ 1, 0, 0,  0,  z, -y
         , 0, 1, 0, -z,  0,  x
         , 0, 0, 1,  y, -x,  0 ]

-- | Build the hierarchy for a symmetric positive definite matrix whose
-- unknowns come three to a node, given the nodes' rigid-body modes.
buildHierarchy :: MultigridOptions -> Mat -> Vec -> Either String Hierarchy
buildHierarchy options fine fineModes = go (1 :: Int) 3 fine fineModes [] []
  where
    go level bs a modes levels infos
      | n <= moCoarseMax options || level >= moMaxLevels options = finish Nothing
      | 6 * aggregates * 5 > n * 4 = finish (Just 0)   -- coarsening has stalled
      | otherwise =
          let transfer = tentative bs n agg aggregates modes
              t = fst transfer
              omega = 4 / (3 * lambda)
              p = smoothProlongator bs omega diagInv agg t (matMultiply a t)
              r = matTranspose p
              coarse = matMultiply r (matMultiply a p)
              here = Level a diagInv lambda (lambda / moEigRatio options) p r
          in if not (finite lambda) || lambda <= 0
               then Left "FEA: multigrid setup found no positive spectrum (singular or badly scaled system)"
               else go (level+1) 6 coarse (snd transfer) (here : levels) (LevelInfo n (matNonzeros a) aggregates : infos)
      where
        n = matRows a
        diagInv = inverseDiagonal a
        -- the finest level uses the caller's proven bound when there is one;
        -- coarser levels have only the estimate and its margin
        lambda = case moFineBound options of
          Just bound | level == 1 -> bound
          _ -> 1.2 * spectralRadius a diagInv
        (ptr, adj) = strongGraph (moTheta options) bs a
        (agg, aggregates) = aggregate (n `div` bs) ptr adj
        finish stalled = do
          factor <- cholesky a
          return (Hierarchy (reverse levels) n factor (max 1 (moDegree options))
                    (reverse (LevelInfo n (matNonzeros a) (maybe 0 id stalled) : infos)))

-- | Dense Cholesky factor of a sparse matrix. A zero diagonal marks an unused
-- unknown, whose row is empty; it is given a unit pivot.
cholesky :: Mat -> Either String (UArray Int Double)
cholesky (Mat n _ !as !ae !ac !av)
  | n > 6000 = Left "FEA: multigrid could not coarsen the problem far enough to solve the coarsest level directly"
  | positive = Right factor
  | otherwise = Left "FEA: multigrid coarse operator is not positive definite (singular or badly scaled system)"
  where
    positive = and [ let d = unsafeAt factor (i*n+i) in finite d && d > 0 | i <- [0 .. n-1] ]
    factor = runSTUArray $ do
      l <- newDoubles (n*n)
      loop 0 n $ \i -> loop (unsafeAt as i) (unsafeAt ae i) $ \k -> do
        let j = fromIntegral (unsafeAt ac k)
        when (j <= i) $ do
          old <- unsafeRead l (i*n+j)
          unsafeWrite l (i*n+j) (old + unsafeAt av k)
      loop 0 n $ \i -> do
        d <- unsafeRead l (i*n+i)
        when (d == 0) (unsafeWrite l (i*n+i) 1)
      let dotRows !i !j !k !acc
            | k >= j = return acc
            | otherwise = do
                x <- unsafeRead l (i*n+k)
                y <- unsafeRead l (j*n+k)
                dotRows i j (k+1) (acc + x*y)
      loop 0 n $ \j -> do
        s <- dotRows j j 0 0
        d <- unsafeRead l (j*n+j)
        let pivot = sqrt (d - s)   -- NaN when not positive; checked by the caller
        unsafeWrite l (j*n+j) pivot
        loop (j+1) n $ \i -> do
          s' <- dotRows i j 0 0
          x <- unsafeRead l (i*n+j)
          unsafeWrite l (i*n+j) ((x - s') / pivot)
      return l

choleskySolve :: Int -> UArray Int Double -> Vec -> Vec
choleskySolve n !l !b = runSTUArray $ do
  x <- newDoubles n
  let forwardDot !i !k !acc
        | k >= i = return acc
        | otherwise = do xk <- unsafeRead x k; forwardDot i (k+1) (acc + unsafeAt l (i*n+k) * xk)
      backwardDot !i !k !acc
        | k >= n = return acc
        | otherwise = do xk <- unsafeRead x k; backwardDot i (k+1) (acc + unsafeAt l (k*n+i) * xk)
  loop 0 n $ \i -> do
    s <- forwardDot i 0 0
    unsafeWrite x i ((unsafeAt b i - s) / unsafeAt l (i*n+i))
  forM_ [n-1, n-2 .. 0] $ \i -> do
    s <- backwardDot i (i+1) 0
    y <- unsafeRead x i
    unsafeWrite x i ((y - s) / unsafeAt l (i*n+i))
  return x

-- ---------------------------------------------------------------------------
-- cycle

-- | Chebyshev smoothing of A x = b on D^-1 A over [lambdaMin, lambdaMax],
-- from x (or from zero when there is none).
chebyshev :: Int -> Level -> Maybe Vec -> Vec -> Vec
chebyshev degree level start b = go 1 x0 r0 d0 (1 / sigma)
  where
    a = lvA level
    dInv = lvDiagInv level
    theta = (lvLambdaMax level + lvLambdaMin level) / 2
    delta = (lvLambdaMax level - lvLambdaMin level) / 2
    sigma = theta / delta
    zero = vecZero (vecSize b)
    x0 = maybe zero id start
    r0 = maybe b (\x -> vecLin 1 b (-1) (matApply a x)) start
    d0 = axpyScaled 0 zero (1 / theta) dInv r0
    go :: Int -> Vec -> Vec -> Vec -> Double -> Vec
    go k x r d rho
      | k >= degree = x'
      | otherwise =
          let r' = vecLin 1 r (-1) (matApply a d)
              rho' = 1 / (2 * sigma - rho)
              d' = axpyScaled (rho' * rho) d (2 * rho' / delta) dInv r'
          in go (k+1) x' r' d' rho'
      where x' = vecLin 1 x 1 d

-- | One V-cycle applied to a residual: an approximation of A^-1 r, symmetric
-- positive definite as an operator.
vcycle :: Hierarchy -> Vec -> Vec
vcycle hierarchy = descend (hyLevels hierarchy)
  where
    degree = hyDegree hierarchy
    descend [] b = choleskySolve (hyCoarseN hierarchy) (hyCoarseFactor hierarchy) b
    descend (level : coarser) b =
      let x1 = chebyshev degree level Nothing b
          residual = vecLin 1 b (-1) (matApply (lvA level) x1)
          correction = descend coarser (matApply (lvR level) residual)
          x2 = vecLin 1 x1 1 (matApply (lvP level) correction)
      in chebyshev degree level (Just x2) b
