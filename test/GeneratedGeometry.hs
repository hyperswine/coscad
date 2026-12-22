-- | A reproducible, dependency-free geometry corpus. The oracle operates
-- on dimensions and corners, never the compiler's Shape or bounding boxes.
module Main (main) where

import Control.Exception (bracket, evaluate)
import Control.Monad (forM_, unless, when)
import Coscad.Backend (nativeCSGMesh)
import Coscad.Mesh (Tri, parseStlAscii)
import Coscad.Parser (parseProgram)
import qualified Data.Map.Strict as M
import Data.Word (Word64)
import System.Directory (doesFileExist, getTemporaryDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), die)
import System.IO (hClose, openTempFile)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Text.Read (readMaybe)

data Solid
  = Plain | Join | Common | Minus | Bore | Prism | Array | Loft
  | SweepTaper | SweepHollow | SweepClosed | SweepTwist | ChamferBox
  deriving (Eq, Show, Enum, Bounded)
data Op = Move Int Int Int | Turn Int | Scale Int | Undo Int deriving Show
data Trial = Trial Solid Int Int Int [Op] deriving Show
type Point = (Double, Double, Double)

-- Word64 wraparound keeps a replay identical on all supported targets.
generate :: Word64 -> (Trial,Word64)
generate seed =
  let step x = x * 6364136223846793005 + 1442695040888963407
      stream = iterate step (step seed)
      draw :: Int -> Int -> Int
      draw i n = fromIntegral ((stream !! i `div` 65536) `mod` fromIntegral n) :: Int
      op i = case draw (i+6) 4 of
        0 -> Move (draw (i+14) 31 - 15) (draw (i+22) 41 - 20) (draw (i+30) 9 - 4)
        1 -> Turn (draw (i+14) 359 + 1)
        2 -> Scale (draw (i+14) 3 + 1)
        _ -> Undo (draw (i+14) 179 + 1)
   in (Trial (toEnum (draw 0 (fromEnum (maxBound :: Solid)+1)))
             (draw 1 30 + 2) (draw 2 30 + 2) (draw 3 30 + 2)
             [op i | i <- [0 .. draw 4 7]], stream !! 38)

stage :: Op -> String
stage (Move a b c) = " |> move " ++ unwords (map show [a,b,c])
stage (Turn a) = " |> rotz " ++ show a
stage (Scale k) = " |> scale " ++ unwords (replicate 3 (show k))
stage (Undo a) = stage (Turn a) ++ stage (Turn (-a))

sourceWith :: Bool -> Int -> Trial -> String
sourceWith glyph twistDir (Trial kind a b c ops) =
  let dims = unwords (map show [a,b,c])
      cube = if glyph then "▣ " ++ dims ++ " 0" else "box " ++ dims
      shifted = "(base |> x " ++ show (fromIntegral a / 2 :: Double) ++ ")"
      binary word sign = "base " ++ (if glyph then sign else "|> " ++ word) ++ " " ++ shifted
      rect k = let x = k * fromIntegral a; y = k * fromIntegral b
                in "(poly " ++ unwords (map show ([-x,-y,x,-y,x,y,-x,y] :: [Double])) ++ ")"
      ring = if glyph then "(" ++ rect 0.5 ++ " ⊖ " ++ rect 0.25 ++ ")"
                      else "(" ++ rect 0.5 ++ " |> cut " ++ rect 0.25 ++ ")"
      loopL = show (a + 4)
      loopW = show (b + 4)
      body = case kind of
        Plain -> "base"
        Join -> binary "add" "⊕"
        Common -> binary "isect" "∩"
        Minus -> binary "cut" "⊖"
        Bore -> "base |> cut (box " ++ unwords (map show [fromIntegral a/2,fromIntegral b/2,fromIntegral c+2 :: Double]) ++ ")"
        Prism -> rect 0.5 ++ " |> extrude " ++ show c
        Array -> "repeat i 3 (base |> x (i * " ++ show (2*a) ++ "))"
        Loft -> "loft 0 " ++ rect 0.5 ++ " " ++ show c ++ " " ++ rect 0.25
        SweepTaper -> rect 0.5 ++ " |> sweep { taper 0.5 } 0 0 0 0 0 " ++ show c
        SweepHollow -> ring ++ " |> sweep 0 0 0 0 0 " ++ show c
        SweepClosed -> "(poly -1 -1 1 -1 1 1 -1 1) |> sweep { closed } 0 0 0 "
          ++ loopL ++ " 0 0 " ++ loopL ++ " " ++ loopW ++ " 0 0 " ++ loopW ++ " 0"
        SweepTwist -> rect 0.5 ++ " |> sweep { twist " ++ show (twistDir * 180) ++ " } 0 0 0 0 0 " ++ show c
        ChamferBox -> "base |> chamfer top+rt 0.5"
   in "base = " ++ cube ++ "\nmain = (" ++ body ++ ")" ++ concatMap stage ops ++ "\n"

source :: Bool -> Trial -> String
source glyph = sourceWith glyph 1

transform :: Op -> Point -> Point
transform (Move a b c) (x,y,z) = (x+fromIntegral a,y+fromIntegral b,z+fromIntegral c)
transform (Scale k) (x,y,z) = let s = fromIntegral k in (s*x,s*y,s*z)
transform (Turn a) (x,y,z) = let t = fromIntegral a*pi/180 in (x*cos t-y*sin t,x*sin t+y*cos t,z)
transform (Undo _) p = p

-- Expected volume and extrema. The two overlapping boxes are offset
-- by half a width, so all three Boolean results have closed forms.
oracle :: Trial -> [Double]
oracle (Trial kind a b c ops) =
  let w = fromIntegral a; d = fromIntegral b; h = fromIntegral c
      s3 = product [fromIntegral k ** 3 | Scale k <- ops]
      (vol0,xs,ys,zs) = case kind of
        Join -> (w*d*h*1.5,[-w/2,w],[-d/2,d/2],[-h/2,h/2])
        Common -> (w*d*h*0.5,[0,w/2],[-d/2,d/2],[-h/2,h/2])
        Minus -> (w*d*h*0.5,[-w/2,0],[-d/2,d/2],[-h/2,h/2])
        Array -> (w*d*h*3,[-w/2,4.5*w],[-d/2,d/2],[-h/2,h/2])
        Bore -> (w*d*h*0.75,[-w/2,w/2],[-d/2,d/2],[-h/2,h/2])
        Loft -> (w*d*h*(7/12),[-w/2,w/2],[-d/2,d/2],[0,h])
        SweepTaper -> (w*d*h*(7/12),[-w/2,w/2],[-d/2,d/2],[0,h])
        SweepHollow -> (w*d*h*0.75,[-w/2,w/2],[-d/2,d/2],[0,h])
        SweepClosed -> (8*(w+4+d+4),[-1,w+5],[-1,d+5],[-1,1])
        SweepTwist -> (w*d*h,[-w/2,w/2],[-d/2,d/2],[0,h])
        ChamferBox -> (w*d*h - 0.125*d,[-w/2,w/2],[-d/2,d/2],[-h/2,h/2])
        Prism -> (w*d*h,[-w/2,w/2],[-d/2,d/2],[0,h])
        Plain -> (w*d*h,[-w/2,w/2],[-d/2,d/2],[-h/2,h/2])
      corners = [foldl (flip transform) (x,y,z) ops | x <- xs, y <- ys, z <- zs]
   in vol0*s3 : bounds corners

bounds :: [Point] -> [Double]
bounds points = let (xs,ys,zs) = unzip3 points in [f vs | f <- [minimum,maximum], vs <- [xs,ys,zs]]

-- Integrate x over the surface projected on YZ. For an outward oriented
-- closed mesh the divergence theorem gives the volume, with its sign.
measure :: [Tri] -> Either String [Double]
measure [] = Left "empty mesh"
measure ts
  | any (\x -> isNaN x || isInfinite x) (concatMap (\(x,y,z) -> [x,y,z]) points) = Left "nonfinite coordinate"
  | any degenerate ts = Left "zero-area triangle"
  | any (/= (2,0)) (M.elems incidence) = Left "open, nonmanifold or reversed edge"
  | otherwise = Right (sum (map flux ts) : bounds points)
  where
    points = concat [[a,b,c] | (a,b,c) <- ts]
    incidence = M.fromListWith (\(i,x) (j,y) -> (i+j,x+y))
      [ ((min u v,max u v),(1::Int,if u < v then 1 else -1 :: Int))
      | (a,b,c) <- ts, (u,v) <- [(a,b),(b,c),(c,a)] ]
    flux ((x,y,z),(u,v,w),(p,q,r)) = (x+u+p)*((v-y)*(r-z)-(w-z)*(q-y))/6
    degenerate ((x,y,z),(u,v,w),(p,q,r)) =
      (v-y)*(r-z) == (w-z)*(q-y) && (w-z)*(p-x) == (u-x)*(r-z) && (u-x)*(q-y) == (v-y)*(p-x)

close :: [Double] -> [Double] -> Bool
close as bs = length as == length bs && and (zipWith (\a b -> abs (a-b) <= 1e-5 * max 1 (abs a)) as bs)

-- Each candidate strictly reduces either the transform count or a dimension.
-- Keep the same property failure, not a new parse error from a broken shrink.
shrink :: Trial -> [Trial]
shrink (Trial kind a b c ops) =
  [Trial kind a b c (take i ops ++ drop (i+1) ops) | i <- [0..length ops-1]]
  ++ [Trial kind x y z ops | (x,y,z) <- [(2,b,c),(a,2,c),(a,b,2)], (x,y,z) /= (a,b,c)]

reduce :: (Trial -> IO Bool) -> Trial -> IO Trial
reduce fails t = seek (shrink t)
  where
    seek [] = pure t
    seek (u:us) = do
      bad <- fails u
      if bad then reduce fails u else seek us

-- Use a unique source/output pair for each baseline invocation. Never
-- compare with an STL left by a previous process.
baseline :: FilePath -> String -> IO (Either String [Double])
baseline bin program = do
  tmp <- getTemporaryDirectory
  let acquire = do
        (name,h) <- openTempFile tmp "coscad-property.coscad"
        hClose h
        pure name
      clean name = forM_ [name,name++".stl",name++".scad"] $ \p -> doesFileExist p >>= \yes -> when yes (removeFile p)
  bracket acquire clean $ \file -> do
    writeFile file program
    result <- timeout 15000000 (readProcessWithExitCode bin ["stl",file,"-o",file++".stl"] "")
    case result of
      Nothing -> pure (Left "baseline timeout")
      Just (ExitSuccess,_,_) -> do
        text <- readFile (file++".stl")
        _ <- evaluate (length text)
        pure (parseStlAscii text >>= measure)
      Just (code,_,err) -> pure (Left ("baseline " ++ show code ++ ": " ++ take 200 err))

type Failure = (String,String)

check :: Maybe FilePath -> Trial -> IO (Maybe Failure)
check against t@(Trial kind _ _ _ _) = do
  let build code = case parseProgram code of
        Left why -> pure (Left why)
        Right (_,shape) -> (>>= measure) <$> nativeCSGMesh shape
      input = source False t
      expected = oracle t
      mismatch prop xs ys = Just (prop,show xs ++ " vs " ++ show ys)
      analyticOk act = case (kind, expected, act) of
        -- Tessellated half-turn twist approximates the prism volume to ~0.5%
        -- and rotates intermediate stations past the end rectangle's XY box;
        -- check volume within 2% and exact Z extrema, plus handedness below.
        (SweepTwist, v0:_:_:z0:_:_:z1:[], v:_:_:az0:_:_:az1:[]) ->
          abs (v - v0) <= 0.02 * v0 && close [z0, z1] [az0, az1]
        _ -> close expected act
  wordsOut <- build input
  glyphOut <- build (source True t)
  case (wordsOut,glyphOut) of
    (Left e,_) -> pure (Just ("word mesh",e))
    (_,Left e) -> pure (Just ("glyph mesh",e))
    (Right actual,Right other)
      | not (analyticOk actual) -> pure (mismatch "analytic" expected actual)
      | not (close actual other) -> pure (mismatch "spelling" actual other)
      | otherwise -> do
          handed <- if kind == SweepTwist
            then do
              rev <- build (sourceWith False (-1) t)
              pure $ case rev of
                Left e -> Just ("twist handedness mesh", e)
                Right r -> case (actual, r) of
                  (v1:_, v2:_) | not (close [v1] [v2]) -> mismatch "twist handedness" [v1] [v2]
                  _ -> Nothing
            else pure Nothing
          case (handed, against) of
            (Just f, _) -> pure (Just f)
            (Nothing, Nothing) -> pure Nothing
            (Nothing, Just bin) -> do
              old <- baseline bin input
              pure $ case old of
                Left e -> Just ("baseline",e)
                Right v | not (close v actual) -> mismatch "revision" v actual
                _ -> Nothing

invalid :: Trial -> Word64 -> String
invalid t i = source False t ++ case i `mod` 8 of
  0 -> "  |> move 1 2\n"
  1 -> "  |> add (⭘ 2)\n"
  2 -> "  |> cut missing\n"
  3 -> "  |> extrude 2\n"
  4 -> "  |> add (box 1 2)\n"
  5 -> "  |> add (⭘ 1 |> sweep { closed } 0 0 0 0 0 10)\n"
  6 -> "  |> add (⭘ 1 |> sweep { taper 0 } 0 0 0 0 0 10)\n"
  _ -> "  |> chamfer top 1\n"

run :: Int -> Word64 -> Maybe FilePath -> IO ()
run count seed against = do
  -- The shrinker itself is tested even when all generated programs pass.
  small <- reduce (\(Trial _ _ _ _ ops) -> pure (not (null ops))) (Trial Plain 9 7 3 [Turn 90,Scale 2])
  case small of
    Trial _ 2 2 2 [_] -> pure ()
    _ -> die "shrinker failed to retain one necessary operation"
  let loop n s
        | n == count = putStrLn (show count ++ " generated pairs passed, seed " ++ show seed ++ ", baseline " ++ show against)
        | otherwise = do
          let (t,next) = generate s
              test trial = case parseProgram (invalid trial s) of
                Right _ -> pure (Just ("invalid accepted", invalid trial s))
                Left _ -> check against trial
          failure <- test t
          case failure of
            Nothing -> loop (n+1) next
            Just (prop,details) -> do
              reduced <- reduce (\x -> (== Just prop) . fmap fst <$> test x) t
              let render = case prop of
                    "invalid accepted" -> flip invalid s
                    "glyph mesh" -> source True
                    _ -> source False
              die (prop ++ " at case " ++ show n ++ ", replay seed " ++ show s ++ "\n" ++ details
                   ++ "\nOriginal:\n" ++ render t ++ "Reduced:\n" ++ render reduced)
  loop (0::Int) seed

main :: IO ()
main = do
  args <- getArgs
  let usage = die "usage: generated-geometry [COUNT SEED [BASELINE-COSCAD]]"
  case args of
    [] -> run 64 20261222 Nothing
    n:s:rest | Just count <- readMaybe n, count > 0, Just seed <- readMaybe s -> do
      unless (length rest <= 1) usage
      run count seed (case rest of [bin] -> Just bin; _ -> Nothing)
    _ -> usage
