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

data Solid = Plain | Join | Common | Minus | Bore | Prism | Array | Loft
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

source :: Bool -> Trial -> String
source glyph (Trial kind a b c ops) =
  let dims = unwords (map show [a,b,c])
      cube = if glyph then "▣ " ++ dims ++ " 0" else "box " ++ dims
      shifted = "(base |> x " ++ show (fromIntegral a / 2 :: Double) ++ ")"
      binary word sign = "base " ++ (if glyph then sign else "|> " ++ word) ++ " " ++ shifted
      rect k = let x = k * fromIntegral a; y = k * fromIntegral b
                in "(poly " ++ unwords (map show ([-x,-y,x,-y,x,y,-x,y] :: [Double])) ++ ")"
      body = case kind of
        Plain -> "base"
        Join -> binary "add" "⊕"
        Common -> binary "isect" "∩"
        Minus -> binary "cut" "⊖"
        Bore -> "base |> cut (box " ++ unwords (map show [fromIntegral a/2,fromIntegral b/2,fromIntegral c+2 :: Double]) ++ ")"
        Prism -> rect 0.5 ++ " |> extrude " ++ show c
        Array -> "repeat i 3 (base |> x (i * " ++ show (2*a) ++ "))"
        Loft -> "loft 0 " ++ rect 0.5 ++ " " ++ show c ++ " " ++ rect 0.25
   in "base = " ++ cube ++ "\nmain = (" ++ body ++ ")" ++ concatMap stage ops ++ "\n"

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
      (factor,xs) = case kind of
        Join -> (1.5,[-w/2,w])
        Common -> (0.5,[0,w/2])
        Minus -> (0.5,[-w/2,0])
        Array -> (3,[-w/2,4.5*w])
        Bore -> (0.75,[-w/2,w/2])
        Loft -> (7/12,[-w/2,w/2])
        _ -> (1,[-w/2,w/2])
      zs = if kind `elem` [Prism,Loft] then [0,h] else [-h/2,h/2]
      corners = [foldl (flip transform) (x,y,z) ops | x <- xs, y <- [-d/2,d/2], z <- zs]
   in w*d*h*factor*product [fromIntegral k ** 3 | Scale k <- ops] : bounds corners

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
check against t = do
  let build code = case parseProgram code of
        Left why -> pure (Left why)
        Right (_,shape) -> (>>= measure) <$> nativeCSGMesh shape
      input = source False t
      expected = oracle t
      mismatch prop xs ys = Just (prop,show xs ++ " vs " ++ show ys)
  wordsOut <- build input
  glyphOut <- build (source True t)
  case (wordsOut,glyphOut) of
    (Left e,_) -> pure (Just ("word mesh",e))
    (_,Left e) -> pure (Just ("glyph mesh",e))
    (Right actual,Right other)
      | not (close expected actual) -> pure (mismatch "analytic" expected actual)
      | not (close actual other) -> pure (mismatch "spelling" actual other)
      | otherwise -> case against of
          Nothing -> pure Nothing
          Just bin -> do
            old <- baseline bin input
            pure $ case old of
              Left e -> Just ("baseline",e)
              Right v | not (close v actual) -> mismatch "revision" v actual
              _ -> Nothing

invalid :: Trial -> Word64 -> String
invalid t i = source False t ++ case i `mod` 5 of
  0 -> "  |> move 1 2\n"
  1 -> "  |> add (⭘ 2)\n"
  2 -> "  |> cut missing\n"
  3 -> "  |> extrude 2\n"
  _ -> "  |> add (box 1 2)\n"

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
