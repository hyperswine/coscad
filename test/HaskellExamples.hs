-- | Keeps examples/haskell/ compiling against the library: each sample is
-- a module of embedded-DSL definitions meant for ghci, so this suite only
-- imports them and renders one shape from each. ExampleEmbed is checked
-- for its result too: the embedding path must mesh a boolean part in memory.
module Main (main) where

import qualified ExampleBookend as B1
import qualified ExampleBookend2 as B2
import qualified ExampleEmbed as E
import qualified ExampleGear as G
import qualified ExampleZigZag as Z
import Coscad.Codegen (renderScad)
import Control.Monad (unless)
import System.Exit (exitFailure)

main :: IO ()
main = do
  let samples =
        [ ("ExampleBookend.tip'", renderScad B1.tip')
        , ("ExampleBookend2.bookendDemo", renderScad B2.bookendDemo)
        , ("ExampleGear.gearDemo", renderScad G.gearDemo)
        , ("ExampleZigZag.spring", renderScad Z.spring)
        ]
      empty = [n | (n, s) <- samples, null s]
  -- box 10 10 10 less a 50-facet cylinder of radius 2: 1000 - 25 * 4 * sin (2 pi / 50) * 10
  let expected = 1000 - 25 * 4 * sin (2 * pi / 50) * 10 :: Double
  embedded <- E.embedDemo
  case embedded of
    Left err -> putStrLn ("ExampleEmbed.embedDemo failed: " ++ err) >> exitFailure
    Right (n, v) -> do
      putStrLn ("ExampleEmbed.embedDemo: " ++ show n ++ " triangles, volume " ++ show v)
      unless (n > 0 && abs (v - expected) < 1e-3) $
        putStrLn ("ExampleEmbed.embedDemo: expected volume " ++ show expected) >> exitFailure
  unless (E.restrictedRefuses == Right True) $
    putStrLn ("ExampleEmbed.restrictedRefuses: nativeMesh accepted a boolean: " ++ show E.restrictedRefuses) >> exitFailure
  mapM_ (\(n, s) -> putStrLn (n ++ ": " ++ show (length s) ++ " chars of OpenSCAD")) samples
  if null empty then putStrLn "haskell examples: all compile and render" else putStrLn ("empty render: " ++ unwords empty) >> exitFailure
