-- | Embedding CoScad in a Haskell program: parse source text, mesh it in
-- memory with the native kernel, and read the result. Nothing is written to
-- disk and nothing is printed; the caller decides what to do with the mesh.
--
-- Which entry point to use:
--
--   * 'nativeCSGMesh'  - any parsed part, booleans included, through the
--     pinned Manifold kernel, in memory. Empty results are a Left.
--   * 'renderShape'    - the same mesh, but also writes the STL and the
--     part's .scad export to the paths you give.
--   * 'nativeMesh'     - a pure tessellator for a small set of shapes
--     (boxes, cylinders, cones, frusta, affine transforms, lofts). It has no
--     booleans, so it refuses a tree like the one below.
module ExampleEmbed where

import Coscad.Backend (nativeCSGMesh, nativeMesh)
import Coscad.Mesh (meshBounds, meshVolume)
import Coscad.Parser (parseProgramNamed)

-- | A 10 mm cube with a 2 mm radius hole through it.
source :: String
source = unlines
  [ "w = 10"
  , "main = box w w w |> cut (zcyl 2 20)"
  ]

-- | Parse and mesh; returns the triangle count and the volume in mm^3.
embedDemo :: IO (Either String (Int, Double))
embedDemo =
  case parseProgramNamed "embedded.coscad" source of
    Left err -> return (Left err)
    Right (_vars, shape) -> do
      result <- nativeCSGMesh shape
      return $ do
        tris <- result
        let ((x0, _, _), (x1, _, _)) = meshBounds tris
        if abs ((x1 - x0) - 10) > 1e-6
          then Left ("unexpected width " ++ show (x1 - x0))
          else Right (length tris, meshVolume tris)

-- | The restricted tessellator refuses the same part: it has a boolean.
restrictedRefuses :: Either String Bool
restrictedRefuses = do
  (_, shape) <- parseProgramNamed "embedded.coscad" source
  return $ case nativeMesh shape of
    Left _ -> True
    Right _ -> False
