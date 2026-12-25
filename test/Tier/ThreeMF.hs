-- | Native 3MF export tier: ZIP/CRC-32 integrity, 3MF XML and transform
-- encoding, filament/colour hint resolution, and end-to-end `coscad export --3mf`
-- tests on single parts and multi-object / filament-tagged assemblies.
module Tier.ThreeMF
  ( threeMFTier
  )
where

import Coscad.Json (JValue (..), asArray, decode, lookupKey)
import Coscad.Linalg (matIdentity, rodMat)
import Coscad.Mesh.Indexed (indexedMesh)
import Coscad.ThreeMF
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import Data.List (isInfixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Harness
import System.Directory (doesFileExist, findExecutable)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

threeMFTier :: T -> IO ()
threeMFTier t = do
  section "3mf"
  pureZipAndXmlTests t
  cliThreeMFTests t

pureZipAndXmlTests :: T -> IO ()
pureZipAndXmlTests t = do
  -- Standard IEEE 802.3 CRC-32 check value
  assertT t "crc32 matches standard IEEE check value for \"123456789\""
    (crc32 (BS8.pack "123456789") == 0xCBF43926)
    (show (crc32 (BS8.pack "123456789")))

  -- ZIP pack/unpack round-trip & determinism
  let entries =
        [ ("[Content_Types].xml", BS8.pack "<Types/>")
        , ("empty.txt", BS.empty)
        , ("3D/model.xml", BS8.pack "<model unit=\"millimeter\"/>")
        ]
      z1 = packZip entries
      z2 = packZip entries
  assertT t "packZip is deterministic" (z1 == z2) "packed bytes differed"
  assertT t "unpackStoredZip round-trips all entries with CRC verification"
    (unpackStoredZip z1 == Right entries)
    (show (unpackStoredZip z1))
  -- Corrupt one byte in the payload of the first entry and verify CRC check catches it
  let corruptIdx = 30 + length "[Content_Types].xml"
      corrupted = BS.take corruptIdx z1 <> BS.singleton (BS.index z1 corruptIdx + 1) <> BS.drop (corruptIdx + 1) z1
  assertT t "unpackStoredZip detects CRC-32 corruption"
    (either ("CRC-32 mismatch" `isInfixOf`) (const False) (unpackStoredZip corrupted))
    (show (unpackStoredZip corrupted))

  -- Transform formatting: 3MF Core 1.2.3 row-vector 4x3 convention
  assertT t "formatAffTransform encodes pure translation"
    (formatAffTransform (matIdentity, (10, -2.5, 3)) == "1 0 0 0 1 0 0 0 1 10 -2.5 3")
    (formatAffTransform (matIdentity, (10, -2.5, 3)))
  -- 90° about Z maps (1,0,0) -> (0,1,0) and (0,1,0) -> (-1,0,0)
  -- Row-vector matrix has first row (0, 1, 0), second row (-1, 0, 0), third row (0, 0, 1)
  assertT t "formatAffTransform encodes +90 deg Z rotation in 3MF row-vector order"
    (formatAffTransform (rodMat 90 (0, 0, 1), (5, 6, 7)) == "0 1 0 -1 0 0 0 0 1 5 6 7")
    (formatAffTransform (rodMat 90 (0, 0, 1), (5, 6, 7)))

  -- Colour and filament hint parsing
  assertT t "parseColourHint expands #RGB and normalizes case"
    (parseColourHint "#0f8" == Just "#00FF88" && parseColourHint "#00ae42" == Just "#00AE42" && parseColourHint "GREEN" == Just "#00AE42")
    (show (parseColourHint "#0f8", parseColourHint "#00ae42", parseColourHint "GREEN"))
  assertT t "parseColourHint rejects invalid hex or unknown names"
    (parseColourHint "#12345" == Nothing && parseColourHint "chartreuse-ish" == Nothing)
    (show (parseColourHint "#12345", parseColourHint "chartreuse-ish"))
  assertT t "filamentFromHints returns Nothing when no filament/colour/material/extruder hints exist"
    (filamentFromHints [("seam", "rear"), ("brim", "5")] == Nothing)
    (show (filamentFromHints [("seam", "rear"), ("brim", "5")]))
  assertT t "filamentFromHints extracts filament, colour, and extruder"
    (filamentFromHints [("filament", "green"), ("colour", "#00AE42"), ("extruder", "2")]
      == Just (FilamentSpec "green" "#00AE42" (Just 2)))
    (show (filamentFromHints [("filament", "green"), ("colour", "#00AE42"), ("extruder", "2")]))
  assertT t "filamentFromHints infers colour from filament name when colour= is omitted"
    (filamentFromHints [("filament", "black")] == Just (FilamentSpec "black" "#1A1A1A" Nothing))
    (show (filamentFromHints [("filament", "black")]))

  -- Negative-determinant (mirrored) transform is baked and winding flipped
  case indexedMesh [(0, 0, 0), (1, 0, 0), (0, 1, 0), (0, 0, 1)] [(0, 2, 1), (0, 1, 3), (1, 2, 3), (0, 3, 2)] of
    Left err -> failT t "test tetrahedron mesh" err
    Right tet -> do
      let mirrorX = (((-1, 0, 0), (0, 1, 0), (0, 0, 1)), (10, 0, 0))
          obj = ThreeMFObject "mirrored" tet mirrorX (Just (FilamentSpec "red" "#D62728" Nothing))
          archive = encodeThreeMF [obj]
      case unpackStoredZip archive of
        Left err -> failT t "unpack mirrored 3MF" err
        Right files -> do
          let modelTxt = maybe "" (T.unpack . TE.decodeUtf8) (lookup "3D/3dmodel.model" files)
          assertT t "negative-det transform is baked into vertices and omitted from <item>"
            (not ("transform=" `isInfixOf` modelTxt) && "x=\"9\"" `isInfixOf` modelTxt && "<triangle v1=\"0\" v2=\"1\" v3=\"2\"/>" `isInfixOf` modelTxt)
            modelTxt

cliThreeMFTests :: T -> IO ()
cliThreeMFTests t = do
  exe <- findExecutable "coscad"
  case exe of
    Nothing -> failT t "coscad executable on PATH for 3MF CLI tests" "run with `cabal test`"
    Just bin -> do
      dir <- tempDir "threemf"
      let run args = readProcessWithExitCode bin args ""
          countSub sub s = go s
            where
              go [] = 0 :: Int
              go xs@(_ : rest)
                | take (length sub) xs == sub = 1 + go (drop (length sub) xs)
                | otherwise = go rest
          unzipCheck path = do
            u <- findExecutable "unzip"
            case u of
              Nothing -> return (True, "unzip not installed")
              Just ubin -> do
                (ec, out, err) <- readProcessWithExitCode ubin ["-t", path] ""
                return (ec == ExitSuccess, out ++ err)

      -- 1. Single .coscad part export (explicit -o and default output path)
      writeFile (dir </> "cube.coscad") "main = box 4 5 6\n"
      let outCube = dir </> "cube-out.3mf"
      (c1, o1, e1) <- run ["export", "--3mf", dir </> "cube.coscad", "-o", outCube]
      assertT t "export --3mf on .coscad exits 0 and prints object/triangle/volume summary"
        (c1 == ExitSuccess && null e1 && "1 object, 12 triangles, volume 120.000 mm^3" `isInfixOf` o1)
        (show (c1, o1, e1))
      cubeBytes <- BS.readFile outCube
      (uOk1, uMsg1) <- unzipCheck outCube
      assertT t "single-part .3mf passes unzip -t integrity check" uOk1 uMsg1
      case unpackStoredZip cubeBytes of
        Left err -> failT t "single-part .3mf unpacks cleanly" err
        Right files -> do
          let names = map fst files
              model = maybe "" (T.unpack . TE.decodeUtf8) (lookup "3D/3dmodel.model" files)
              cfg = maybe "" (T.unpack . TE.decodeUtf8) (lookup "Metadata/model_settings.config" files)
          assertT t "single-part .3mf contains required OPC and 3MF entries"
            (names == ["[Content_Types].xml", "_rels/.rels", "3D/3dmodel.model", "Metadata/model_settings.config"])
            (show names)
          assertT t "single-part .3mf has 8 vertices and 12 triangles for box 4 5 6"
            (countSub "<vertex " model == 8 && countSub "<triangle " model == 12 && "name=\"cube\"" `isInfixOf` model)
            model
          assertT t "single-part .3mf model_settings.config names object and extruder 1"
            ("key=\"name\" value=\"cube\"" `isInfixOf` cfg && "key=\"extruder\" value=\"1\"" `isInfixOf` cfg)
            cfg

      -- Default output path beside input
      (c1d, _, e1d) <- run ["export", "--3mf", dir </> "cube.coscad"]
      defExists <- doesFileExist (dir </> "cube.3mf")
      assertT t "export --3mf without -o writes <name>.3mf beside input" (c1d == ExitSuccess && defExists) e1d

      -- 2. Multi-object, filament-tagged .assemble export
      writeFile (dir </> "hull.coscad") "main = box 20 10 5\n"
      writeFile (dir </> "letters.coscad") "main = box 4 2 1\n"
      writeFile (dir </> "rail.coscad") "main = box 50 5 5\n"
      writeFile (dir </> "boat.assemble") $ unlines
        [ "hull    ← hull.coscad ×1 filament=black colour=#000000 material=pla"
        , "letters ← letters.coscad ×1 filament=green colour=#00AE42 extruder=2"
        , "rail    ← rail.coscad ×0 material=aluminium"
        , "asm = hull ⊕ (letters |> x 8 |> y 4 |> z 5) ⊕ (rail |> y 20)"
        ]
      let outBoat = dir </> "boat.3mf"
      (c2, o2, e2) <- run ["export", "--3mf", dir </> "boat.assemble", "-o", outBoat]
      assertT t "export --3mf on multi-filament .assemble exits 0 and skips ×0 hardware"
        (c2 == ExitSuccess && null e2 && "2 objects (2 filaments), 24 triangles" `isInfixOf` o2)
        (show (c2, o2, e2))
      (uOk2, uMsg2) <- unzipCheck outBoat
      assertT t "multi-object .3mf passes unzip -t integrity check" uOk2 uMsg2
      boatBytes <- BS.readFile outBoat
      case unpackStoredZip boatBytes of
        Left err -> failT t "multi-object .3mf unpacks cleanly" err
        Right files -> do
          let model = maybe "" (T.unpack . TE.decodeUtf8) (lookup "3D/3dmodel.model" files)
              cfg = maybe "" (T.unpack . TE.decodeUtf8) (lookup "Metadata/model_settings.config" files)
          assertT t "multi-object 3MF emits <basematerials> with both filament colours"
            ("<basematerials id=\"1\">" `isInfixOf` model
              && "<base name=\"black\" displaycolor=\"#000000\"/>" `isInfixOf` model
              && "<base name=\"green\" displaycolor=\"#00AE42\"/>" `isInfixOf` model)
            model
          assertT t "multi-object 3MF assigns pid/pindex and world transform to letters"
            ("name=\"hull\" type=\"model\" pid=\"1\" pindex=\"0\"" `isInfixOf` model
              && "name=\"letters\" type=\"model\" pid=\"1\" pindex=\"1\"" `isInfixOf` model
              && "transform=\"1 0 0 0 1 0 0 0 1 8 4 5\"" `isInfixOf` model
              && not ("rail" `isInfixOf` model))
            model
          assertT t "multi-object model_settings.config assigns extruder 1 and 2 with filament names"
            ("key=\"name\" value=\"hull\"" `isInfixOf` cfg
              && "key=\"extruder\" value=\"1\"" `isInfixOf` cfg
              && "key=\"filament\" value=\"black\"" `isInfixOf` cfg
              && "key=\"name\" value=\"letters\"" `isInfixOf` cfg
              && "key=\"extruder\" value=\"2\"" `isInfixOf` cfg
              && "key=\"filament\" value=\"green\"" `isInfixOf` cfg)
            cfg

      -- 3. Plate-only .assemble (no asm = ...) with ×2 copies and colour hint
      writeFile (dir </> "plateonly.assemble") $ unlines
        [ "plate 220 220 6"
        , "peg ← letters.coscad ×2 filament=orange"
        ]
      let outPlate = dir </> "plateonly.3mf"
      (c3, o3, e3) <- run ["export", "--3mf", dir </> "plateonly.assemble", "-o", outPlate]
      assertT t "export --3mf handles plate-only .assemble without asm="
        (c3 == ExitSuccess && null e3 && "2 objects (1 filament), 24 triangles" `isInfixOf` o3)
        (show (c3, o3, e3))
      plateBytes <- BS.readFile outPlate
      case unpackStoredZip plateBytes of
        Left err -> failT t "plate-only .3mf unpacks cleanly" err
        Right files -> do
          let model = maybe "" (T.unpack . TE.decodeUtf8) (lookup "3D/3dmodel.model" files)
          assertT t "plate-only .3mf separates ×2 copies and infers orange hex colour"
            ("name=\"peg#1\"" `isInfixOf` model && "name=\"peg#2\"" `isInfixOf` model
              && "displaycolor=\"#FF7F0E\"" `isInfixOf` model
              && "transform=\"1 0 0 0 1 0 0 0 1 9 0 0\"" `isInfixOf` model)
            model

      -- 4. CLI error handling and capabilities
      (ce1, _, ee1) <- run ["export", "--openscad", "--3mf", dir </> "cube.coscad"]
      assertT t "export refuses --openscad and --3mf together"
        (ce1 == ExitFailure 1 && "choose one of" `isInfixOf` ee1) ee1
      (ce2, _, ee2) <- run ["export", "--3mf", dir </> "notes.txt"]
      assertT t "export --3mf refuses unsupported extension"
        (ce2 == ExitFailure 1 && ".coscad or .assemble" `isInfixOf` ee2) ee2
      (ce3, _, ee3) <- run ["export", "--3mf", dir </> "cube.coscad", "-o", dir </> "cube.coscad"]
      assertT t "export --3mf refuses to overwrite its own input"
        (ce3 == ExitFailure 1 && "must not overwrite" `isInfixOf` ee3) ee3
      (ch, oh, _) <- run ["export", "--help"]
      assertT t "export --help documents --3mf" (ch == ExitSuccess && "--3mf" `isInfixOf` oh) oh
      (cc, oc, _) <- run ["capabilities"]
      assertT t "capabilities advertises export-3mf"
        (cc == ExitSuccess && case decode oc of
          Right j -> maybe False (JString "export-3mf" `elem`) (asArray =<< lookupKey "features" j)
          _ -> False) oc
