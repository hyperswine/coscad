-- | Native 3MF export (@coscad export --3mf@) for single @.coscad@ parts and
-- multi-object / filament-tagged @.assemble@ assemblies.
--
-- Produces a deterministic, self-contained 3MF Core 1.2.3 archive (PKZIP 2.0
-- stored entries with IEEE CRC-32) containing @[Content_Types].xml@,
-- @_rels/.rels@, @3D/3dmodel.model@, and @Metadata/model_settings.config@
-- (for Bambu Studio, OrcaSlicer, and PrusaSlicer object names and 1-based
-- extruder assignments). No external ZIP library or slicer is required.
module Coscad.ThreeMF
  ( ThreeMFObject (..)
  , FilamentSpec (..)
  , exportThreeMF
  , exportPartThreeMF
  , exportAssembleThreeMF
  , threeMFPathFor
  , encodeThreeMF
  , renderModelXml
  , renderModelSettingsXml
  , formatAffTransform
  , parseColourHint
  , filamentFromHints
  , crc32
  , packZip
  , unpackStoredZip
  )
where

import Control.Monad (foldM, unless, when)
import Coscad.Assemble (AsmResult (..), asmFailure, loadAssembly, selection)
import Coscad.Assembly.Instances (InstanceSnapshot (..), ResolvedInstance (..), loadInstances, protectInputs)
import Coscad.Backend (nativeIndexedCSGMesh)
import Coscad.Geometry (anchorWarnings, bbox, formatAnchorWarning, resolve)
import Coscad.IO (readFileUtf8, writeFileBytesAtomic)
import Coscad.Instance (Aff, affApply)
import Coscad.Linalg (M3, matIdentity, vneg)
import Coscad.Mesh (doubledSheetWarnings, meshBounds, meshVolume)
import Coscad.Mesh.Indexed (IndexedMesh, indexedFaces, indexedTriangles, indexedVertices, mapIndexed, reverseIndexed)
import Coscad.Parser (parseProgramNamed)
import Coscad.Report (Diag (..), Emit, Failure, abort, inputFailure, runCommand)
import Coscad.Shape (Shape (..))
import Coscad.Variants (FlatPart (..), orientForBed)
import Data.Array.Unboxed (UArray, listArray, (!))
import Data.Bits (shiftL, shiftR, xor, (.&.), (.|.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (isHexDigit, toLower, toUpper)
import Data.List (foldl', nub)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word16, Word32, Word8)
import Numeric (showFFloat)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath (replaceExtension, takeBaseName, takeDirectory, takeExtension)
import Text.Printf (printf)
import Text.Read (readMaybe)

-- | Filament, colour, and extruder metadata attached to a 3MF object.
data FilamentSpec = FilamentSpec
  { fsName :: String        -- ^ material or filament tag (e.g. @"black"@, @"PLA"@)
  , fsColour :: String      -- ^ sRGB hex colour @"#RRGGBB"@ or @"#RRGGBBAA"@ (empty = assign palette)
  , fsExtruder :: Maybe Int -- ^ optional explicit 1-based extruder slot
  }
  deriving (Eq, Show)

-- | One physical object to place in a 3MF package.
data ThreeMFObject = ThreeMFObject
  { tmfName :: String
  , tmfMesh :: IndexedMesh
  , tmfTransform :: Aff
  , tmfFilament :: Maybe FilamentSpec
  }
  deriving (Show)

-- | Resolved material assignment for one object inside 'encodeThreeMF'.
data ResolvedObj = ResolvedObj
  { roId :: Int
  , roName :: String
  , roMesh :: IndexedMesh
  , roTransform :: Aff
  , roMaterialIdx :: Maybe Int -- ^ 0-based index into <basematerials id="1">
  , roExtruder :: Int          -- ^ 1-based extruder slot for slicer config
  , roFilament :: Maybe String -- ^ optional filament label
  }

-- | Default @.3mf@ output path beside the input file.
threeMFPathFor :: FilePath -> Maybe FilePath -> FilePath
threeMFPathFor input out = maybe (replaceExtension input ".3mf") id out

-- | Dispatch @coscad export --3mf@ on either a @.coscad@ part or @.assemble@ assembly.
exportThreeMF :: Emit -> FilePath -> Maybe FilePath -> IO (Either Failure ())
exportThreeMF emit input out = case takeExtension input of
  ".coscad" -> exportPartThreeMF emit input out
  ".assemble" -> exportAssembleThreeMF emit input out
  _ -> return (Left (inputFailure ("expected a .coscad or .assemble file for --3mf, got " ++ input)))

-- | Export a single @.coscad@ part to a native @.3mf@ archive.
exportPartThreeMF :: Emit -> FilePath -> Maybe FilePath -> IO (Either Failure ())
exportPartThreeMF emit input out = runCommand $ do
  exists <- doesFileExist input
  unless exists (abort (inputFailure ("file not found: " ++ input)))
  unless (takeExtension input == ".coscad") (abort (inputFailure ("expected a .coscad file, got " ++ input)))
  let outF = threeMFPathFor input out
  protectInputs [input] outF
  src <- readFileUtf8 input
  shape <- case parseProgramNamed input src of
    Left err -> abort (inputFailure err)
    Right (_, sh) -> do
      mapM_ (emit . Warning . formatAnchorWarning input) (anchorWarnings sh)
      return sh
  mesh <- nativeIndexedCSGMesh shape >>= either (abort . inputFailure) return
  let tris = indexedTriangles mesh
  when (null tris) (abort (inputFailure "native: empty mesh"))
  let obj = ThreeMFObject
        { tmfName = takeBaseName input
        , tmfMesh = mesh
        , tmfTransform = (matIdentity, (0, 0, 0))
        , tmfFilament = Nothing
        }
      bytes = encodeThreeMF [obj]
      ((x0, y0, z0), (x1, y1, z1)) = meshBounds tris
  createDirectoryIfMissing True (takeDirectory outF)
  writeFileBytesAtomic outF bytes
  printf "Wrote %s: 1 object, %d triangles, volume %.3f mm^3, bounds [%.2f %.2f %.2f] .. [%.2f %.2f %.2f]\n"
    outF (length tris) (meshVolume tris) x0 y0 z0 x1 y1 z1
  mapM_ (emit . Warning) (doubledSheetWarnings tris)

-- | Export a @.assemble@ assembly to a multi-object, filament-tagged @.3mf@ archive.
exportAssembleThreeMF :: Emit -> FilePath -> Maybe FilePath -> IO (Either Failure ())
exportAssembleThreeMF emit input out = runCommand $ do
  exists <- doesFileExist input
  unless exists (abort (inputFailure ("file not found: " ++ input)))
  unless (takeExtension input == ".assemble") (abort (inputFailure ("expected a .assemble file, got " ++ input)))
  let outF = threeMFPathFor input out
  ar <- loadAssembly emit [] input >>= either (abort . asmFailure) return
  (objs, deps) <- case arAsm ar of
    Just _ -> buildAssembledObjects emit input
    Nothing | not (null (arConstraints ar)) -> buildAssembledObjects emit input
    Nothing -> buildFlatObjects input ar
  when (null objs) (abort (inputFailure (input ++ ": assembly has no objects to export")))
  protectInputs deps outF
  let bytes = encodeThreeMF objs
      totalTris = sum (map (length . indexedFaces . tmfMesh) objs)
      filaments = nub [fsName f | Just f <- map tmfFilament objs]
      filNote = if null filaments then "" else " (" ++ show (length filaments) ++ " " ++ plural (length filaments) "filament" ++ ")"
  createDirectoryIfMissing True (takeDirectory outF)
  writeFileBytesAtomic outF bytes
  printf "Wrote %s: %d %s%s, %d triangles\n"
    outF (length objs) (plural (length objs) "object") filNote totalTris

plural :: Int -> String -> String
plural 1 w = w
plural _ w = w ++ "s"

-- | Build 3MF objects from resolved physical assembly instances (with exact
-- world transforms and inherited part hints). Printable instances are preferred;
-- if every instance is assembly-only (×0), all instances are exported.
buildAssembledObjects :: Emit -> FilePath -> IO ([ThreeMFObject], [FilePath])
buildAssembledObjects emit input = do
  snap <- loadInstances emit input >>= either abort return
  let allInsts = isInstances snap
      printable = filter (not . riAssemblyOnly) allInsts
      chosen = if null printable then allInsts else printable
  (_, revObjs) <- foldM renderOne (Map.empty, []) chosen
  return (reverse revObjs, map fst (isSources snap))
  where
    renderOne (cache, acc) inst = do
      (mesh, cache') <- case Map.lookup (riSource inst) cache of
        Just m -> return (m, cache)
        Nothing -> do
          m <- nativeIndexedCSGMesh (riShape inst) >>= either (abort . inputFailure) return
          when (null (indexedFaces m)) (abort (inputFailure (riId inst ++ ": empty mesh")))
          return (m, Map.insert (riSource inst) m cache)
      let obj = ThreeMFObject
            { tmfName = riId inst
            , tmfMesh = mesh
            , tmfTransform = riTransform inst
            , tmfFilament = filamentFromHints (riHints inst)
            }
      return (cache', obj : acc)

-- | Fallback for plate-only @.assemble@ files with no @asm@ or constraints:
-- orient each printable part for the bed and place copies side by side along +X.
buildFlatObjects :: FilePath -> AsmResult -> IO ([ThreeMFObject], [FilePath])
buildFlatObjects input ar = do
  let printable = filter ((> 0) . fpCount) (arFlat ar)
      chosen = if null printable then arFlat ar else printable
      deps = input : map (fst . selection . fpSource) chosen
  (_, revObjs) <- foldM placeFlat (0 :: Double, []) chosen
  return (reverse revObjs, deps)
  where
    gapMm = 5.0
    placeFlat (cursorX, acc) fp = do
      let oriented = resolve (orientForBed (fpDown fp) (fpShape fp))
          (lo, hi) = bbox oriented
          norm = Translate (vneg lo) oriented
          width = fst3 hi - fst3 lo
      mesh <- nativeIndexedCSGMesh norm >>= either (abort . inputFailure) return
      when (null (indexedFaces mesh)) (abort (inputFailure (fpName fp ++ ": empty mesh")))
      let count = max 1 (fpCount fp)
          fil = filamentFromHints (fpHints fp)
          mkCopy i =
            let xOff = cursorX + fromIntegral (i - 1) * (width + gapMm)
                label = if count == 1 then fpName fp else fpName fp ++ "#" ++ show i
             in ThreeMFObject label mesh (matIdentity, (xOff, 0, 0)) fil
          copies = map mkCopy [1 .. count]
          nextX = cursorX + fromIntegral count * (width + gapMm)
      return (nextX, reverse copies ++ acc)
    fst3 (x, _, _) = x

-- ============================================================
-- Filament and colour hints
-- ============================================================

-- | Extract a 'FilamentSpec' from assembly part hints (@filament=@, @colour=@,
-- @color=@, @material=@, @extruder=@). Returns 'Nothing' when none of those
-- hints are present.
filamentFromHints :: [(String, String)] -> Maybe FilamentSpec
filamentFromHints hints =
  let norm = [(map toLower k, v) | (k, v) <- hints]
      mFil = lookup "filament" norm
      mCol = case lookup "colour" norm of
        Just c -> Just c
        Nothing -> lookup "color" norm
      mMat = lookup "material" norm
      mExt = lookup "extruder" norm >>= \s -> case readMaybe s of
        Just n | n >= 1 -> Just n
        _ -> Nothing
   in case (mFil, mCol, mMat, mExt) of
        (Nothing, Nothing, Nothing, Nothing) -> Nothing
        _ ->
          let label = case mFil of
                Just f -> f
                Nothing -> case mMat of
                  Just m -> m
                  Nothing -> case mCol of
                    Just c -> c
                    Nothing -> maybe "default" (\e -> "extruder-" ++ show e) mExt
              colour = case mCol >>= parseColourHint of
                Just hex -> hex
                Nothing -> case mFil >>= parseColourHint of
                  Just hex -> hex
                  Nothing -> ""
           in Just (FilamentSpec label colour mExt)

-- | Parse a CSS-style hex colour (@#RGB@, @#RRGGBB@, @#RRGGBBAA@) or a common
-- colour name into an uppercase 3MF sRGB hex string (@#RRGGBB@ or @#RRGGBBAA@).
parseColourHint :: String -> Maybe String
parseColourHint raw = case raw of
  '#' : hex
    | length hex == 3 && all isHexDigit hex ->
        let u = map toUpper hex
         in Just ('#' : concatMap (\c -> [c, c]) u)
    | (length hex == 6 || length hex == 8) && all isHexDigit hex ->
        Just ('#' : map toUpper hex)
  _ -> lookup (map toLower raw) namedColours

namedColours :: [(String, String)]
namedColours =
  [ ("black", "#1A1A1A")
  , ("white", "#F5F5F5")
  , ("red", "#D62728")
  , ("green", "#00AE42")
  , ("blue", "#1F77B4")
  , ("yellow", "#F4D03F")
  , ("orange", "#FF7F0E")
  , ("gray", "#808080")
  , ("grey", "#808080")
  , ("silver", "#C0C0C0")
  , ("cyan", "#17BECF")
  , ("magenta", "#E377C2")
  , ("purple", "#9467BD")
  , ("brown", "#8C564B")
  , ("pink", "#F781BF")
  , ("gold", "#D4AF37")
  , ("navy", "#1B365D")
  , ("teal", "#008080")
  , ("lime", "#84CC16")
  , ("olive", "#808000")
  ]

defaultPalette :: [String]
defaultPalette =
  [ "#1F77B4", "#FF7F0E", "#00AE42", "#D62728"
  , "#9467BD", "#8C564B", "#17BECF", "#F4D03F"
  ]

-- ============================================================
-- 3MF XML generation
-- ============================================================

-- | Encode a list of 3MF objects into a complete, deterministic @.3mf@ ZIP archive.
encodeThreeMF :: [ThreeMFObject] -> BS.ByteString
encodeThreeMF objs =
  let (materials, resolved) = resolveObjects objs
      modelBytes = utf8Bytes (renderModelXml materials resolved)
      settingsBytes = utf8Bytes (renderModelSettingsXml resolved)
   in packZip
        [ ("[Content_Types].xml", utf8Bytes contentTypesXml)
        , ("_rels/.rels", utf8Bytes packageRelsXml)
        , ("3D/3dmodel.model", modelBytes)
        , ("Metadata/model_settings.config", settingsBytes)
        ]

-- | Assign base material indices, 1-based extruder slots, and bake any
-- negative-determinant (mirrored) transforms into the mesh so triangle winding
-- remains outward-facing in every slicer.
resolveObjects :: [ThreeMFObject] -> ([(String, String)], [ResolvedObj])
resolveObjects objs =
  let anyTagged = any (maybe False (const True) . tmfFilament) objs
      step (matMap, matsRev, nextExt, objsRev) (oid, obj) =
        let (mesh', aff') = normalizeWinding (tmfMesh obj) (tmfTransform obj)
            spec = case tmfFilament obj of
              Just f -> Just f
              Nothing | anyTagged -> Just (FilamentSpec "default" "#C0C0C0" Nothing)
              Nothing -> Nothing
         in case spec of
              Nothing ->
                let ro = ResolvedObj oid (tmfName obj) mesh' aff' Nothing 1 Nothing
                 in (matMap, matsRev, nextExt, ro : objsRev)
              Just f ->
                let key = (fsName f, fsColour f, fsExtruder f)
                 in case Map.lookup key matMap of
                      Just (pidx, ext) ->
                        let ro = ResolvedObj oid (tmfName obj) mesh' aff' (Just pidx) ext (Just (fsName f))
                         in (matMap, matsRev, nextExt, ro : objsRev)
                      Nothing ->
                        let pidx = length matsRev
                            col = if null (fsColour f)
                              then defaultPalette !! (pidx `mod` length defaultPalette)
                              else fsColour f
                            ext = maybe nextExt id (fsExtruder f)
                            nextExt' = max (nextExt + 1) (ext + 1)
                            matMap' = Map.insert key (pidx, ext) matMap
                            ro = ResolvedObj oid (tmfName obj) mesh' aff' (Just pidx) ext (Just (fsName f))
                         in (matMap', (fsName f, col) : matsRev, nextExt', ro : objsRev)
      startId = if anyTagged then 2 else 1
      (_, finalMatsRev, _, finalObjsRev) = foldl' step (Map.empty, [], 1, []) (zip [startId ..] objs)
   in (reverse finalMatsRev, reverse finalObjsRev)

-- | If an affine transform has negative determinant (reflection), bake it into
-- the mesh and flip triangle winding so the 3MF item uses the identity transform.
normalizeWinding :: IndexedMesh -> Aff -> (IndexedMesh, Aff)
normalizeWinding mesh aff@(m, _)
  | det3 m < 0 = case mapIndexed (affApply aff) mesh of
      Right baked -> (reverseIndexed baked, (matIdentity, (0, 0, 0)))
      Left _ -> (mesh, aff)
  | otherwise = (mesh, aff)

det3 :: M3 -> Double
det3 ((a, b, c), (d, e, f), (g, h, i)) =
  a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g)

-- | Render @3D/3dmodel.model@ (3MF Core Specification 1.2.3, millimetres).
renderModelXml :: [(String, String)] -> [ResolvedObj] -> String
renderModelXml materials objs =
  concat
    [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
    , "<model unit=\"millimeter\" xml:lang=\"en-US\" xmlns=\"http://schemas.microsoft.com/3dmanufacturing/core/2015/02\">\n"
    , "  <metadata name=\"Application\">coscad</metadata>\n"
    , "  <resources>\n"
    , renderBaseMaterials materials
    , concatMap renderObject objs
    , "  </resources>\n"
    , "  <build>\n"
    , concatMap renderItem objs
    , "  </build>\n"
    , "</model>\n"
    ]
  where
    renderBaseMaterials [] = ""
    renderBaseMaterials ms =
      "    <basematerials id=\"1\">\n"
        ++ concat [ "      <base name=\"" ++ xmlEscape n ++ "\" displaycolor=\"" ++ xmlEscape c ++ "\"/>\n" | (n, c) <- ms ]
        ++ "    </basematerials>\n"

    renderObject ro =
      let matAttrs = case roMaterialIdx ro of
            Nothing -> ""
            Just idx -> " pid=\"1\" pindex=\"" ++ show idx ++ "\""
          vs = indexedVertices (roMesh ro)
          fs = indexedFaces (roMesh ro)
       in concat
            [ "    <object id=\"" ++ show (roId ro) ++ "\" name=\"" ++ xmlEscape (roName ro) ++ "\" type=\"model\"" ++ matAttrs ++ ">\n"
            , "      <mesh>\n"
            , "        <vertices>\n"
            , concatMap renderVertex vs
            , "        </vertices>\n"
            , "        <triangles>\n"
            , concatMap renderTri fs
            , "        </triangles>\n"
            , "      </mesh>\n"
            , "    </object>\n"
            ]

    renderVertex (x, y, z) =
      "          <vertex x=\"" ++ fmtCoord x ++ "\" y=\"" ++ fmtCoord y ++ "\" z=\"" ++ fmtCoord z ++ "\"/>\n"

    renderTri (v1, v2, v3) =
      "          <triangle v1=\"" ++ show v1 ++ "\" v2=\"" ++ show v2 ++ "\" v3=\"" ++ show v3 ++ "\"/>\n"

    renderItem ro =
      let tfAttr = if isIdentityAff (roTransform ro)
            then ""
            else " transform=\"" ++ formatAffTransform (roTransform ro) ++ "\""
       in "    <item objectid=\"" ++ show (roId ro) ++ "\"" ++ tfAttr ++ "/>\n"

-- | Render @Metadata/model_settings.config@ for Bambu Studio, OrcaSlicer, and
-- PrusaSlicer (object names, 1-based extruder assignments, and filament tags).
renderModelSettingsXml :: [ResolvedObj] -> String
renderModelSettingsXml objs =
  concat
    [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
    , "<config>\n"
    , concatMap renderObjCfg objs
    , "</config>\n"
    ]
  where
    renderObjCfg ro =
      concat
        [ "  <object id=\"" ++ show (roId ro) ++ "\">\n"
        , "    <metadata key=\"name\" value=\"" ++ xmlEscape (roName ro) ++ "\"/>\n"
        , "    <metadata key=\"extruder\" value=\"" ++ show (roExtruder ro) ++ "\"/>\n"
        , maybe "" (\f -> "    <metadata key=\"filament\" value=\"" ++ xmlEscape f ++ "\"/>\n") (roFilament ro)
        , "  </object>\n"
        ]

-- | Format a CoScad column-vector affine transform @(M, t)@ as a 3MF Core 1.2.3
-- 12-number row-vector transform string @m00 m01 m02 m10 m11 m12 m20 m21 m22 m30 m31 m32@.
formatAffTransform :: Aff -> String
formatAffTransform (((a, b, c), (d, e, f), (g, h, i)), (tx, ty, tz)) =
  unwords (map fmtCoord [a, d, g, b, e, h, c, f, i, tx, ty, tz])

isIdentityAff :: Aff -> Bool
isIdentityAff (((a, b, c), (d, e, f), (g, h, i)), (tx, ty, tz)) =
  all (< 1e-12)
    [ abs (a - 1), abs b, abs c
    , abs d, abs (e - 1), abs f
    , abs g, abs h, abs (i - 1)
    , abs tx, abs ty, abs tz
    ]

fmtCoord :: Double -> String
fmtCoord x =
  let x' = if abs x < 1e-12 then 0 else x
      s = showFFloat (Just 6) x' ""
   in stripTrailingZeros s

stripTrailingZeros :: String -> String
stripTrailingZeros s = case break (== '.') s of
  (whole, '.' : frac) ->
    let trimmed = reverse (dropWhile (== '0') (reverse frac))
     in if null trimmed then whole else whole ++ "." ++ trimmed
  _ -> s

xmlEscape :: String -> String
xmlEscape = concatMap esc
  where
    esc '&' = "&amp;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc '"' = "&quot;"
    esc '\'' = "&apos;"
    esc c = [c]

contentTypesXml :: String
contentTypesXml =
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
    ++ "<Types xmlns=\"http://schemas.openxmlformats.org/package/2006/content-types\">\n"
    ++ "  <Default Extension=\"rels\" ContentType=\"application/vnd.openxmlformats-package.relationships+xml\"/>\n"
    ++ "  <Default Extension=\"model\" ContentType=\"application/vnd.ms-package.3dmanufacturing-3dmodel+xml\"/>\n"
    ++ "</Types>\n"

packageRelsXml :: String
packageRelsXml =
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
    ++ "<Relationships xmlns=\"http://schemas.openxmlformats.org/package/2006/relationships\">\n"
    ++ "  <Relationship Target=\"/3D/3dmodel.model\" Id=\"rel0\" Type=\"http://schemas.microsoft.com/3dmanufacturing/2013/01/3dmodel\"/>\n"
    ++ "</Relationships>\n"

utf8Bytes :: String -> BS.ByteString
utf8Bytes = TE.encodeUtf8 . T.pack

-- ============================================================
-- Self-contained PKZIP 2.0 stored archive writer & reader
-- ============================================================

-- | IEEE 802.3 CRC-32 (polynomial 0xEDB88320 reflected).
crc32 :: BS.ByteString -> Word32
crc32 = xor 0xFFFFFFFF . BS.foldl' step 0xFFFFFFFF
  where
    step crc b =
      let idx = fromIntegral ((crc `xor` fromIntegral b) .&. 0xFF) :: Word8
       in (crc `shiftR` 8) `xor` (crcTable ! idx)

crcTable :: UArray Word8 Word32
crcTable = listArray (0, 255) [go 8 (fromIntegral i) | i <- [0 :: Int .. 255]]
  where
    go :: Int -> Word32 -> Word32
    go 0 c = c
    go k c = go (k - 1) (if c .&. 1 /= 0 then (c `shiftR` 1) `xor` 0xEDB88320 else c `shiftR` 1)

-- | Pack @(path, bytes)@ entries into a deterministic PKZIP 2.0 stored archive.
packZip :: [(FilePath, BS.ByteString)] -> BS.ByteString
packZip entries =
  let (localBuilder, cdEntries, cdOffset) = foldl' addEntry (mempty, [], 0 :: Word32) entries
      cdBuilder = foldMap buildCentralDir (reverse cdEntries)
      cdBytes = BL.toStrict (BB.toLazyByteString cdBuilder)
      eocd = buildEocd (fromIntegral (length entries)) (fromIntegral (BS.length cdBytes)) cdOffset
   in BL.toStrict (BB.toLazyByteString (localBuilder <> BB.byteString cdBytes <> eocd))
  where
    -- Deterministic DOS timestamp: 1980-01-01 00:00:00
    dosTime :: Word16
    dosTime = 0x0000
    dosDate :: Word16
    dosDate = 0x0021
    utf8Flag :: Word16
    utf8Flag = 0x0800

    addEntry (accB, cds, offset) (name, payload) =
      let nameBs = utf8Bytes name
          nameLen = fromIntegral (BS.length nameBs) :: Word16
          size32 = fromIntegral (BS.length payload) :: Word32
          crc = crc32 payload
          localHdr =
            BB.word32LE 0x04034B50
              <> BB.word16LE 20
              <> BB.word16LE utf8Flag
              <> BB.word16LE 0
              <> BB.word16LE dosTime
              <> BB.word16LE dosDate
              <> BB.word32LE crc
              <> BB.word32LE size32
              <> BB.word32LE size32
              <> BB.word16LE nameLen
              <> BB.word16LE 0
              <> BB.byteString nameBs
              <> BB.byteString payload
          nextOffset = offset + 30 + fromIntegral nameLen + size32
       in (accB <> localHdr, (nameBs, crc, size32, offset) : cds, nextOffset)

    buildCentralDir (nameBs, crc, size32, localOff) =
      BB.word32LE 0x02014B50
        <> BB.word16LE 20
        <> BB.word16LE 20
        <> BB.word16LE utf8Flag
        <> BB.word16LE 0
        <> BB.word16LE dosTime
        <> BB.word16LE dosDate
        <> BB.word32LE crc
        <> BB.word32LE size32
        <> BB.word32LE size32
        <> BB.word16LE (fromIntegral (BS.length nameBs))
        <> BB.word16LE 0
        <> BB.word16LE 0
        <> BB.word16LE 0
        <> BB.word16LE 0
        <> BB.word32LE 0
        <> BB.word32LE localOff
        <> BB.byteString nameBs

    buildEocd count cdSize cdOff =
      BB.word32LE 0x06054B50
        <> BB.word16LE 0
        <> BB.word16LE 0
        <> BB.word16LE count
        <> BB.word16LE count
        <> BB.word32LE cdSize
        <> BB.word32LE cdOff
        <> BB.word16LE 0

-- | Read back a stored (method 0) ZIP archive, verifying signatures and CRC-32.
unpackStoredZip :: BS.ByteString -> Either String [(FilePath, BS.ByteString)]
unpackStoredZip bs = go 0 []
  where
    len = BS.length bs
    get16 off =
      fromIntegral (BS.index bs off)
        .|. (fromIntegral (BS.index bs (off + 1)) `shiftL` 8) :: Word16
    get32 off =
      fromIntegral (BS.index bs off)
        .|. (fromIntegral (BS.index bs (off + 1)) `shiftL` 8)
        .|. (fromIntegral (BS.index bs (off + 2)) `shiftL` 16)
        .|. (fromIntegral (BS.index bs (off + 3)) `shiftL` 24) :: Word32
    go off acc
      | off + 4 > len = Left "zip: truncated archive"
      | get32 off == 0x02014B50 || get32 off == 0x06054B50 = Right (reverse acc)
      | get32 off /= 0x04034B50 = Left ("zip: unexpected signature at offset " ++ show off)
      | off + 30 > len = Left "zip: truncated local file header"
      | otherwise =
          let method = get16 (off + 8)
              crc = get32 (off + 14)
              compSize = fromIntegral (get32 (off + 18)) :: Int
              uncompSize = fromIntegral (get32 (off + 22)) :: Int
              nameLen = fromIntegral (get16 (off + 26)) :: Int
              extraLen = fromIntegral (get16 (off + 28)) :: Int
              nameStart = off + 30
              dataStart = nameStart + nameLen + extraLen
              dataEnd = dataStart + compSize
           in if method /= 0
                then Left ("zip: unsupported compression method " ++ show method)
                else if compSize /= uncompSize || dataEnd > len
                  then Left "zip: truncated or mismatched entry size"
                  else
                    let nameBs = BS.take nameLen (BS.drop nameStart bs)
                        payload = BS.take compSize (BS.drop dataStart bs)
                     in case TE.decodeUtf8' nameBs of
                          Left _ -> Left "zip: invalid UTF-8 entry name"
                          Right nameT ->
                            if crc32 payload /= crc
                              then Left ("zip: CRC-32 mismatch for " ++ T.unpack nameT)
                              else go dataEnd ((T.unpack nameT, payload) : acc)
