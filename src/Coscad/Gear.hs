-- | Gear mesh analysis on the real meshes: sweep a driver part through its
-- motion with the driven part linked by a ratio, and at each step report
-- interference, the surface gap, the free play each way (backlash) and how
-- many tooth pairs touch under a small push (the sampled contact ratio).
-- Optionally a Lewis bending check of the teeth from a driving torque.
--
-- Parts are placed exactly as their .coscad files place them, in a common
-- frame. A motion is a rotation in degrees about an axis through a point, or
-- a translation in mm along a direction. The driven part moves `ratio`
-- driven units per driver degree.
module Coscad.Gear
  ( Motion (..), GearSpec (..), processGears, lewisFormFactor, lewisFormFactorAt, freePlaySearch, moveMesh
  ) where

import Coscad.Backend (nativeIndexedCSGMesh)
import Coscad.IO (readFileUtf8)
import Coscad.Json
import Coscad.Linalg (V3, mApply, rodMat, scale3, vadd, vlen, vnormed, vsub)
import Coscad.Manifold (MeshOp (MeshIntersection), indexedOperation)
import Coscad.Mesh (meshVolume)
import Coscad.Mesh.Distance (meshDistance)
import Coscad.Mesh.Indexed
import Coscad.Parser (parseProgramFull)
import Coscad.Report
import Coscad.Stress.Material (Material (..), materialNamed)
import Coscad.Validate (finite)
import Control.Monad (forM, unless, when)
import Data.Maybe (fromMaybe, isJust)
import System.FilePath (isAbsolute, takeDirectory, (</>))

data Motion = Rotate V3 V3   -- ^ axis, a point on the axis
            | Translate V3   -- ^ direction (normalised)
  deriving (Eq, Show)

data GearSpec = GearSpec
  { gsDriver :: (FilePath, Motion)
  , gsDriven :: (FilePath, Motion)
  , gsRatio :: Double
  , gsStart :: Double
  , gsSweep :: Double
  , gsSteps :: Int
  , gsTeeth :: Maybe Int
  , gsDrivenTeeth :: Maybe Int       -- ^ 0 for a rack
  , gsModule :: Maybe Double
  , gsFace :: Maybe Double
  , gsPressure :: Double
  , gsTorque :: Maybe Double
  , gsMaterial :: String
  , gsMaxBacklash :: Maybe Double    -- ^ driver degrees
  , gsBacklash :: Bool
  , gsPush :: Maybe Double          -- ^ driven units past first contact when counting pairs
  , gsOverlapEps :: Double          -- ^ mm^3 of intersection taken as touching
  }

-- Intersections below this are tessellation noise (mm^3), unless the spec
-- gives overlap_eps_mm3. It is absolute: a real interference smaller than
-- this is not seen, and very large, coarsely tessellated parts may need more.
defaultOverlapEps :: Double
defaultOverlapEps = 1.0e-4

moveMesh :: Motion -> Double -> IndexedMesh -> Either String IndexedMesh
moveMesh _ 0 m = Right m
moveMesh (Translate d) s m = mapIndexed (vadd (scale3 s d)) m
moveMesh (Rotate axis origin) a m = let r = rodMat a axis in mapIndexed (\p -> vadd origin (mApply r (vsub p origin))) m

unitName :: Motion -> String
unitName (Rotate _ _) = "deg"
unitName (Translate _) = "mm"

-- | Lewis form factor Y for 20 degree full-depth involute teeth, by tooth
-- count (Shigley, table 14-2, 12 teeth to 400); 0 means a rack.
lewisFormFactor :: Int -> Double
lewisFormFactor = lewisFrom lewis20

-- | Lewis form factor Y (the module form, sigma = Ft / (b m Y)) for
-- full-depth involute teeth at a pressure angle in degrees: 20 (Shigley,
-- table 14-2) or 14.5 (the classic Lewis table, y x pi: 12 teeth 0.210 to a
-- rack 0.390). Other angles are refused rather than read off the 20 degree
-- table. Below 12 teeth the 12 tooth figure is used; 0 means a rack.
-- Intent: pressure_deg used to be parsed and then ignored, so a 14.5 deg
-- gear was stressed with 20 deg Y, which overstates its strength by about
-- 15 %. A 25 deg table is not offered: the published ones disagree, and
-- none could be checked against Shigley. Refusing is better than guessing.
lewisFormFactorAt :: Double -> Int -> Either String Double
lewisFormFactorAt pressure n
  | abs (pressure - 20) < 1.0e-9 = Right (lewisFrom lewis20 n)
  | abs (pressure - 14.5) < 1.0e-9 = Right (lewisFrom lewis145 n)
  | otherwise = Left ("pressure_deg " ++ show pressure ++ " has no Lewis form factor table here: give 20 (Shigley table 14-2) or 14.5 (classic full-depth table)")

-- (teeth, Y) rows, the last row the largest count, and the rack.
data LewisTable = LewisTable [(Int, Double)] Double

lewis20, lewis145 :: LewisTable
lewis20 = LewisTable
  [(12,0.245),(13,0.261),(14,0.277),(15,0.290),(16,0.296),(17,0.303),(18,0.309),(19,0.314),(20,0.322)
  ,(21,0.328),(22,0.331),(24,0.337),(26,0.346),(28,0.353),(30,0.359),(34,0.371),(38,0.384),(43,0.397)
  ,(50,0.409),(60,0.422),(75,0.435),(100,0.447),(150,0.460),(300,0.472),(400,0.480)] 0.485
lewis145 = LewisTable
  [(12,0.210),(13,0.223),(14,0.236),(15,0.245),(16,0.255),(17,0.264),(18,0.270),(19,0.277),(20,0.283)
  ,(21,0.289),(22,0.292),(24,0.302),(26,0.308),(28,0.314),(30,0.318),(34,0.326),(38,0.333),(43,0.339)
  ,(50,0.346),(60,0.355),(75,0.361),(100,0.368),(150,0.375),(200,0.378),(300,0.380)] 0.390

-- Linear between rows; past the last row, linear on to the rack at twice
-- that count and the rack beyond.
lewisFrom :: LewisTable -> Int -> Double
lewisFrom (LewisTable rows rack) n
  | n <= 0 = rack
  | otherwise = interp (rows ++ [(2 * lastN, rack)])
  where
    lastN = maximum (map fst rows)
    x = fromIntegral (max n (minimum (map fst rows))) :: Double
    interp ((a,ya):(b,yb):rest)
      | x <= fromIntegral b = ya + (yb-ya) * (x - fromIntegral a) / fromIntegral (b - a :: Int)
      | otherwise = interp ((b,yb):rest)
    interp _ = rack

-- | The smallest displacement s in (0, span] at which 'hit' turns true,
-- probing s = span/256 and doubling, but never stepping more than span/16
-- at once, then bisecting between the last miss and the first hit. The cap
-- keeps the search from stepping over a whole tooth in a loose mesh.
-- Intent: plain doubling probed 1/2 of a tooth and then a whole tooth, and
-- a whole tooth is the start position again (the mesh is periodic). So a
-- mesh whose first contact lay past half a tooth was never probed inside its
-- contact band and was reported as "loses contact". Capping the step at
-- 1/16 of a tooth, well under any tooth's thickness, costs at most about 20
-- probes (each one a kernel intersection) and cannot step over a tooth.
-- Bisecting from the last miss instead of from 0 keeps 20 halvings enough.
freePlaySearch :: Monad m => Double -> (Double -> m Bool) -> m (Maybe Double)
freePlaySearch span' hit = grow 0 (span' / 256)
  where
    cap = span' / 16
    grow prev s
      | s > span' * (1 + 1.0e-9) = pure Nothing
      | otherwise = do
          h <- hit s
          if h then Just <$> bisect prev s (20 :: Int) else grow s (s + min s cap)
    bisect lo hi 0 = pure ((lo + hi) / 2)
    bisect lo hi k = do
      let mid = (lo + hi) / 2
      h <- hit mid
      if h then bisect lo mid (k - 1) else bisect mid hi (k - 1)

processGears :: FilePath -> IO (Either Failure JValue)
processGears input = runCommand $ do
  text <- readFileUtf8 input
  spec <- either (abort . inputFailure . ("gears: " ++)) pure (decode text >>= gearSpec)
  let (driverFile, driverMotion) = gsDriver spec
      (drivenFile, drivenMotion) = gsDriven spec
      ratio = gsRatio spec
      steps = gsSteps spec
      angles = [gsStart spec + gsSweep spec * fromIntegral i / fromIntegral steps | i <- [0 .. steps - 1]]
      -- driven motion over one driver tooth: the search range for free play
      perTooth = abs ratio * maybe (gsSweep spec) (\z -> 360 / fromIntegral z) (gsTeeth spec)
      push = fromMaybe (0.001 * perTooth) (gsPush spec)
      pitchR = (\m z -> m * fromIntegral z / 2) <$> gsModule spec <*> gsTeeth spec
      toMm deg = (\r -> deg * pi / 180 * r) <$> pitchR
  driver0 <- loadMesh driverFile
  driven0 <- loadMesh drivenFile
  material <- either (abort . inputFailure . ("gears: " ++)) pure (materialNamed (gsMaterial spec))
  let placed theta s = do
        a <- either (abort . inputFailure . ("gears: " ++)) pure (moveMesh driverMotion theta driver0)
        b <- either (abort . inputFailure . ("gears: " ++)) pure (moveMesh drivenMotion (ratio * theta + s) driven0)
        pure (a, b)
      intersect a b = indexedOperation MeshIntersection a b >>= either (abort . Failure 1 . (:[]) . ("gears: kernel: " ++)) pure
      overlapAt theta s = do
        (a, b) <- placed theta s
        m <- intersect a b
        pure (meshVolume (indexedTriangles m), m)
      overlapEps = gsOverlapEps spec
      touching theta s = (> overlapEps) . fst <$> overlapAt theta s
      -- smallest extra driven displacement (sign dir) that makes contact
      freePlay theta dir = freePlaySearch perTooth (\s -> touching theta (dir * s))
      pairsAt theta s = do
        (_, m) <- overlapAt theta s
        pure (length [c | c <- indexedComponents m, meshVolume (indexedTriangles c) > overlapEps])
  rows <- forM angles $ \theta -> do
    (vol, _) <- overlapAt theta 0
    (a, b) <- placed theta 0
    let gap = if vol > overlapEps then Nothing else meshDistance (indexedTriangles a) (indexedTriangles b)
    play <- if vol > overlapEps || not (gsBacklash spec) then pure Nothing else do
      fwd <- freePlay theta 1
      back <- freePlay theta (-1)
      -- pairs touching just past first contact; no contact within a tooth is 0 pairs
      pf <- maybe (pure (Just 0)) (\f -> Just <$> pairsAt theta (f + push)) fwd
      pb <- maybe (pure (Just 0)) (\f -> Just <$> pairsAt theta (negate (f + push))) back
      pure (Just (fwd, back, pf, pb))
    pure (theta, vol, gap, play)
  let interfering = [t | (t, v, _, _) <- rows, v > overlapEps]
      plays = [(f, bk) | (_, _, _, Just (Just f, Just bk, _, _)) <- rows]
      totals = [(f + bk) / abs ratio | (f, bk) <- plays]          -- driver degrees
      lost = [t | (t, _, _, Just (f, bk, _, _)) <- rows, not (isJust f && isJust bk)]
      pairs sel = [n | (_, _, _, Just q) <- rows, Just n <- [sel q]]
      fwdPairs = pairs (\(_, _, p, _) -> p)
      backPairs = pairs (\(_, _, _, p) -> p)
      mean xs = if null xs then Nothing else Just (fromIntegral (sum xs) / fromIntegral (length xs) :: Double)
      num = JNumber; mnum = maybe JNull JNumber
      stat xs = if null xs then JNull else JObject [("min",num (minimum xs)),("max",num (maximum xs))]
      lewis = do
        torque <- gsTorque spec
        m <- gsModule spec
        z <- gsTeeth spec
        face <- gsFace spec
        let r = m * fromIntegral z / 2
            ft = torque / r
            -- the pressure angle was checked when the spec was read
            yOf n = either (const (0 / 0)) id (lewisFormFactorAt (gsPressure spec) n)
            stress n = ft / (face * m * yOf n)
            row label n = JObject [("part",JString label),("teeth",if n == 0 then JString "rack" else num (fromIntegral n))
                                  ,("lewis_y",num (yOf n)),("root_stress_mpa",num (stress n))
                                  ,("safety_factor",num (matStrengthMPa material / stress n))]
        pure (JObject [("torque_n_mm",num torque),("tangential_force_n",num ft),("face_mm",num face),("pressure_deg",num (gsPressure spec))
                      ,("material",JString (matName material)),("strength_mpa",num (matStrengthMPa material))
                      ,("teeth",JArray (row "driver" z : maybe [] (\n -> [row "driven" n]) (gsDrivenTeeth spec)))])
      tooLoose = case (gsMaxBacklash spec, totals) of
        (Just limit, _:_) -> maximum totals > limit
        _ -> False
      verdict | not (null interfering) = "interference"
              | not (null lost) = "loses contact"
              | tooLoose = "backlash over limit"
              | otherwise = "ok"
      f2 x = show (fromIntegral (round (x * 100) :: Integer) / 100 :: Double)
      -- Intent: "backlash": false is how the crank clearance sweeps (a crank
      -- turning past screw heads, ratio 1e-9) ask for interference only, so
      -- it must keep giving "ok" there. Lost contact is not judged then, and
      -- contact_checked plus a notice say so, rather than an "ok" that reads as
      -- if the mesh had been checked.
      notices =
        [ "backlash is false: free play and tooth contact were not checked; the verdict covers interference only"
        | not (gsBacklash spec) ]
        ++ [ "no max_backlash_deg given: backlash up to " ++ f2 (maximum totals) ++ " driver deg"
             ++ maybe "" (\mm -> " (" ++ f2 mm ++ " mm at the pitch line)") (toMm (maximum totals))
             ++ " was not judged against a limit"
           | gsBacklash spec, null interfering, null lost, not (null totals), not (isJust (gsMaxBacklash spec)) ]
      report = JObject
        [ ("schema",JString "coscad.gear-mesh-report/1")
        , ("source",JString input)
        , ("verdict",JString verdict)
        , ("notices",JArray (map JString notices))
        , ("contact_checked",JBool (gsBacklash spec))
        , ("overlap_threshold_mm3",num overlapEps)
        , ("driver",JObject [("part",JString driverFile),("motion",JString (unitName driverMotion))])
        , ("driven",JObject [("part",JString drivenFile),("motion",JString (unitName drivenMotion))])
        , ("ratio",JObject [("value",num ratio),("unit",JString (unitName drivenMotion ++ " per driver deg"))])
        , ("sweep_deg",JObject [("start",num (gsStart spec)),("span",num (gsSweep spec)),("steps",num (fromIntegral steps))])
        , ("interference_at_deg",JArray (map num interfering))
        , ("max_overlap_mm3",num (maximum (0 : [v | (_, v, _, _) <- rows])))
        , ("gap_mm",stat [g | (_, _, Just g, _) <- rows])
        , ("backlash",JObject
            [ ("driver_deg",stat totals)
            , ("driver_pitch_mm",stat (concatMap (maybe [] pure . toMm) totals))
            , ("driven",stat [(f + bk) | (f, bk) <- plays])
            , ("driven_unit",JString (unitName drivenMotion))
            , ("no_contact_within_one_tooth_at_deg",JArray (map num lost)) ])
        , ("contact_pairs",JObject
            [ ("push",JObject [("driven",num push),("unit",JString (unitName drivenMotion))])
            , ("forward",JObject [("min",maybe JNull (num . fromIntegral) (safeMin fwdPairs)),("mean",mnum (mean fwdPairs))])
            , ("backward",JObject [("min",maybe JNull (num . fromIntegral) (safeMin backPairs)),("mean",mnum (mean backPairs))]) ])
        , ("lewis",fromMaybe JNull lewis)
        , ("steps",JArray [JObject (("driver_deg",num t) : ("overlap_mm3",num v) : ("gap_mm",mnum g) : playFields p) | (t, v, g, p) <- rows])
        , ("assumptions",JArray (map JString
            [ "Rigid parts exactly as modelled: printed size error, tooth deflection and shaft play are not included."
            , "Backlash is the free play of the driven part each way before the meshes intersect, with the driver held."
            , "Free play is searched from 1/256 of one tooth's driven motion, doubling but never stepping more than 1/16 of it, so a loose mesh is not stepped over a tooth; no contact within one tooth each way is lost contact."
            , "Contact pairs count separate intersections after pushing past first contact (contact_push, default 0.1% of one tooth's driven motion). Wherever contact is found that is at least 1 by construction, and a step with no contact counts 0, so min below 1 means contact is lost; the mean approximates the contact ratio but depends on the push and on how finely the tooth flanks are tessellated."
            , "Overlap under overlap_threshold_mm3 (overlap_eps_mm3, default 1e-4 mm^3) is taken as tessellation noise, not contact; the threshold is absolute, not scaled to the parts."
            , "Lewis stress is the classic root bending estimate for full-depth teeth at pressure_deg (20: Shigley table 14-2; 14.5: the classic Lewis table) with the whole load on one tooth tip; no dynamic or stress-concentration factors." ]))
        ]
  pure report
  where
    base = takeDirectory input
    loadMesh p = do
      let path = if isAbsolute p then p else base </> p
      source <- readFileUtf8 path
      (_, shape, _, _) <- either (abort . inputFailure) pure (parseProgramFull path source)
      either (abort . inputFailure . (("gears: " ++ path ++ ": ") ++)) pure =<< nativeIndexedCSGMesh shape
    safeMin xs = if null xs then Nothing else Just (minimum xs)
    playFields Nothing = []
    playFields (Just (f, bk, pf, pb)) =
      [ ("free_play_forward",maybe JNull JNumber f), ("free_play_backward",maybe JNull JNumber bk)
      , ("pairs_forward",maybe JNull (JNumber . fromIntegral) pf), ("pairs_backward",maybe JNull (JNumber . fromIntegral) pb) ]

gearSpec :: JValue -> Either String GearSpec
gearSpec root = do
  schema <- req "schema" asString
  unless (schema == "coscad.gear-mesh/1") (Left "expected schema coscad.gear-mesh/1")
  let known = ["schema","driver","driven","ratio","start_deg","sweep_deg","steps","teeth","driven_teeth","module_mm"
              ,"face_mm","pressure_deg","torque_n_mm","material","max_backlash_deg","backlash","contact_push","overlap_eps_mm3"]
  case root of
    JObject kvs -> case [k | (k, _) <- kvs, k `notElem` known] of
      [] -> pure ()
      ks -> Left ("unknown key(s): " ++ unwords ks)
    _ -> Left "spec must be an object"
  driver <- part "driver"
  driven <- part "driven"
  teeth <- optInt "teeth"
  drivenTeeth <- optInt "driven_teeth"
  modul <- optPos "module_mm"
  ratio <- case lookupKey "ratio" root >>= asNumber of
    Just r | finite r && r /= 0 -> Right r
    Just _ -> Left "ratio must be finite and nonzero"
    Nothing -> case (snd driven, teeth, drivenTeeth, modul) of
      (Translate _, Just z, _, Just m) -> Right (pi * m * fromIntegral z / 360)
      (Rotate _ _, Just z, Just z2, _) | z2 > 0 -> Right (negate (fromIntegral z / fromIntegral z2))
      _ -> Left "give ratio, or teeth and module_mm for a rack, or teeth and driven_teeth for a gear pair"
  start <- fromMaybe 0 <$> optNum "start_deg"
  sweep <- case lookupKey "sweep_deg" root >>= asNumber of
    Just s | finite s && s > 0 -> Right s
    Just _ -> Left "sweep_deg must be positive"
    Nothing -> maybe (Left "give sweep_deg or teeth") (\z -> Right (360 / fromIntegral z)) teeth
  steps <- fromMaybe 24 <$> optInt "steps"
  unless (steps >= 1 && steps <= 720) (Left "steps must be 1..720")
  face <- optPos "face_mm"
  pressure <- fromMaybe 20 <$> optNum "pressure_deg"
  _ <- lewisFormFactorAt pressure 0
  torque <- optPos "torque_n_mm"
  material <- maybe (Right "pla") Right =<< opt "material" asString
  maxB <- optPos "max_backlash_deg"
  backlash <- maybe (Right True) Right =<< opt "backlash" asBool
  push <- optPos "contact_push"
  eps <- fromMaybe defaultOverlapEps <$> optPos "overlap_eps_mm3"
  when (isJust torque && not (isJust modul && isJust teeth && isJust face))
    (Left "torque_n_mm needs module_mm, teeth and face_mm for the Lewis check")
  pure (GearSpec driver driven ratio start sweep steps teeth drivenTeeth modul face pressure torque material maxB backlash push eps)
  where
    req k f = maybe (Left ("missing or invalid " ++ k)) Right (lookupKey k root >>= f)
    opt k f = case lookupKey k root of
      Nothing -> Right Nothing
      Just JNull -> Right Nothing
      Just v -> maybe (Left ("invalid " ++ k)) (Right . Just) (f v)
    optNum k = opt k (\v -> asNumber v >>= \x -> if finite x then Just x else Nothing)
    optPos k = opt k (\v -> asNumber v >>= \x -> if finite x && x > 0 then Just x else Nothing)
    optInt k = opt k (\v -> asNumber v >>= \x -> if x == fromIntegral (round x :: Int) && x >= 0 then Just (round x) else Nothing)
    asBool (JBool b) = Just b
    asBool _ = Nothing
    vec v = case asArray v >>= mapM asNumber of
      Just [x, y, z] | all finite [x, y, z] -> Right (x, y, z)
      _ -> Left "vectors must be [x, y, z]"
    part k = do
      o <- maybe (Left ("missing " ++ k)) Right (lookupKey k root)
      file <- maybe (Left (k ++ " needs part")) Right (lookupKey "part" o >>= asString)
      motion <- case (lookupKey "rotate" o, lookupKey "translate" o) of
        (Just r, Nothing) -> do
          axis <- maybe (Left (k ++ ".rotate needs axis")) vec (lookupKey "axis" r)
          origin <- maybe (Right (0, 0, 0)) vec (lookupKey "origin" r)
          unless (vlen axis > 0) (Left (k ++ ".rotate axis must be nonzero"))
          Right (Rotate (vnormed axis) origin)
        (Nothing, Just t) -> do
          d <- vec t
          unless (vlen d > 0) (Left (k ++ ".translate must be nonzero"))
          Right (Translate (vnormed d))
        _ -> Left (k ++ " needs exactly one of rotate or translate")
      pure (file, motion)
