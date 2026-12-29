-- | Motion samples are evaluated on the same mesh throughout a sweep.
-- Interference on an intentional pair is measured against its first pose.
module Coscad.Mechanism.Command (processMotion) where

import Control.Monad (forM, unless, when)
import Coscad.Assemble
import Coscad.Assembly.Instances (protectInputs)
import Coscad.Backend (nativeIndexedCSGMesh)
import Coscad.Constraint (Constraint(..),Tolerance(..))
import Coscad.Geometry (V3,resolve)
import Coscad.Shape (Shape(Hidden))
import Coscad.IO (readFileUtf8, writeFileUtf8)
import Coscad.Instance (affApply)
import Coscad.Json
import Coscad.Manifold (MeshOp(MeshIntersection),indexedOperation)
import Coscad.Mechanism
import qualified Coscad.Mechanism.Friction as F
import Coscad.Mechanism.View (motionPage)
import Coscad.Mesh (meshVolume)
import Coscad.Mesh.Distance (meshDistance)
import Coscad.Mesh.Indexed
import Coscad.Report
import Coscad.Validate (readFinite,finite)
import Coscad.Parser (parseProgramThermal)
import Data.List (tails,sort,nub)
import qualified Data.Map.Strict as M
import System.Directory (createDirectoryIfMissing,doesFileExist)
import System.FilePath (dropExtension,replaceExtension,takeDirectory,takeExtension,(</>))

type Pair = (String,String)
data Gap = Gap Pair Double Double Bool Bool

measure :: [Pair] -> M.Map Pair Double -> Sample -> [(String,IndexedMesh)] -> IO [Gap]
measure allowed baseline sample meshes = do
  placed <- forM meshes $ \(name,mesh) -> do
    m <- checked (mapIndexed (affApply (positions sample M.! name)) mesh)
    pure (name,m)
  forM [(a,b) | (a:rest) <- tails placed,b <- rest] $ \((a,ma),(b,mb)) -> do
    intersection <- indexedOperation MeshIntersection ma mb >>= checked
    let volume = meshVolume (indexedTriangles intersection)
        expected = (a,b) `elem` allowed || (b,a) `elem` allowed
        start = if expected then M.findWithDefault volume (a,b) baseline else 0
    gap <- if volume > 0.01 then pure 0 else
      maybe (abort (inputFailure ("motion: unresolved gap " ++ a ++ " / " ++ b))) pure
        (meshDistance (indexedTriangles ma) (indexedTriangles mb))
    pure (Gap (a,b) gap volume expected (volume > start + 0.01))
  where checked = either (abort . inputFailure) pure

vec :: V3 -> JValue
vec (x,y,z) = JArray (map JNumber [x,y,z])

named :: (a -> JValue) -> M.Map String a -> JValue
named f = JObject . map (fmap f) . M.toList

frame :: Sample -> [Gap] -> JValue
frame s gaps = JObject
  [ ("drive",JNumber (drivePosition s)),("joints",named JNumber (coordinates s))
  , ("ratios",named JNumber (ratios s)),("effort",JNumber (effort s))
  , ("poses",named (\((a,b,c),t) -> JArray (map vec [a,b,c,t])) (positions s))
  , ("linear_rates",named vec (linearRates s)),("angular_rates",named vec (angularRates s))
  , ("limits_exceeded",JArray (map JString (exceeded s)))
  , ("pairs",JArray [JObject [("parts",JArray [JString a,JString b]),("gap_mm",JNumber gap)
                       ,("overlap_mm3",JNumber volume),("baseline_contact",JBool intentional)
                       ,("collision",JBool hit)] | Gap (a,b) gap volume intentional hit <- gaps]) ]

-- A dimensional requirement is independent of closest mesh points.
-- Values are nominal gap (positive interference for retention/compression),
-- total symmetric pair uncertainty, and the two required limits, in mm.
data Fit = Fit String String String String Double Double Double Double

-- | What the meshes say about a fit's two parts: the smallest distance between them
-- and the largest overlap, over the poses that were looked at.
type Measured = (Double,Double)

-- A declared fit is a statement about numbers. The meshes cannot confirm it, because
-- nothing says which faces the fit is between, but they can contradict it:
--   * a sliding fit's parts overlap;
--   * a sliding fit's parts are never as close as the declared clearance, so that
--     clearance is not between these parts (the closest approach of two parts is
--     at most the clearance at any one feature);
--   * a retention or compression fit's parts do not touch.
-- A clearance declared larger than the real one is not caught: some other feature
-- may be the closer one.
contradiction :: Fit -> Measured -> Maybe String
contradiction (Fit a b intent basis nominal _ _ _) (gap,overlap)
  | intent == "sliding" && overlap > overlapNoise =
      Just (a ++ " and " ++ b ++ " overlap by " ++ show overlap ++ " mm3")
  | intent == "sliding" && gap > radial + 1e-6 =
      Just (a ++ " and " ++ b ++ " are never closer than " ++ show gap ++ " mm, but the fit declares "
            ++ show radial ++ " mm" ++ (if basis == "diametral" then " a side" else ""))
  | intent /= "sliding" && overlap <= overlapNoise && gap > 1e-6 =
      Just (a ++ " and " ++ b ++ " do not touch: the nearest they come is " ++ show gap ++ " mm")
  | otherwise = Nothing
  where radial = if basis == "diametral" then nominal / 2 else nominal

-- The overlap volume below which `measure` treats two meshes as not intersecting.
overlapNoise :: Double
overlapNoise = 0.01

checkFit :: Maybe Measured -> Fit -> (Bool,JValue)
checkFit measured fit@(Fit a b intent basis nominal err lo hi) =
  let low = nominal - err
      high = nominal + err
      inside = low >= lo - 1e-12 && high <= hi + 1e-12
      against = measured >>= contradiction fit
      status | against /= Nothing = "CONTRADICTED"
             | inside = "PASS"
             | high < lo || low > hi = "FAIL"
             | otherwise = "INDETERMINATE"
      band x y = JArray [JNumber x,JNumber y]
  in (inside && against == Nothing,JObject ([("parts",JArray [JString a,JString b]),("intent",JString intent)
      ,("basis",JString basis),("band_mm",band low high),("required_mm",band lo hi)
      ,("status",JString status)]
      ++ concat [[("measured_gap_mm",JNumber gap),("measured_overlap_mm3",JNumber overlap)] | Just (gap,overlap) <- [measured]]
      ++ [("contradiction",JString why) | Just why <- [against]]))

-- The two parts of a fit as the static assembly places them.
staticMeasure :: AsmResult -> Fit -> IO Measured
staticMeasure ar (Fit a b _ _ _ _ _ _) = do
  let placed name = do
        let table0 = M.fromList [(n,if n == name then s else Hidden s) | (n,s) <- arParts ar]
        table <- either bad pure (resolveAssembly ar table0)
        shape <- maybe (bad ("fit: " ++ name ++ " is not placed by the assembly")) pure (M.lookup "asm" table)
        nativeIndexedCSGMesh shape >>= either bad pure
  ma <- placed a
  mb <- placed b
  intersection <- indexedOperation MeshIntersection ma mb >>= either bad pure
  let overlap = meshVolume (indexedTriangles intersection)
  gap <- if overlap > overlapNoise then pure 0 else
    maybe (bad ("fit: unresolved gap " ++ a ++ " / " ++ b)) pure
      (meshDistance (indexedTriangles ma) (indexedTriangles mb))
  pure (gap,overlap)

-- Resolve each referenced source once per study. A shape or function
-- cannot be interpolated as syntax, only numeric bindings are admitted.
type Dimensions = M.Map String Double

dimensions :: AsmResult -> IO Dimensions
dimensions ar = do
  let refs = [(n,p) | (n,p,_) <- arReferences ar,takeExtension p == ".coscad"]
  tables <- forM (nub (map snd refs)) $ \path -> do
    text <- readFileUtf8 path
    (_,_,_,_,defs) <- either bad pure (parseProgramThermal path text)
    pure (path,[(key,x) | (key,Left x) <- defs])
  pure (M.fromList [(n ++ "." ++ key,x) | (n,p) <- refs, Just ds <- [lookup p tables],(key,x) <- ds])

expand :: Dimensions -> String -> String
expand dims token = case break (=='=') token of
  (k,'=':x) -> k ++ "=" ++ replace x
  _ -> replace token
  where replace x = maybe x show (M.lookup x dims)

readFit :: AsmResult -> [String] -> IO Fit
readFit ar ["fit",a,b,intent,basis,value,e,l,h] = do
  let parts = map fst (arParts ar)
      number x = maybe (bad ("invalid dimension " ++ x)) pure (readFinite x)
  unless (a /= b && elem a parts && elem b parts) (bad "fit needs two distinct model parts")
  unless (elem intent ["sliding","retention","compression"] && elem basis ["radial","diametral","linear"])
    (bad "expected sliding/retention/compression and radial/diametral/linear")
  v <- number value
  err <- number e
  lo <- number l
  hi <- number h
  unless (err >= 0 && lo >= 0 && lo <= hi && all finite [v-err,v+err]) (bad "invalid fit band")
  pure (Fit a b intent basis v err lo hi)
readFit _ _ = bad "expected fit PART PART INTENT BASIS NOMINAL PAIR_ERROR MIN MAX"

bad :: String -> IO a
bad = abort . inputFailure

sourceText :: FilePath -> IO String
sourceText path = do
  exists <- doesFileExist path
  unless exists (bad ("motion: missing " ++ path))
  readFileUtf8 path

directives :: String -> [[String]]
directives = filter (not . null) . map (takeWhile ((/= "//") . take 2) . words) . lines

-- The friction, binding and play lines of a study, with the table they are read against.
type Frictions = ([F.Entry],[F.Request])

-- Measured entries from the study's `friction-table` files come before the built-in
-- estimates. Returns the files read, so a report cannot be written over one.
loadFrictions :: FilePath -> [[String]] -> IO (Frictions,[FilePath])
loadFrictions input rows = do
  requests <- mapM (either bad pure . F.readRequest) rows
  let files = [takeDirectory input </> f | F.Table f <- requests]
  measured <- forM files $ \path -> do
    text <- sourceText path
    either (\why -> bad (path ++ ": " ++ why)) pure (F.readTable text)
  pure ((concat measured ++ F.estimates,[r | r <- requests, not (isTable r)]),files)
  where isTable r = case r of { F.Table _ -> True; _ -> False }

fitBands :: [Fit] -> [F.FitBand]
fitBands fits = [F.FitBand a b intent basis (nominal-err,nominal+err) | Fit a b intent basis nominal err _ _ <- fits]

loadStudy :: Emit -> FilePath -> IO (AsmResult,Maybe Mechanism,[Fit],[FilePath],Frictions)
loadStudy emit input = do
  text <- sourceText input
  let load path = do
        body <- sourceText path
        ar <- loadAssemblyText emit path body >>= either (abort . asmFailure) pure
        pure (ar,body)
      static path = do
        (ar,body) <- load path
        moving <- either bad pure (hasMotion path body)
        when moving (bad "sidecar requires a static assembly")
        pure ar
      parseAt path rows = either bad pure (parseMotionLines path (unlines (map unwords rows)))
      isFit row = take 1 row == ["fit"]
      studyLine (Drive {}) = True
      studyLine (Resist {}) = True
      studyLine _ = False
  if takeExtension input /= ".analysis" then do
    ar <- loadAssemblyText emit input text >>= either (abort . asmFailure) pure
    m <- either bad pure (mechanismFrom ar text)
    pure (ar,Just m,[],[],(F.estimates,[]))
  else case directives text of
    ["model",f]:rows | takeExtension f == ".assemble", not (null rows) -> do
      ar <- static (takeDirectory input </> f)
      dims <- dimensions ar
      let resolved = map (map (expand dims)) rows
      fits <- mapM (readFit ar) (filter (not . F.isRequest) resolved)
      (frictions,tables) <- loadFrictions input (filter F.isRequest resolved)
      pure (ar,Nothing,fits,input:tables,frictions)
    [header,f]:rows | elem header ["mechanism","model"], takeExtension f == ".kinematics" -> do
      let path = takeDirectory input </> f
      kin <- sourceText path
      case directives kin of
        ["model",file]:decls | takeExtension file == ".assemble" -> do
          ar <- static (takeDirectory path </> file)
          dims <- dimensions ar
          let resolveRow = map (expand dims)
          links <- parseAt path (map resolveRow decls)
          study <- parseAt input (map resolveRow (filter (\r -> not (isFit r || F.isRequest r)) rows))
          unless (all studyLine study && not (any studyLine links))
            (bad "put drive and resist in .analysis and joints in .kinematics")
          fits <- mapM (readFit ar . resolveRow) (filter isFit rows)
          m <- either bad pure (prepareStudy (arTolerance ar) (arParts ar) (arConstraints ar) (links ++ study))
          (frictions,tables) <- loadFrictions input (map resolveRow (filter F.isRequest rows))
          pure (ar,Just m,fits,[input,path] ++ tables,frictions)
        _ -> bad "expected model FILE.assemble in .kinematics"
    _ -> bad "expected mechanism FILE.kinematics or model FILE.assemble followed by fits"

processMotion :: Emit -> Bool -> FilePath -> Maybe FilePath -> IO (Either Failure ())
processMotion emit view input out = runCommand $ do
  (ar,model,requirements,extra,(table,requests)) <- loadStudy emit input
  let sources a = arSource a : [p | (_,p,_) <- arReferences a] ++ concatMap (sources . snd) (arChildren a)
      inputs = extra ++ sources ar
      refuse (fits,unmet) = do
        unless (all fst fits) $ abort (designFailure (case [why | (_,JObject o) <- fits, Just (JString why) <- [lookup "contradiction" o]] of
          why:_ -> "fit contradicted by the model: " ++ why
          [] -> "fit outside requirements or indeterminate"))
        maybe (pure ()) (abort . designFailure) unmet
  case model of
    Nothing -> do
      when view (bad "--view needs a motion study")
      measured <- mapM (staticMeasure ar) requirements
      (ok,friction,unmet) <- either bad pure (F.assess table Nothing (fitBands requirements) requests)
      let fits = zipWith (checkFit . Just) measured requirements
          target = maybe (dropExtension input ++ "_fits.json") id out
      protectInputs inputs target
      createDirectoryIfMissing True (takeDirectory target)
      writeFileUtf8 target (encode (JObject ([("schema",JString "coscad.fits/1"),("pass",JBool (all fst fits && ok)),("fits",JArray (map snd fits))] ++ friction)) ++ "\n")
      putStrLn ("Fit report written to " ++ target)
      refuse (fits,unmet)
    Just m -> runSweep view input out ar inputs m requirements table requests >>= refuse

-- Returns the fits as judged against the sweep, for the caller to refuse on.
runSweep :: Bool -> FilePath -> Maybe FilePath -> AsmResult -> [FilePath] -> Mechanism -> [Fit] -> [F.Entry] -> [F.Request]
         -> IO ([(Bool,JValue)],Maybe String)
runSweep view input out ar inputs m requirements table requests = do
  let target = maybe (dropExtension input ++ "_motion.json") id out
      html = replaceExtension target "html"
      allowed = contacts m ++ [(a,b) | Mate _ a _ b _ _ _ <- arConstraints ar]
      (lo,hi,n) = driveRange m
      hinge = kind (driven m) == Hinge
      motor = linkName (driven m)
  protectInputs inputs target
  when view (protectInputs (target:inputs) html)
  meshes <- forM (arParts ar) $ \(name,shape) -> do
    mesh <- nativeIndexedCSGMesh (resolve shape) >>= either (abort . inputFailure) pure
    when (null (indexedFaces mesh)) (abort (inputFailure ("motion: empty part " ++ name)))
    pure (name,mesh)
  let collect _ [] = pure ([],Nothing)
      collect _ (Left why:_) = pure ([],Just why)
      collect base (Right s:rest) = do
        distances <- measure allowed base s meshes
        let start = if M.null base then M.fromList [(pair,v) | Gap pair _ v _ _ <- distances] else base
        (xs,err) <- collect start rest
        pure ((s,distances):xs,err)
  (samples,failure) <- collect M.empty (sweep m)
  -- Friction is worked from the poses that solved; a sweep that stops short is refused below anyway.
  (frictionPass,friction,unmet) <- either bad pure $ F.assess table
    (Just ( [(linkName j,kind j == Hinge) | j <- joints m], linkName (driven m)
          , let (from,to,_) = driveRange m in if to < from then -1 else 1
          , [F.Pose (drivePosition s) (effort s) (ratios s) | (s,_) <- samples] ))
    (fitBands requirements) requests
  let violations = [(drivePosition s,exceeded s,[(a,b) | Gap (a,b) _ _ _ True <- gs]) | (s,gs) <- samples,
                    not (null (exceeded s)) || or [hit | Gap _ _ _ _ hit <- gs]]
      peak = maximum (0:[abs (effort s) | (s,_) <- samples])
      unit = if hinge then "N m" else "N"
      nearest includeContacts = case sort [(d,a,b,drivePosition s) | (s,gs) <- samples,
                                       Gap (a,b) d _ intentional _ <- gs, includeContacts || not intentional] of
        [] -> JNull
        (d,a,b,x):_ -> JObject [("gap_mm",JNumber d),("parts",JArray [JString a,JString b]),("drive",JNumber x)]
      failedAt = lo + (hi-lo)*fromIntegral (length samples)/fromIntegral n
      -- Each fit against its two parts over every sampled pose.
      seen (Fit a b _ _ _ _ _ _) = case [(d,v) | (_,gs) <- samples, Gap (x,y) d v _ _ <- gs, (x,y) == (a,b) || (x,y) == (b,a)] of
        [] -> Nothing
        pairs -> Just (minimum (map fst pairs),maximum (map snd pairs))
      fits = [checkFit (seen fit) fit | fit <- requirements]
      fitPass = all fst fits
      fields = [("fits",JArray (map snd fits)) | not (null fits)]
      proof = failure >>= const (lockEvidence m failedAt)
      report = JObject $ fields ++ friction ++
        [ ("schema",JString "coscad.motion/1"),("source",JString input)
        , ("drive",JString motor),("step",JNumber ((hi-lo)/fromIntegral n))
        , ("units",JObject [(linkName link,JString (if kind link == Hinge then "deg" else "mm")) | link <- joints m])
        , ("closure_tolerance",JObject [("mm",JNumber (tolPosition (tolerance m))),("rotation_entry",JNumber (tolRotation (tolerance m)))])
        , ("loads",JArray [JObject [("part",JString name),("local_point_mm",vec point),("world_force_n",vec force)] | (name,point,force) <- forces m])
        , ("travel",JObject [(linkName j, JArray [JNumber (minimum xs),JNumber (maximum xs)])
                            | j <- joints m, let xs = [coordinates s M.! linkName j | (s,_) <- samples], not (null xs)])
        , ("effort_unit",JString unit),("peak_abs_effort",JNumber peak)
        , ("minimum_sampled_clearance",nearest True),("minimum_unconnected_clearance",nearest False)
        , ("pass",JBool (fitPass && frictionPass && failure == Nothing && null violations))
        , ("failed_step",maybe JNull (\why -> JObject [("index",JNumber (fromIntegral (length samples))),("drive",JNumber failedAt),("reason",JString (maybe why id proof)),("confirmed_lock",JBool (proof /= Nothing))]) failure)
        , ("samples",JArray (map (uncurry frame) samples))
        , ("limitations",JArray (map JString
            ["Discrete poses only. Interference between samples can be missed. Connected or allowed pairs flag overlap growth above 0.01 mm3."
            ,"World velocities and joint ratios are per radian or mm of drive. Angular rates use radians. Quasi-static only, no inertia, friction, impact or compliance."])) ]
  createDirectoryIfMissing True (takeDirectory target)
  writeFileUtf8 target (encode report ++ "\n")
  when view (writeFileUtf8 html (motionPage meshes report))
  putStrLn ("motion: " ++ show (length samples) ++ " poses, peak effort " ++ show peak ++ " " ++ unit ++ ". Wrote " ++ target)
  let describeViolation (x,limits,hits) =
        "at " ++ show x ++ " limits exceeded " ++ show limits ++ ", collisions " ++ show hits
  case (failure,violations) of
    (Just why, vs) ->
      let extra = case vs of
            (v:_) -> " (earlier violation " ++ describeViolation v ++ ")"
            [] -> ""
      in abort (maybe (inputFailure (why ++ extra)) (\p -> designFailure (p ++ extra)) proof)
    (_, v:_) -> abort (designFailure ("motion: " ++ describeViolation v))
    _ -> pure (fits,unmet)
