-- | Motion samples are evaluated on the same mesh throughout a sweep.
-- Interference on an intentional pair is measured against its first pose.
module Coscad.Mechanism.Command (processMotion) where

import Control.Monad (forM, unless, when)
import Coscad.Assemble
import Coscad.Assembly.Instances (protectInputs)
import Coscad.Backend (nativeIndexedCSGMesh)
import Coscad.Constraint (Constraint(..),Tolerance(..))
import Coscad.Geometry (V3,resolve)
import Coscad.IO (readFileUtf8, writeFileUtf8)
import Coscad.Instance (affApply)
import Coscad.Json
import Coscad.Manifold (MeshOp(MeshIntersection),indexedOperation)
import Coscad.Mechanism
import Coscad.Mechanism.View (motionPage)
import Coscad.Mesh (meshVolume)
import Coscad.Mesh.Distance (meshDistance)
import Coscad.Mesh.Indexed
import Coscad.Report
import Data.List (tails,sort)
import qualified Data.Map.Strict as M
import System.Directory (createDirectoryIfMissing,doesFileExist)
import System.FilePath (dropExtension,replaceExtension,takeDirectory)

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

processMotion :: Emit -> Bool -> FilePath -> Maybe FilePath -> IO (Either Failure ())
processMotion emit view input out = runCommand $ do
  exists <- doesFileExist input
  unless exists (abort (inputFailure ("motion: missing " ++ input)))
  text <- readFileUtf8 input
  ar <- loadAssemblyText emit input text >>= either (abort . asmFailure) pure
  m <- either (abort . inputFailure) pure (mechanismFrom ar text)
  let target = maybe (dropExtension input ++ "_motion.json") id out
      html = replaceExtension target "html"
      sources a = arSource a : [p | (_,p,_) <- arReferences a] ++ concatMap (sources . snd) (arChildren a)
      allowed = contacts m ++ [(a,b) | Mate _ a _ b _ _ _ <- arConstraints ar]
      (lo,hi,n) = driveRange m
      hinge = kind (driven m) == Hinge
      motor = linkName (driven m)
  protectInputs (sources ar) target
  when view (protectInputs (target:sources ar) html)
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
  let violations = [(drivePosition s,exceeded s,[(a,b) | Gap (a,b) _ _ _ True <- gs]) | (s,gs) <- samples,
                    not (null (exceeded s)) || or [hit | Gap _ _ _ _ hit <- gs]]
      peak = maximum (0:[abs (effort s) | (s,_) <- samples])
      unit = if hinge then "N m" else "N"
      nearest includeContacts = case sort [(d,a,b,drivePosition s) | (s,gs) <- samples,
                                       Gap (a,b) d _ intentional _ <- gs, includeContacts || not intentional] of
        [] -> JNull
        (d,a,b,x):_ -> JObject [("gap_mm",JNumber d),("parts",JArray [JString a,JString b]),("drive",JNumber x)]
      failedAt = lo + (hi-lo)*fromIntegral (length samples)/fromIntegral n
      proof = failure >>= const (lockEvidence m failedAt)
      report = JObject
        [ ("schema",JString "coscad.motion/1"),("source",JString input)
        , ("drive",JString motor),("step",JNumber ((hi-lo)/fromIntegral n))
        , ("units",JObject [(linkName link,JString (if kind link == Hinge then "deg" else "mm")) | link <- joints m])
        , ("closure_tolerance",JObject [("mm",JNumber (tolPosition (tolerance m))),("rotation_entry",JNumber (tolRotation (tolerance m)))])
        , ("loads",JArray [JObject [("part",JString name),("local_point_mm",vec point),("world_force_n",vec force)] | (name,point,force) <- forces m])
        , ("travel",JObject [(linkName j, JArray [JNumber (minimum xs),JNumber (maximum xs)])
                            | j <- joints m, let xs = [coordinates s M.! linkName j | (s,_) <- samples], not (null xs)])
        , ("effort_unit",JString unit),("peak_abs_effort",JNumber peak)
        , ("minimum_sampled_clearance",nearest True),("minimum_unconnected_clearance",nearest False)
        , ("pass",JBool (failure == Nothing && null violations))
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
    _ -> pure ()
