-- | Explicit experimental bridge from physical assembly instances to bonded Hex20.
module Coscad.Stress.Assembly (assemblyProblem, calibrate, processAssemblyStress, processAssemblyRegions, processAssemblyRefinement) where
import Coscad.Assembly.Instances
import Coscad.Instance
import Coscad.Backend (nativeCSGMesh)
import Coscad.Geometry (V3, vsub, mApply)
import Coscad.Mesh (Tri, meshMap, meshBounds, meshVolume)
import Coscad.Json
import Coscad.IO (writeFileUtf8Atomic)
import Coscad.Report
import Coscad.Stress.Hex20 (csCentre)
import Coscad.Stress.Bonded
import Coscad.Stress.Voxel
import Coscad.Validate (finite)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Control.Monad (unless, forM)
import System.FilePath (dropExtension)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString as BS
import qualified Crypto.Hash.SHA256 as SHA
import Numeric (showHex)
import GHC.Clock (getMonotonicTimeNSec)

check :: Bool -> String -> Either String ()
check ok msg = unless ok (Left ("assembly FEA: " ++ msg))
vec :: V3 -> [Double]
vec (x,y,z)=[x,y,z]
number :: JValue -> Either String Double
number (JNumber x) | finite x = Right x
number _ = Left "assembly FEA: expected finite number"
string :: JValue -> Either String String
string (JString s) = Right s
string _ = Left "assembly FEA: expected string"
array :: JValue -> Either String [JValue]
array (JArray xs) = Right xs
array _ = Left "assembly FEA: expected array"
field :: String -> JValue -> Either String JValue
field k v = maybe (Left ("assembly FEA: missing " ++ k)) Right (lookupKey k v)
object :: [String] -> JValue -> Either String ()
object keys (JObject xs) = check (all ((`elem` keys).fst) xs && length xs == Set.size (Set.fromList (map fst xs))) "unknown or duplicate field"
object _ _ = Left "assembly FEA: expected object"
triple :: JValue -> Either String V3
triple (JArray [x,y,z]) = (,,) <$> number x <*> number y <*> number z
triple _ = Left "assembly FEA: expected three finite coordinates"

-- Grid-exact orthogonal boundaries only. Sampling alone cannot prove a thin
-- void or a sloping surface is represented by fully filled cells.
exactGrid :: Int -> Double -> [Tri] -> Either String VoxelGrid
exactGrid limit h tris = do
  let vertices=concat [[a,b,c] | (a,b,c)<-tris]
      aligned x=finite x && abs (x/h)<=1e7 && abs (x/h-fromInteger (round (x/h)))<1e-7
      axisFace (a,b,c)=any (\k -> abs ((vec a!!k)-(vec b!!k))<h*1e-7 && abs ((vec a!!k)-(vec c!!k))<h*1e-7) [0..2]
  check (all (all aligned . vec) vertices && all axisFace tris) "geometry must have grid-aligned orthogonal boundaries; refine cell size or use a supported part"
  let snap (x,y,z)=let q a=fromInteger (round (a/h))*h in (q x,q y,q z)
      clean=meshMap snap tris
      (lo,hi)=meshBounds clean
      counts=map (\x -> round (x/h) :: Integer) (vec (vsub hi lo))
  check (all (>0) counts && product counts<=toInteger limit) ("body exceeds the " ++ show limit ++ "-cell grid budget; use a larger cell_mm")
  grid<-voxelize h clean
  check (all (==1) (Map.elems (vgFill grid))) "part contains partially filled cells"
  pure grid

region :: Map.Map String Body -> JValue -> Either String Patch
region bodies v = do
  object ["instance","axis","side","plane_mm","bounds_mm"] v
  name<-field "instance" v >>= string
  body<-maybe (Left ("assembly FEA: unknown instance "++name)) Right (Map.lookup name bodies)
  axisName<-field "axis" v >>= string
  axis<-maybe (Left "assembly FEA: axis must be x, y or z") Right (lookup axisName [("x",0),("y",1),("z",2)])
  side<-field "side" v >>= number
  check (side==1 || side==(-1)) "side must be +1 or -1"
  plane<-field "plane_mm" v >>= number
  (lo,hi)<-field "bounds_mm" v >>= \b -> case b of
    JArray [a,c] -> (,) <$> triple a <*> triple c
    _ -> Left "assembly FEA: bounds_mm must contain lower and upper coordinates"
  let h=vgCell (bodyGrid body)   -- the body's own cell size
      lower=vec lo; upper=vec hi; eps=h*1e-7; other=filter (/=axis) [0..2]
      aligned x=abs (x/h)<=1e7 && abs (x/h-fromInteger(round(x/h)))<1e-7
  check (all aligned (plane:lower++upper)) (name++": region bounds must align with the body's cell grid")
  check (abs (lower!!axis-plane)<eps && abs (upper!!axis-plane)<eps && all (\k -> upper!!k>lower!!k) other) "bounds must describe a nonempty rectangle in the selected plane"
  let grid=bodyGrid body
      selected f = let corner=vec(cellCorner grid (faceCell f)); facePlane=corner!!axis + if faceSign f>0 then h else 0
                   in faceAxis f==axis && faceSign f==round side && abs(facePlane-plane)<eps &&
                     all (\k -> corner!!k>=lower!!k-eps && corner!!k+h<=upper!!k+eps) other
      faces=filter selected (exteriorFaces grid)
      area=product [upper!!k-lower!!k | k<-other]
  check (not(null faces) && abs(fromIntegral(length faces)*h*h-area)<=max 1 area*1e-7)
    (name++": region is empty, partial or crosses a hole; specify a fully covered exterior rectangle")
  pure (Patch name faces)

-- A sampled cell may miss a narrow drilled hole. For a perfect bond,
-- intersect the original coplanar surface triangles with each face square.
-- Clipping preserves area even when triangles extend beyond the patch.
surfaceCovers :: [Tri] -> VoxelGrid -> Face -> Bool
surfaceCovers tris grid face = abs (sum (map area tris) - h*h) <= h*h*1e-6
  where
    h = vgCell grid
    axis = faceAxis face
    u = (axis+1) `mod` 3
    v = (axis+2) `mod` 3
    corner = vec (cellCorner grid (faceCell face))
    plane = corner!!axis + if faceSign face > 0 then h else 0
    project a = (vec a!!u - corner!!u, vec a!!v - corner!!v)
    edges [] = []
    edges ps@(x:xs) = zip ps (xs++[x])
    clip distance ps = concatMap cut (edges ps)
      where cut (a@(x,y),b@(xx,yy)) =
              let da=distance a; db=distance b; t=da/(da-db)
                  crossPoint=(x+t*(xx-x),y+t*(yy-y))
               in [crossPoint | (da>=0)/=(db>=0)] ++ [b | db>=0]
    area (a,b,c)
      | any (\p -> abs (vec p!!axis-plane)>h*1e-7) [a,b,c] = 0
      | otherwise = let poly=foldl (flip clip) (map project [a,b,c])
                               [fst,snd,(h-).fst,(h-).snd]
                        signed=sum [x*yy-y*xx | ((x,y),(xx,yy))<-edges poly]/2
                     in max 0 (fromIntegral (faceSign face)*signed)

assemblyProblem :: InstanceSnapshot -> JValue -> IO (Either String BondedProblem)
assemblyProblem snap config = fmap (fmap fst) (prepareAssembly StandardBudget snap config)

prepareAssembly :: AssemblyBudget -> InstanceSnapshot -> JValue -> IO (Either String (BondedProblem,JValue))
prepareAssembly budget snap config = case setup of
  Left e -> pure (Left e)
  Right (sampled,h,materials,tolerance,solver,weights,cells,printed) -> do
    meshes<-forM (isInstances snap) $ \r -> do
      if not(rigid (riTransform r)) then pure (Left "assembly FEA: scaled/sheared instance transforms are unsupported") else do
        mesh<-nativeCSGMesh (riShape r)
        pure $ do
          local<-mesh
          let placed=meshMap (affApply (riTransform r)) local
          grid<-(if sampled then voxelizeAligned else exactGrid (maxOccupiedCells budget)) (Map.findWithDefault h (riId r) cells) placed
          (young,poisson)<-maybe (Left "assembly FEA: missing material") Right (Map.lookup (riId r) materials)
          pure (Body (riId r) grid young poisson,placed)
    pure $ do
      rows<-sequence meshes
      let bodies=map fst rows
          surfaces=Map.fromList [(bodyName b,(bodyGrid b,tris)) | (b,tris)<-rows]
      check (sum(map (voxelCount.bodyGrid) bodies)<=maxOccupiedCells budget) ("assembly exceeds the " ++ show (maxOccupiedCells budget) ++ "-cell budget; use a larger cell_mm")
      let table=Map.fromList [(bodyName b,b)|b<-bodies]; patch=region table
          sizeOf name=maybe h (vgCell . bodyGrid) (Map.lookup name table)
          bondPatch v=do
            p<-patch v
            let (grid,tris)=surfaces Map.! patchBody p
                whole f=Map.lookup (faceCell f) (vgFill grid)==Just 1 && surfaceCovers tris grid f
            check (not sampled || all whole (patchFaces p)) "bond crosses a hole, partial cell or nonplanar surface"
            pure p
      supports<-field "supports" config >>= array >>= mapM patch
      loads<-fmap concat (field "loads" config >>= array >>= mapM (\v -> do
        object (if sampled then ["region","force_n","pressure_mpa","water_level_mm","liquid_density_g_cm3"] else ["region","force_n"]) v
        p<-field "region" v >>= patch
        let hb=sizeOf (patchBody p)
            along face total i=if i==faceAxis face then total else 0
            pushOn face faces q=let total=negate q*hb*hb*fromIntegral (length faces*faceSign face) in (along face total 0,along face total 1,along face total 2)
        case (lookupKey "force_n" v,lookupKey "pressure_mpa" v,lookupKey "water_level_mm" v) of
          (Just force,Nothing,Nothing)->(\f -> [(p,f)]) <$> triple force
          (Nothing,Just pressure,Nothing)->do
            q<-number pressure
            case patchFaces p of
              face:_ -> pure [(p,pushOn face (patchFaces p) q)]
              [] -> Left "assembly FEA: empty pressure patch"
          -- Still liquid against the region: rho g (level - z) at each face
          -- centre, as one load per row of faces at the same height.
          (Nothing,Nothing,Just level)->do
            top<-number level
            density<-maybe (Right 1) number (lookupKey "liquid_density_g_cm3" v)
            check (density>0) "liquid density must be positive"
            grid<-maybe (Left "assembly FEA: unknown instance") (Right . bodyGrid) (Map.lookup (patchBody p) table)
            let (_,_,cz)=vgOrigin grid
                centre f=let (_,_,k)=faceCell f in cz+hb*(fromIntegral k+(if faceAxis f==2 then (if faceSign f>0 then 1 else 0) else 0.5))
                levels=Map.toList (Map.fromListWith (++) [(centre f,[f]) | f<-patchFaces p])
                wet=[(Patch (patchBody p) fs,pushOn face fs (density*9.80665e-6*(top-z))) | (z,fs@(face:_))<-levels,top>z]
            check (not (null wet)) "the liquid surface is not above any face of the region"
            pure wet
          _ -> Left "assembly FEA: specify exactly one of force_n, pressure_mpa or water_level_mm"))
      bonds<-field "bonds" config >>= array >>= mapM (\v -> do
        object (if sampled then ["name","a","b","stiffness_n_mm","stiffness_n_mm3","stiffness_source"] else ["name","a","b"]) v
        name<-field "name" v >>= string
        a<-field "a" v >>= bondPatch
        b<-field "b" v >>= bondPatch
        case lookupKey "stiffness_source" v of
          Nothing -> pure ()
          Just value -> string value >>= \label -> check (not (null label)) "stiffness_source must identify the measurement or assumption"
        -- A joint's stiffness is either a total per world axis (N/mm), or a
        -- stiffness per area (N/mm3) across the joint and along it, which one
        -- calibration then carries to a joint of any size.
        case (lookupKey "stiffness_n_mm" v,lookupKey "stiffness_n_mm3" v) of
          (Nothing,Nothing) -> pure (Bond name a b)
          (Just k,Nothing) -> Spring name a b <$> triple k
          (Nothing,Just k) -> do
            object ["normal","shear"] k
            normal<-field "normal" k >>= number
            shear<-field "shear" k >>= number
            face<-case patchFaces a of
              f:_ -> pure f
              [] -> Left "assembly FEA: empty joint patch"
            let area=fromIntegral (length (patchFaces a))*sizeOf (patchBody a)^(2::Int)
                on i=area*(if i==faceAxis face then normal else shear)
            pure (Spring name a b (on 0,on 1,on 2))
          _ -> Left "assembly FEA: give a joint stiffness_n_mm or stiffness_n_mm3, not both")
      probes<-maybe (Right []) (\v -> array v >>= mapM (\row -> do
        object ["name","region"] row
        (,) <$> (field "name" row >>= string) <*> (field "region" row >>= patch))) (lookupKey "probes" config)
      let geometry (b,tris)=
            let grid=bodyGrid b; input=abs (meshVolume tris)
             in JObject [("instance",JString (bodyName b)),("source_volume_mm3",JNumber input),
                   ("sampled_volume_mm3",JNumber (voxelVolume grid)),
                   ("occupied_cells",JNumber (fromIntegral (voxelCount grid))),
                   ("xy_cell_mm",JNumber (vgCell grid)),("xy_footprint_mm",JArray
                     [JArray [JNumber x,JNumber y] | (i,j)<-Set.toAscList
                       (Set.map (\(ix,iy,_) -> (ix,iy)) (vgCells grid)),
                       let (x,y,_)=cellCorner grid (i,j,0)])]
          selection role p=
            let grid=bodyGrid (table Map.! patchBody p); hb=vgCell grid
                square f=let (x,y,z)=cellCorner grid (faceCell f)
                             corner=[x,y,z]; axis=faceAxis f
                             point u v=JArray [JNumber (c+hb*component i) | (i,c)<-zip [0..] corner,
                               let component j | j==axis = if faceSign f>0 then 1 else 0
                                               | j==(axis+1) `mod` 3 = u
                                               | otherwise = v]
                          in JArray [point 0 0, point 1 0, point 1 1, point 0 1]
             in JObject [("role",JString role),("instance",JString (patchBody p)),
                         ("area_mm2",JNumber (hb*hb*fromIntegral (length (patchFaces p)))),
                         ("faces_mm",JArray (map square (patchFaces p)))]
          preview=JObject [("geometry",JArray (map geometry rows)),("regions",JArray
            (map (selection "support") supports ++ map (selection "load".fst) loads ++ map (selection "probe".snd) probes ++
             [selection (bondName b) side | b<-bonds,side<-[bondA b,bondB b]]))]
      pure (BondedProblem bodies bonds supports loads tolerance 50000 solver [(name,q) | (name,q)<-weights] printed probes,preview)
  where
    setup = do
      schema<-field "schema" config >>= string
      let sampled=schema=="coscad.assembly-sampled/1"
      object (["schema","cell_mm","bodies","supports","loads","bonds","solver"] ++ (if sampled then ["tolerance","gravity_g","probes","calibrate"] else [])) config
      gravity<-maybe (Right Nothing) (fmap Just . triple) (lookupKey "gravity_g" config)
      solver<-parseSolver (lookupKey "solver" config)
      tolerance<-maybe (Right 1e-9) number (lookupKey "tolerance" config)
      check (tolerance>=1e-12 && tolerance<=1e-4) "invalid solver tolerance"
      check (schema `elem` ["coscad.assembly-bonded/1","coscad.assembly-sampled/1"]) "unknown assembly analysis schema"
      h<-field "cell_mm" config >>= number
      check (h>0) "cell_mm must be positive"
      rows0<-field "bodies" config >>= array
      check (not(null rows0) && length rows0<=32) "need 1..32 bodies"
      rows<-mapM (\v -> do
        object (["instance","young_mpa","poisson"] ++ (if sampled then ["material_source","density_g_cm3","cell_mm","printed"] else [])) v
        case lookupKey "material_source" v of
          Nothing -> pure ()
          Just value -> string value >>= \label -> check (not (null label)) "material_source must identify the measurement or assumption"
        name<-field "instance" v >>= string
        e<-field "young_mpa" v >>= number
        nu<-field "poisson" v >>= number
        check (e>0 && e<=1e9 && nu>=0 && nu<=0.45) "invalid isotropic material constants"
        density<-maybe (Right Nothing) (fmap Just . number) (lookupKey "density_g_cm3" v)
        -- A body's own cell size: a whole multiple of the smallest in the file.
        own<-maybe (Right h) number (lookupKey "cell_mm" v)
        check (own>0) "a body's cell_mm must be positive"
        -- Printed as walls around infill. The infill's stiffness, as a
        -- fraction of the solid's, is its density squared unless stated
        -- (a bending-dominated cellular solid; an assumption until measured).
        shell<-case lookupKey "printed" v of
          Nothing -> pure Nothing
          Just q -> do
            object ["shell_mm","infill_density","infill_stiffness_fraction","source"] q
            t<-field "shell_mm" q >>= number
            rho<-field "infill_density" q >>= number
            check (t>0 && rho>0 && rho<=1) "printed needs a positive shell_mm and an infill_density in (0,1]"
            phi<-maybe (Right (rho*rho)) number (lookupKey "infill_stiffness_fraction" q)
            check (phi>0 && phi<=1) "infill_stiffness_fraction must be in (0,1]"
            case lookupKey "source" q of
              Nothing -> pure ()
              Just value -> string value >>= \label -> check (not (null label)) "a printed source must identify the measurement or assumption"
            pure (Just (Printed t rho phi))
        pure (name,(((e,nu),density),(own,shell)))) rows0
      let pairs=[(name,m) | (name,(m,_))<-rows]
          sizes=[own | (_,(_,(own,_)))<-rows]
          smallest=minimum (h:sizes)
          whole x=abs (x/smallest-fromInteger (round (x/smallest)))<=1e-8
      check (all whole sizes) "every body's cell_mm must be a whole multiple of the smallest"
      -- Own weight: every body states its density when gravity_g is given.
      weights<-case gravity of
        Nothing -> pure []
        Just (gx,gy,gz) -> do
          check (gx/=0 || gy/=0 || gz/=0) "gravity_g must be nonzero"
          mapM (\(name,(_,density)) -> case density of
            Just d | d>0 -> let k=d*1e-6*9.80665 in pure (name,(k*gx,k*gy,k*gz))
            _ -> Left ("assembly FEA: gravity_g needs a positive density_g_cm3 for " ++ name)) pairs
      let materials=Map.fromList [(name,m) | (name,(m,_))<-pairs]
      check (Map.size materials==length pairs && Map.keysSet materials==Set.fromList(map riId (isInstances snap)))
        "declare exactly one material for every physical leaf instance; no implicit omissions"
      pure (sampled,h,materials,tolerance,solver,weights
           ,Map.fromList [(name,own) | (name,(_,(own,_)))<-rows]
           ,[(name,pr) | (name,(_,(_,Just pr)))<-rows])

-- The stiffness matrix of one homogeneous linear body scales with E.
-- Keep Poisson ratio, geometry, support conditions and loads fixed. A
-- compliant joint or a second material would invalidate the inverse.
fitModulus :: AssemblyBudget -> BondedProblem -> JValue -> Either String (BondedProblem,BondedResult,JValue)
fitModulus budget problem request = do
  object ["fit","probes","axis","target_mm","uncertainty_mm"] request
  body <- case bpBodies problem of
    [b] | null (bpBonds problem) && null (bpPrinted problem) -> Right b
    _ -> Left "assembly FEA: fitting young_mpa needs one homogeneous solid body without joints"
  names <- field "probes" request >>= array >>= mapM string
  check (not (null names) && length names == Set.size (Set.fromList names)
         && all (`elem` map fst (bpProbes problem)) names) "give distinct, existing probe names"
  axisName <- field "axis" request >>= string
  component <- maybe (Left "assembly FEA: calibrate axis must be x, y or z") Right
    (lookup axisName [("x",\(x,_,_) -> x),("y",\(_,y,_) -> y),("z",\(_,_,z) -> z)])
  target <- field "target_mm" request >>= number
  delta <- field "uncertainty_mm" request >>= number
  check (delta >= 0 && delta < abs target) "uncertainty_mm must be nonnegative and smaller than the target magnitude"
  let run q = do
        result <- solveBondedWithBudget budget q
        ds <- mapM (\name -> maybe (Left "missing probe result") (Right . component) (lookup name (baProbes result))) names
        pure (sum ds / fromIntegral (length ds),result)
  (before,_) <- run problem
  let e0 = bodyYoung body
      estimate magnitude = e0 * abs before / magnitude
      fitted = estimate (abs target)
      lo = estimate (abs target + delta)
      hi = estimate (abs target - delta)
      updated = problem {bpBodies=[body {bodyYoung=fitted}]}
  check (before * target > 0) "target and predicted motion must have the same nonzero direction"
  check (all (\e -> finite e && e > 0) [lo,fitted,hi]) "modulus estimate is out of range"
  (after,result) <- run updated
  check (abs (after - target) <= 1e-5 * abs target) "fitted modulus did not reproduce the target"
  pure (updated,result,JObject
    [("request",request),("original_young_mpa",JNumber e0),("young_mpa",JNumber fitted),
     ("measurement_bounds_mpa",JArray [JNumber lo,JNumber hi]),("predicted_mm",JNumber before),
     ("refitted_mm",JNumber after),("solves",JNumber 2)])

-- | Fit one spring joint to a measurement: scale the named joint's stiffness
-- (all three axes together) until the named probe's mean displacement along
-- one axis equals the measured value. The displacement is close to linear in
-- the joint's compliance, so the search is a secant iteration on 1/scale.
calibrate :: AssemblyBudget -> BondedProblem -> JValue -> Either String (BondedProblem,BondedResult,JValue)
calibrate budget problem request
  | Just (JString "young_mpa") <- lookupKey "fit" request =
      fitModulus budget problem request
calibrate budget problem request = do
  object ["bond","probe","axis","target_mm"] request
  bondName'<-field "bond" request >>= string
  probe<-field "probe" request >>= string
  axisName<-field "axis" request >>= string
  axis<-maybe (Left "assembly FEA: calibrate axis must be x, y or z") Right (lookup axisName [("x",0),("y",1),("z",2)])
  target<-field "target_mm" request >>= number
  check (target/=0) "calibrate target_mm must be nonzero"
  start<-case [k | Spring name _ _ k<-bpBonds problem,name==bondName'] of
    [k] -> pure k
    _ -> Left ("assembly FEA: calibrate names no spring joint '"++bondName'++"' (give it a starting stiffness)")
  check (probe `elem` map fst (bpProbes problem)) ("calibrate names no probe '"++probe++"'")
  let scaled x=problem {bpBonds=[case b of
                 Spring name pa pb _ | name==bondName' -> Spring name pa pb (let (kx,ky,kz)=start in (kx/x,ky/x,kz/x))
                 _ -> b | b<-bpBonds problem]}
      measure x=do
        r<-solveBondedWithBudget budget (scaled x)
        d<-maybe (Left "assembly FEA: probe missing from the result") Right (lookup probe (baProbes r))
        pure (vec d!!axis,r)
      close d=abs (d-target)<=1e-6*abs target
      search :: Int -> (Double,Double) -> (Double,Double,BondedResult) -> Either String (Double,Double,BondedResult,Int)
      search n (x0,d0) (x1,d1,r1)
        | close d1 = Right (x1,d1,r1,n)
        | n>=16 = Left ("assembly FEA: calibration did not settle in 16 solves (reached "++show d1++" mm for a target of "++show target++" mm)")
        | d1==d0 = Left "assembly FEA: the probe does not move with the joint's stiffness; calibrate a joint the probe depends on"
        | otherwise =
            let x2=x1+(target-d1)*(x1-x0)/(d1-d0)
                rigidTravel=d1-x1*(d1-d0)/(x1-x0)
             in if x2<=0 || x2/=x2
                  then Left ("assembly FEA: the measured "++show target++" mm is stiffer than a rigid joint would give (about "++show rigidTravel++" mm); check the model and the material before the joint")
                  else if x2>1e9 then Left "assembly FEA: the measurement needs a joint more than a billion times softer than the starting stiffness"
                  else measure x2 >>= \(d2,r2) -> search (n+1) (x1,d1) (x2,d2,r2)
  (da,_)<-measure 1
  (db,rb)<-measure 0.5
  (x,d,r,solves)<-search 2 (1,da) (0.5,db,rb)
  let fittedProblem=scaled x
      (kx,ky,kz)=let (a,b,c)=start in (a/x,b/x,c/x)
      area=case [irArea i | i<-baInterfaces r,irName i==bondName'] of
        a:_ -> a
        [] -> 1
  pure (fittedProblem,r,JObject
    [("bond",JString bondName'),("probe",JString probe),("axis",JString axisName),("target_mm",JNumber target),("reached_mm",JNumber d)
    ,("scale_from_start",JNumber (1/x)),("stiffness_n_mm",JArray (map JNumber [kx,ky,kz]))
    ,("stiffness_n_mm3",JArray (map (JNumber . (/area)) [kx,ky,kz])),("joint_area_mm2",JNumber area),("solves",JNumber (fromIntegral solves))
    ,("note",JString "All three axes were scaled together; the fit fixes only the direction the test loaded.")])

processAssemblyStress, processAssemblyRegions, processAssemblyRefinement :: Emit -> FilePath -> FilePath -> Maybe FilePath -> IO (Either Failure ())
processAssemblyStress = writeAssemblyReport StandardBudget False
processAssemblyRegions = writeAssemblyReport StandardBudget True
processAssemblyRefinement = writeAssemblyReport RefinementBudget False

writeAssemblyReport :: AssemblyBudget -> Bool -> Emit -> FilePath -> FilePath -> Maybe FilePath -> IO (Either Failure ())
writeAssemblyReport budget previewOnly emit input spec output = runCommand $ do
  start<-getMonotonicTimeNSec
  snap<-loadInstances emit input >>= either abort pure
  bytes<-BS.readFile spec
  source<-either (const (abort(inputFailure "assembly FEA: config is not UTF-8"))) (pure.Text.unpack) (Text.decodeUtf8' bytes)
  config<-either (abort.inputFailure) pure (decode source)
  (problem0,preview)<-prepareAssembly budget snap config >>= either (abort.inputFailure) pure
  prepared<-getMonotonicTimeNSec
  result<-if previewOnly then pure [] else do
    (problem,solved,fitted)<-case lookupKey "calibrate" config of
      Nothing -> (\r -> (problem0,r,[])) <$> either (abort.designFailure) pure (solveBondedWithBudget budget problem0)
      Just request -> (\(q,r,j) -> (q,r,[("calibration",j)])) <$> either (abort.designFailure) pure (calibrate budget problem0 request)
    let normals=Map.fromList [(riId r, fmap (\(m,_) -> mApply m (0,0,1)) (printToAssembly r)) | r<-isInstances snap]
        layer b=case Map.lookup (brName b) normals of
          Just (Just (x,y,z)) ->
            let tensions=[xx*x*x+yy*y*y+zz*z*z+2*(xy*x*y+yz*y*z+zx*z*x)
                         | (_,_,cell)<-brCells b,[xx,yy,zz,xy,yz,zx]<-[csCentre cell]]
             in JNumber (maximum (0:tensions))
          _ -> JNull
    pure ([("result",bondedJson problem solved),("max_cell_centre_layer_normal_tension_mpa",
          JObject [(brName b,layer b) | b<-baBodies solved])] ++ fitted)
  finished<-getMonotonicTimeNSec
  let seconds a b=JNumber (fromIntegral (b-a)/1e9)
      target=maybe (dropExtension input++if previewOnly then "_regions.json" else "_bonded_stress.json") id output
      hash=concatMap (\n -> let h=showHex n "" in if length h==1 then '0':h else h) (BS.unpack(SHA.hash bytes))
      report=JObject $ [("schema",JString (if previewOnly then "coscad.assembly-regions/1" else "coscad.assembly-stress/1")),("experimental",JBool True)
        ,("assembly",instancesJson snap),("analysis_source",JString spec),("analysis_sha256",JString hash)
        ,("prepare_seconds",seconds start prepared),("solve_seconds",if previewOnly then JNull else seconds prepared finished)
        ,("region_specification",config),("preview",preview)] ++ result
  protectInputs (spec:map fst (isSources snap)) target
  writeFileUtf8Atomic target (encodePretty report++"\n")
  emit (Note ("Wrote "++target++" (experimental bonded assembly; no strength verdict)"))
