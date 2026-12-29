-- | One prescribed joint coordinate. Propagate a spanning forest from
-- fixed bodies, then close the remaining edges in joint coordinates.
-- User angles are degrees. Derivatives and virtual work use radians.
module Coscad.Mechanism
  ( Kind(..), Link(..), MotionLine(..), Mechanism, Sample(..)
  , prepare, prepareStudy, initialMates, sweep, lockEvidence, joints, contacts, driven, driveRange, forces, tolerance
  ) where

import Control.Monad (unless, when)
import Coscad.Constraint
import Coscad.Geometry
import Coscad.Instance (Aff, affApply, affCompose)
import Coscad.Mechanism.Closure
import Coscad.Shape (Shape)
import Coscad.Validate (finite)
import Data.List (nub, partition)
import qualified Data.Map.Strict as M

data Kind = Hinge | Slide deriving (Eq,Show)

data Link = Link
  { linkName :: String, kind :: Kind, child :: String, childFrame :: String
  , parent :: String, parentFrame :: String, initial :: Double
  , minimumTravel :: Maybe Double, maximumTravel :: Maybe Double
  } deriving (Eq,Show)

data MotionLine = Moving Link | Drive String Double Double Int
                | World Link V3 V3
                | Couple String String Double Double
                | Resist String String V3 | AllowContact String String
                deriving (Eq,Show)

type Poses = M.Map String Aff
type Values = M.Map String Double
type Edge = (String,String,Values -> Aff)

data Mechanism = Mechanism
  { tolerance :: Tolerance, joints :: [Link], driven :: Link, driveRange :: (Double,Double,Int)
  , contacts :: [(String,String)], forces :: [(String,V3,V3)]
  , lockEvidence :: Double -> Maybe String
  , evaluate :: Values -> (Poses,[Double]) }

data Sample = Sample
  { drivePosition :: Double, positions :: Poses, coordinates :: Values
  , ratios :: Values, linearRates :: M.Map String V3, angularRates :: M.Map String V3
  , effort :: Double, exceeded :: [String]
  } deriving Show

radians, degrees :: Kind -> Double -> Double
radians Hinge a = a*pi/180
radians Slide a = a
degrees Hinge a = a*180/pi
degrees Slide a = a

inverse :: Aff -> Aff
inverse (r,t) = let rt = matTranspose r in (rt, vneg (mApply rt t))

-- Traverse each edge once. An edge with both ends placed is a loop
-- equation even when its two ends belong to different fixed roots.
forest :: Poses -> [Edge] -> Either String (Values -> (Poses,[(Aff,Aff)]))
forest roots edges = do
  run <- go roots edges
  pure (\q -> run q roots)
  where
    go _ [] = Right (\_ ps -> (ps,[]))
    go seen pending = case partition reached pending of
      ([],_) -> Left "motion: a component has no fixed root"
      ((a,b,relative):more,rest)
        | M.member a seen && M.member b seen -> do
            next <- go seen (more++rest)
            pure $ \q ps -> let (placed,rs) = next q ps in
              (placed,(affCompose (ps M.! a) (relative q),ps M.! b):rs)
        | otherwise -> do
            let (u,v,f) = if M.member a seen then (a,b,relative) else (b,a,inverse . relative)
            next <- go (M.insert v (matIdentity,(0,0,0)) seen) (more++rest)
            pure $ \q ps -> next q (M.insert v (affCompose (ps M.! u) (f q)) ps)
      where reached (a,b,_) = M.member a seen || M.member b seen

prepare :: Tolerance -> [(String,Shape)] -> [Constraint] -> [MotionLine] -> Either String Mechanism
prepare tol shapes fixed linesIn = do
  unless (null [() | World {} <- linesIn]) (Left "world joints require a .kinematics file")
  prepareWith [] tol shapes fixed linesIn

-- Unlock one coordinate, preserving hinge gap or slide roll.
prepareStudy :: Tolerance -> [(String,Shape)] -> [Constraint] -> [MotionLine] -> Either String Mechanism
prepareStudy tol shapes fixed declarations = do
  let matches j (Mate _ a fa b fb _ _) =
        (a,fa,b,fb) == (child j,childFrame j,parent j,parentFrame j)
      matches _ _ = False
      moving = [j | Moving j <- declarations]
      owners c = filter (\j -> matches j c) moving
  offsets <- sequence [case filter (matches j) fixed of
    [Mate _ _ _ _ _ roll gap] -> Right (linkName j,if kind j == Hinge then gap else roll)
    _ -> Left ("expected one matching mate for " ++ linkName j) | j <- moving]
  when (any ((>1) . length . owners) fixed) (Left "multiple joints replace one mate")
  prepareWith offsets tol shapes (filter (null . owners) fixed) declarations

prepareWith :: [(String,Double)] -> Tolerance -> [(String,Shape)] -> [Constraint] -> [MotionLine] -> Either String Mechanism
prepareWith offsets tol shapes fixed linesIn = do
  unless (all (\v -> finite v && v > 0) [tolPosition tol,tolRotation tol])
    (Left "motion: positive, finite closure tolerances required")
  let worlds = [(j,axis,pivot) | World j axis pivot <- linesIn]
      links = [j | Moving j <- linesIn] ++ [j | (j,_,_) <- worlds]
      worldParts = [child j | (j,_,_) <- worlds]
      couplings = [(x,y,k,b) | Couple x y k b <- linesIn]
      names = map linkName links
      part n = maybe (Left ("motion: unknown part " ++ n)) Right (lookup n shapes)
      frame n ref = part n >>= frameOf ref
      validPair a b = do
        _ <- part a
        _ <- part b
        when (a == b) (Left ("motion: self connection on " ++ a))
      allowed = [(a,b) | AllowContact a b <- linesIn]
      placements = [(n,(rodMat rz (0,0,1) `matMul` rodMat ry (0,1,0) `matMul` rodMat rx (1,0,0),t))
              | Fixed _ n t (rx,ry,rz) <- fixed]
      roots = [(n,p) | (n,p) <- placements, not (elem n worldParts)] ++ [("",(matIdentity,(0,0,0))) | not (null worlds)]
      edge a fa b fb transform = do
        validPair a b
        ca <- frame a fa
        pb <- frame b fb
        pure (b,a,transform (matingPose pb ca))
      moving j = do
        unless (all finite (initial j : [v | Just v <- [minimumTravel j,maximumTravel j]]))
          (Left ("motion: nonfinite coordinate for " ++ linkName j))
        when (maybe False id ((>) <$> minimumTravel j <*> maximumTravel j))
          (Left ("motion: min exceeds max for " ++ linkName j))
        let constant = maybe 0 id (lookup (linkName j) offsets)
        case [(v,p) | (w,v,p) <- worlds, w == j] of
          [(v,p)] -> do
            unless (finite (vlen v) && vlen v > 0 && finite (vlen p))
              (Left "world joint needs a finite nonzero axis and finite pivot")
            start <- maybe (Left ("world joint requires fixed " ++ child j)) Right (lookup (child j) placements)
            let axis = scale3 (1 / vlen v) v
                transform q = let x = q M.! linkName j
                                  r = rodMat x axis
                              in affCompose (case kind j of
                                   Slide -> (matIdentity,scale3 x axis)
                                   Hinge -> (r,vsub p (mApply r p))) start
            pure ("",child j,transform)
          _ -> edge (child j) (childFrame j) (parent j) (parentFrame j) $ \pose q ->
            case kind j of
              Hinge -> pose (q M.! linkName j) constant
              Slide -> pose constant (q M.! linkName j)
  when (length worldParts /= length (nub worldParts)) (Left "duplicate world joint on a part")
  equations <- sequence [case ([j | j <- links,linkName j == x],[j | j <- links,linkName j == y]) of
    ([src],[dst]) | x /= y && k /= 0 && finite k && finite b ->
      let scale = if kind dst == Slide then tolPosition tol else tolRotation tol
      in Right (\q -> (radians (kind dst) (q M.! y - b) - k * radians (kind src) (q M.! x)) / scale)
    _ -> Left ("invalid coupling " ++ x ++ " -> " ++ y) | (x,y,k,b) <- couplings]
  let followers = [y | (_,y,_,_) <- couplings]
  when (length followers /= length (nub followers)) (Left "duplicate coupling target")
  unless (length names == length (nub names) && length links <= 64)
    (Left "motion: use unique joint names and at most 64 moving joints")
  (driver,lo,hi,n) <- case [(j,a,b,k) | Drive j a b k <- linesIn] of
    [(j,a,b,k)] | k >= 1 && k <= 10000 && a /= b && all finite [a,b] -> Right (j,a,b,k)
    _ -> Left "motion: specify one drive with distinct endpoints and steps=1..10000"
  motor <- case filter ((==driver) . linkName) links of
    [j] -> Right j
    _ -> Left ("motion: drive must name a moving joint, got " ++ driver)
  mapM_ (part . fst) placements
  when (length placements /= M.size (M.fromList placements)) (Left "motion: duplicate fixed part")
  mapM_ (uncurry validPair) allowed
  loads <- sequence [do
    let (fx,fy,fz) = f
    unless (all finite [fx,fy,fz]) (Left ("motion: nonfinite resist force on " ++ a))
    p <- frame a ref
    pure (a,frameOrigin p,f)
    | Resist a ref f <- linesIn]
  rigid <- sequence [edge a fa b fb (\pose _ -> pose roll gap) | Mate _ a fa b fb roll gap <- fixed]
  mobile <- mapM moving links
  let edges = rigid++mobile
  unless (all (\(a,_) -> a `elem` map fst roots || any (\(u,v,_) -> a==u || a==v) edges) shapes)
    (Left "motion: every part needs a fixed placement or a connection")
  run <- forest (M.fromList roots) edges
  let vec (a,b,c) = [a,b,c]
      difference ((r,t),(s,u)) =
        map (/tolPosition tol) (vec (vsub t u)) ++
        map (/tolRotation tol) (concat (zipWith (\a b -> vec (vsub a b)) (vec r) (vec s)))
      residual q = let (ps,es) = run q in (M.delete "" ps,concatMap difference es ++ map ($ q) equations)
  -- A failure to converge is not a lock-up. A two-link chain between
  -- known pivots can independently prove an impossible pose by the
  -- triangle inequality. Only ground and the driven body are known here.
  pins <- sequence [do
    cp <- frame (child j) (childFrame j)
    pp <- frame (parent j) (parentFrame j)
    pure (linkName j, [(child j,cp),(parent j,pp)])
    | j <- links, kind j == Hinge, parent j /= ""]
  driveEdge <- moving motor
  let reach value =
        let (a,b,relative) = driveEdge
            fixedPoses = M.fromList roots
            pose = relative (M.singleton driver value)
            known = case (M.lookup a fixedPoses,M.lookup b fixedPoses) of
              (Just u,Nothing) -> M.insert b (affCompose u pose) fixedPoses
              (Nothing,Just v) -> M.insert a (affCompose v (inverse pose)) fixedPoses
              _ -> fixedPoses
            -- Chains from a floating pivot through either adjacent part
            -- to a pivot already located by a fixed or driven body.
            -- The floating pin moves on a circle about its known axis.
            -- Opposed normals reverse the axial offset on the other part.
            -- Comparing the two circle centres also handles stacked links.
            axis f = mApply (frameBasis f) (0,0,1)
            ends body pivot =
              [(name,radius,affApply world centre)
              | (name,refs) <- pins, Just local <- [lookup body refs]
              , (owner,pin) <- refs, owner /= body, Just world <- [M.lookup owner known]
              , let arm = vsub (frameOrigin pivot) (frameOrigin local)
                    height = dot3 arm (axis local)
                    centre = vsub (frameOrigin pin) (scale3 height (axis pin))
                    radius = vlen (cross arm (axis local))]
            proofs =
              [(mid,x,y,d,r+s,abs (r-s)) | (mid,[(u,p),(v,q)]) <- pins,
                M.notMember u known, M.notMember v known,
                (x,r,t) <- ends u p, (y,s,w) <- ends v q, x /= y,
                let d = vlen (vsub t w)
                    slack = 8*(tolPosition tol + (r+s)*tolRotation tol)
                , d > r+s+slack || d < abs (r-s)-slack]
        in case proofs of
          (mid,x,y,d,longest,shortest):_ -> Just ("lock-up at " ++ mid ++ ": distance " ++ x ++ " to " ++ y
            ++ " is " ++ show d ++ " mm, outside reach " ++ show shortest ++ ".." ++ show longest ++ " mm")
          [] -> Nothing
  pure (Mechanism tol links motor (lo,hi,n) allowed loads (if any ((/=0) . snd) offsets then const Nothing else reach) residual)

-- | For static consumers, replace moving joints by mates at the first
-- driven pose. Preserve the ordinary frame convention and rigid checker.
initialMates :: Mechanism -> Either String [Constraint]
initialMates m = do
  first <- firstPose m
  let freeze j = let v = first M.! linkName j
                     (roll,gap) = case kind j of Hinge -> (v,0); Slide -> (0,v)
                 in Mate ("motion " ++ linkName j) (child j) (childFrame j) (parent j) (parentFrame j) roll gap
  pure (map freeze (joints m))

-- | Joint coordinates at the first driven pose, from closing the loops
-- alone. A static consumer needs no velocity, so a start on a toggle, where
-- the tangent is singular, is still a pose it can use.
firstPose :: Mechanism -> Either String Values
firstPose m =
  let (lo,_,_) = driveRange m
      motor = driven m
      passive = filter (/=motor) (joints m)
      values xs = M.fromList [(linkName j,degrees (kind j) x) | (j,x) <- zip (motor:passive) (radians (kind motor) lo:xs)]
  in case closeLoop (snd . evaluate m . values) (map (\j -> radians (kind j) (initial j)) passive) of
       Left why -> Left ("motion: step 0 at " ++ show lo ++ ": " ++ why)
       Right xs -> Right (values xs)

-- | A failed step ends the stream, preserving all successful samples.
sweep :: Mechanism -> [Either String Sample]
sweep m = go 0 (map (\j -> radians (kind j) (initial j)) passive)
  where
    motor = driven m
    passive = filter (/=motor) (joints m)
    (lo,hi,count) = driveRange m
    values a xs = M.fromList [(linkName j,degrees (kind j) x) | (j,x) <- zip (motor:passive) (a:xs)]
    residual a xs = snd (evaluate m (values a xs))
    go i seed
      | i > count = []
      | otherwise =
          let pos = lo+(hi-lo)*fromIntegral i/fromIntegral count
              a = radians (kind motor) pos
              step = radians (kind motor) ((hi-lo)/fromIntegral count)
          in case do
            xs <- closeLoop (residual a) seed
            vs <- tangent residual a xs
            let q = values a xs
                poses = fst (evaluate m q)
                offset dt = fst (evaluate m (values (a+dt) (zipWith (\x v -> x+dt*v) xs vs)))
                h = 1e-5 / max 1 (maximum (1:map abs vs))
                plus = offset h
                minus = offset (-h)
                speed name point = scale3 (0.5/h) (vsub (affApply (plus M.! name) point) (affApply (minus M.! name) point))
                omega name (r,_) =
                  let rot ps = matTranspose (fst (ps M.! name))
                      axes (x,y,z) = [x,y,z]
                      diff = zipWith (\p n -> scale3 (0.5/h) (vsub p n)) (axes (rot plus)) (axes (rot minus))
                  in scale3 0.5 (foldl vadd (0,0,0) (zipWith cross (axes (matTranspose r)) diff))
                work = negate (sum [dot3 f (speed part p) | (part,p,f) <- forces m])
                load = case kind motor of Hinge -> work/1000; Slide -> work
                outside j =
                  let v = q M.! linkName j
                      eps = case kind j of
                        Hinge -> degrees Hinge (tolRotation (tolerance m))
                        Slide -> tolPosition (tolerance m)
                  in maybe False (>v+eps) (minimumTravel j) || maybe False (<v-eps) (maximumTravel j)
                velocities = M.mapWithKey (\name _ -> speed name (0,0,0)) poses
                rates = M.fromList (zip (map linkName (motor:passive)) (1:vs))
            unless (finite load && all finite (M.elems q ++ vs))
              (Left "nonfinite drive effort, joint coordinate or velocity")
            pure (Sample pos poses q rates velocities (M.mapWithKey omega poses) load (map linkName (filter outside (joints m))),
                  zipWith (\x v -> x+step*v) xs vs)
          of
            Left why -> [Left ("motion: step " ++ show i ++ " at " ++ show pos ++ ": " ++ why)]
            Right (sample,next) -> Right sample : go (i+1) next
