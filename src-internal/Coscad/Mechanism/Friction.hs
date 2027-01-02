-- | Friction, binding and play in a study, worked from ranges.
--
-- A study supplies a normal load directly or through a preload calculation and
-- this module multiplies it by a friction coefficient and carries the drag to the
-- driver through the joint ratios the sweep already has. The coefficient is a
-- range, low to high, so every answer is a range and every check has three
-- outcomes: PASS when it holds at both ends, FAIL when it holds at neither, and
-- INDETERMINATE when the range straddles the limit.
--
-- The ranges in 'estimates' are starting values from published figures for
-- moulded and printed plastics, widened. They are not measurements of any
-- printer here. A study replaces them with a `friction-table FILE.json` of
-- measured entries keyed the same way (pair, lay); nothing else changes.
module Coscad.Mechanism.Friction
  ( Entry (..), Request (..), Pose (..), FitBand (..)
  , isRequest, readRequest, estimates, readTable, assess
  ) where

import Coscad.Json
import Coscad.Validate (finite, readFinite)
import Data.Char (toLower)
import Data.List (intercalate, isPrefixOf, nub, partition, sort, stripPrefix)
import qualified Data.Map.Strict as M

type Range = (Double,Double)

-- | One row of the friction table. `lay` says how the sliding runs against the
-- printed layer lines of the rougher face: along them, across them, or any.
data Entry = Entry
  { ePair :: String, eLay :: String, eStatic :: Range, eKinetic :: Range
  , eBasis :: String    -- "estimate" or "measured"
  , eSource :: String
  } deriving (Eq,Show)

published :: String
published = "published ranges for moulded and printed parts, widened; not measured on these printers"

-- | The built-in estimates. Sliding across layer lines is given a higher range
-- than along them, because the ridges of one face ride over those of the other.
estimates :: [Entry]
estimates =
  [ row "pla-pla"    "along"  (0.20,0.45) (0.15,0.40)
  , row "pla-pla"    "across" (0.30,0.65) (0.25,0.55)
  , row "petg-petg"  "along"  (0.25,0.50) (0.20,0.40)
  , row "petg-petg"  "across" (0.35,0.70) (0.25,0.60)
  , row "petg-pla"   "along"  (0.20,0.45) (0.15,0.40)
  , row "petg-pla"   "across" (0.30,0.65) (0.25,0.55)
  , row "pla-steel"  "along"  (0.20,0.40) (0.15,0.35)
  , row "pla-steel"  "across" (0.25,0.50) (0.20,0.45)
  , row "petg-steel" "along"  (0.20,0.40) (0.15,0.35)
  , row "petg-steel" "across" (0.25,0.50) (0.20,0.45)
  -- A soft face conforms to the ridges, so the lay matters little; the range is
  -- wide because the coefficient of an elastomer changes with pressure.
  , row "pla-tpu"    "any"    (0.60,1.50) (0.50,1.20)
  , row "petg-tpu"   "any"    (0.60,1.50) (0.50,1.20)
  , row "steel-tpu"  "any"    (0.60,1.50) (0.50,1.20)
  ]
  where row p l s k = Entry p l s k "estimate" published

-- | `petg-PLA` and `pla-petg` are the same pair.
pairKey :: String -> String
pairKey = intercalate "-" . sort . splitOn '-' . map toLower
  where splitOn c s = case break (== c) s of
          (a,_:rest) -> a : splitOn c rest
          (a,[]) -> [a]

-- | A calibration file: `{"schema": "coscad.friction/1", "entries": [{"pair", "lay",
-- "static": [lo, hi], "kinetic": [lo, hi], "source"}]}`. Its entries are measured.
readTable :: String -> Either String [Entry]
readTable text = do
  doc <- decode text
  if (lookupKey "schema" doc >>= asString) /= Just "coscad.friction/1"
    then Left "expected schema coscad.friction/1" else Right ()
  rows <- maybe (Left "expected an entries array") Right (lookupKey "entries" doc >>= asArray)
  mapM entry rows
  where
    entry v = do
      pair <- text' "pair" v
      lay <- text' "lay" v
      if lay `elem` lays then Right () else Left ("lay must be one of " ++ unwords lays)
      s <- range "static" v
      k <- range "kinetic" v
      Right (Entry (pairKey pair) lay s k "measured" (maybe "" id (lookupKey "source" v >>= asString)))
    text' k v = maybe (Left ("entry needs \"" ++ k ++ "\"")) Right (lookupKey k v >>= asString)
    range k v = case lookupKey k v >>= asArray >>= mapM asNumber of
      Just [lo,hi] | lo > 0 && lo <= hi -> Right (lo,hi)
      _ -> Left ("entry needs \"" ++ k ++ "\": [low, high] with 0 < low <= high")

lays :: [String]
lays = ["along","across","any"]

-- | The row for a pair and lay. A measured row wins over an estimate. A lay with
-- no row of its own falls back to the pair's `any` row, and `any` asked of a pair
-- that has only `along` and `across` takes the span of both.
find :: [Entry] -> String -> String -> Either String Entry
find table pair0 lay =
  case chosen of
    e:_ -> Right e
    [] -> Left ("no friction entry for " ++ pair ++ " " ++ lay ++ "; known pairs: " ++ unwords (nub (map ePair table)))
  where
    pair = pairKey pair0
    rows = [e | e <- table, ePair e == pair]
    pick l = [e | b <- ["measured","estimate"], e <- rows, eLay e == l, eBasis e == b]
    only b l = [e | e <- rows, eLay e == l, eBasis e == b]
    -- A measurement always wins over an estimate: a measured `any` row answers a
    -- direction that has only an estimate, and measured directions answer `any`
    -- before an estimated `any` row does.
    chosen
      | lay == "any" = only "measured" "any"
          ++ [spanned | any ((== "measured") . eBasis) directions]
          ++ only "estimate" "any" ++ [spanned | not (null directions)]
      | otherwise = only "measured" lay ++ only "measured" "any" ++ only "estimate" lay ++ only "estimate" "any"
    -- Resolve calibration precedence before combining the two directions.
    directions = concatMap (take 1 . pick) ["along","across"]
    spanned = Entry pair "any" (span' eStatic directions) (span' eKinetic directions)
        (if all ((== "measured") . eBasis) directions then "measured" else "estimate")
        (intercalate "; " (nub (map eSource directions)))
    span' f es = (minimum (map (fst . f) es), maximum (map (snd . f) es))

data Normal = Declared Double | FromPreload String deriving (Eq,Show)

-- Travel is measured at the actuator. A flexible mate is a member in the
-- actuator's load path (a screw, a seal's counterface): it carries the same
-- force and shares the travel in series, including during the approach to the
-- second stiffness regime. It is not a support met only at seating; fold that
-- one's compliance into the loaded stiffness.
data Spring = Spring
  { travel :: Double, takeup :: Double, freeK :: Double, loadedK :: Double
  , mateK :: Maybe Double, retained :: Double
  } deriving (Eq,Show)

solvePreload :: String -> Spring -> Either String (Double,JValue)
solvePreload name spring = do
  let series k = case mateK spring of
        Nothing -> k
        Just m -> min k m / (1 + min k m / max k m)
      seated = takeup spring * freeK spring
      threshold = takeup spring + maybe 0 (seated /) (mateK spring)
      x = max 0 (travel spring)
      before = min x threshold * series (freeK spring)
      extra = max 0 (x - threshold) * series (loadedK spring)
      initial = before + extra
      force = initial * retained spring
      -- What presses on the support met at seating. The take-up load only bends
      -- the member, so friction at that support takes this and not `force`.
      contact = extra * retained spring
  if all finite [threshold,initial,force] then
    Right (contact,JObject
      [ ("name",JString name), ("travel_mm",JNumber (travel spring))
      , ("takeup_mm",JNumber (takeup spring)), ("contact_at_mm",JNumber threshold)
      , ("free_n_per_mm",JNumber (freeK spring)), ("stiffness_n_per_mm",JNumber (loadedK spring))
      , ("mate_n_per_mm",maybe JNull JNumber (mateK spring))
      , ("takeup_n",JNumber before), ("additional_n",JNumber extra)
      , ("initial_n",JNumber initial), ("retained",JNumber (retained spring)), ("force_n",JNumber force)
      , ("contact_n",JNumber contact)
      , ("basis",JString "Prescribed travel and stiffness. Retained fraction is assumed. Force acts along the prescribed travel. contact_n is the part after seating, the normal load a friction line takes.") ])
    else Left ("preload " ++ name ++ ": force or travel exceeds numeric range")

-- | A line of an `.analysis` file that this module answers.
data Request
  = Table FilePath
  | Preload String Spring
  | Friction String String String Normal (Maybe Double)  -- joint, pair, lay, normal N, radius mm
  | Available Double                                     -- what the drive can supply
  | Return String Double                                 -- joint, restoring force
  | Guide String String String Double Double (Maybe Double) -- name, pair, lay, length, arm, gap
  | Play String Double [String]                          -- name, limit, chain of parts
  deriving (Eq,Show)

isRequest :: [String] -> Bool
isRequest row = take 1 row `elem` map (: []) ["friction-table","preload","friction","available","return","guide","play"]

readRequest :: [String] -> Either String Request
readRequest row = case row of
  ["friction-table",file] -> Right (Table file)
  "preload":name:rest -> do
    (opts,extra) <- options ["interference","closure","takeup","free","stiffness","mate","retained"] rest
    if null extra then Right () else Left usage
    k <- need "stiffness" opts
    let mate = lookup "mate" opts
        fraction = maybe 1 id (lookup "retained" opts)
    if k <= 0 || maybe False (<= 0) mate || fraction < 0 || fraction > 1
      then Left "preload: stiffness and mate must be positive, retained must be in [0,1]" else Right ()
    case (lookup "interference" opts,lookup "closure" opts,lookup "takeup" opts,lookup "free" opts) of
      (Just x,Nothing,Nothing,Nothing) -> Right (Preload name (Spring x 0 0 k mate fraction))
      (Nothing,Just x,Just gap,Just f) | gap >= 0 && f >= 0 ->
        Right (Preload name (Spring x gap f k mate fraction))
      _ -> Left "preload: supply interference=MM or closure=MM with nonnegative takeup=MM and free=N_PER_MM"
  "friction":joint:pair:lay:rest -> do
    let (refs,values) = partition (isPrefixOf "preload=") rest
    (opts,extra) <- options ["normal","radius"] values
    if null extra then Right () else Left usage
    checkLay lay
    normal <- case (lookup "normal" opts,refs) of
      (Just n,[]) | n >= 0 -> Right (Declared n)
      (Nothing,[ref]) | Just name <- stripPrefix "preload=" ref, not (null name) -> Right (FromPreload name)
      _ -> Left "friction: supply one nonnegative normal=N or preload=NAME"
    r <- optional "radius" opts
    if maybe False (<= 0) r then Left "friction: radius must be positive" else Right ()
    Right (Friction joint (pairKey pair) lay normal r)
  ["available",x] -> Available <$> positive "available" x
  ["return",joint,x] -> Return joint <$> positive "return" x
  "guide":name:pair:lay:rest -> do
    (opts,extra) <- options ["length","arm","gap"] rest
    if null extra then Right () else Left usage
    checkLay lay
    l <- need "length" opts
    a <- need "arm" opts
    g <- optional "gap" opts
    if l <= 0 || a < 0 || maybe False (< 0) g then Left "guide: length must be positive, arm and gap not negative" else Right ()
    Right (Guide name (pairKey pair) lay l a g)
  "play":name:rest -> do
    (opts,chain) <- options ["limit"] rest
    limit <- need "limit" opts
    if limit < 0 || length chain < 2 || length (nub chain) /= length chain
      then Left "play: expected limit=MM and a chain of two or more distinct parts" else Right ()
    Right (Play name limit chain)
  _ -> Left usage
  where
    checkLay lay = if lay `elem` lays then Right () else Left ("lay must be one of " ++ unwords lays)
    positive what x = case readFinite x of
      Just v | v > 0 -> Right v
      _ -> Left (what ++ ": expected a positive number, got " ++ x)
    need k opts = maybe (Left (k ++ "= is required")) Right (lookup k opts)
    optional k opts = Right (lookup k opts)
    options allowed = go [] []
      where
        go os ps [] = Right (reverse os, reverse ps)
        go os ps (t:ts) = case break (== '=') t of
          (k,'=':x) | k `elem` allowed, k `notElem` map fst os ->
            maybe (Left ("invalid number in " ++ t)) (\v -> go ((k,v):os) ps ts) (readFinite x)
          (_,'=':_) -> Left ("unexpected " ++ t)
          _ -> go os (t:ps) ts

usage :: String
usage = "expected one of: preload NAME interference=MM stiffness=N_PER_MM | friction JOINT PAIR LAY (normal=N | preload=NAME) [radius=MM] | available EFFORT | return JOINT FORCE"
  ++ " | guide NAME PAIR LAY length=MM arm=MM [gap=MM] | play NAME limit=MM PART PART ... | friction-table FILE.json"

-- | One sampled pose: where the drive is, the effort the declared loads ask of it
-- (N m for a hinge drive, N for a slide), and each joint's rate per unit of drive
-- (radians or mm, per radian or mm).
data Pose = Pose { poseDrive :: Double, poseEffort :: Double, poseRates :: M.Map String Double }

-- | A declared fit, as `play` needs it: parts, intent, basis and the clearance band.
data FitBand = FitBand String String String String Range

status :: Bool -> Bool -> String
status pass fails | pass = "PASS" | fails = "FAIL" | otherwise = "INDETERMINATE"

pair2 :: Range -> JValue
pair2 (a,b) = JArray [JNumber a, JNumber b]

-- | Work every request. The mechanism is absent for a static fit study, where
-- only `preload`, `guide` and `play` mean anything. Answers whether all checks passed, the
-- report field, and the first check that did not pass, for the error line.
assess :: [Entry] -> Maybe ([(String,Bool)],String,Double,[Pose]) -> [FitBand] -> [Request]
       -> Either String (Bool,[(String,JValue)],Maybe String)
assess table motion fits requests = do
  let springs = [(name,spring) | Preload name spring <- requests]
  if length springs /= M.size (M.fromList springs) then Left "duplicate preload name" else Right ()
  solved <- mapM (uncurry solvePreload) springs
  let forces = M.fromList (zip (map fst springs) (map fst solved))
      preloadFields = [("preloads",JArray (map snd solved)) | not (null solved)]
  drags <- mapM (drag forces) [r | r@(Friction {}) <- requests]
  checks <- mapM (check drags) [r | r <- requests, isCheck r]
  let failing = [name ++ " is " ++ s ++ ": " ++ why | (name,s,why,_) <- checks, s /= "PASS"]
      field = JObject $
        [ ("joints", JArray [j | (_,_,_,j) <- drags]) | not (null drags) ]
        ++ concat [ driveFields drags m | Just m <- [motion], not (null drags) ]
        ++ [ ("checks", JArray [j | (_,_,_,j) <- checks]) | not (null checks) ]
        ++ [ ("limitations", JArray (map JString
              [ "Normal loads are constant throughout the sweep, supplied directly or by a preload study."
              , "Coefficients marked estimate are starting ranges, not measurements of this printer or material."
              , "Friction is Coulomb: no dependence on speed, pressure, temperature, wear or lubricant." ])) ]
  pure (null failing, preloadFields ++ [("friction",field) | not (null drags && null checks)], case failing of
    why:_ -> Just why
    [] -> Nothing)
  where
    isCheck r = case r of { Available {} -> True; Return {} -> True; Guide {} -> True; Play {} -> True; _ -> False }
    moving what = maybe (Left (what ++ " needs a motion study (mechanism FILE.kinematics)")) Right motion

    -- (joint, static drag, kinetic drag, report row); drag in N for a slide, N mm for a hinge.
    drag forces (Friction joint pair lay source radius) = do
      normal <- case source of
        Declared n -> Right n
        FromPreload key -> maybe (Left ("friction: unknown preload " ++ key)) Right (M.lookup key forces)
      (joints,_,_,_) <- moving "friction"
      hinge <- maybe (Left ("friction: unknown joint " ++ joint)) Right (lookup joint joints)
      arm <- case (hinge,radius) of
        (True,Just r) -> Right r
        (True,Nothing) -> Left ("friction: hinge " ++ joint ++ " needs radius=MM, where the load bears")
        (False,Nothing) -> Right 1
        (False,Just _) -> Left ("friction: slide " ++ joint ++ " takes no radius")
      e <- find table pair lay
      let times (lo,hi) = (lo*normal*arm, hi*normal*arm)
          s = times (eStatic e)
          k = times (eKinetic e)
      pure (joint,s,k,JObject $
        [ ("joint",JString joint),("pair",JString (ePair e)),("lay",JString (eLay e)),("normal_n",JNumber normal) ]
        ++ [ ("preload",JString key) | FromPreload key <- [source] ]
        ++ [ ("radius_mm",JNumber r) | Just r <- [radius] ]
        ++ [ ("static",pair2 (eStatic e)),("kinetic",pair2 (eKinetic e))
           , ("static_drag",pair2 s),("kinetic_drag",pair2 k),("drag_unit",JString (if hinge then "N mm" else "N"))
           , ("basis",JString (eBasis e)),("source",JString (eSource e)) ])
    drag _ _ = Left usage

    -- Drag of every joint carried to one joint by virtual work: each joint moves
    -- |rate| for a unit of drive, so its drag costs drag * |rate| there.
    carried pick drags pose = foldr add (0,0) [ (lo*r,hi*r) | d@(joint,_,_,_) <- drags
                                              , let (lo,hi) = pick d, let r = abs (M.findWithDefault 0 joint (poseRates pose)) ]
      where add (a,b) (c,d) = (a+c,b+d)
    static (_,s,_,_) = s
    kinetic (_,_,k,_) = k
    -- N mm per radian is N m / 1000; a slide's N mm per mm is N.
    unitScale hinge = if hinge then 1/1000 else 1
    unitName hinge = if hinge then "N m" else "N"
    driverHinge (joints,driver,_,_) = maybe False id (lookup driver joints)

    -- What the drive must supply in the direction of travel: the declared loads,
    -- which may help, plus the drag, which never does.
    demand drags m@(_,_,direction,poses) =
      let k = unitScale (driverHinge m)
          at pick pose = let (lo,hi) = carried pick drags pose
                             base = direction * poseEffort pose
                         in (max 0 (base + k*lo), max 0 (base + k*hi))
          peak pick = (maximum (0 : map (fst . at pick) poses), maximum (0 : map (snd . at pick) poses))
      in (peak kinetic, peak static)

    driveFields drags m =
      let (sliding,breakaway) = demand drags m
      in [ ("drive_effort", JObject [ ("unit",JString (unitName (driverHinge m)))
                                    , ("sliding",pair2 sliding),("breakaway",pair2 breakaway) ]) ]

    basisOf drags = if null drags then JNull else
      JString (if all (\(_,_,_,j) -> lookupKey "basis" j == Just (JString "measured")) drags then "measured" else "estimate")

    check drags (Available have) = do
      m <- moving "available"
      if null drags then Left "available needs at least one friction line" else Right ()
      -- The drive must both start and keep moving. Measured ranges can cross.
      let ((slideLo,slideHi),(startLo,startHi)) = demand drags m
          lo = max slideLo startLo
          hi = max slideHi startHi
          unit = unitName (driverHinge m)
          s = status (have >= hi) (have < lo)
          why = "the drive supplies " ++ show have ++ " " ++ unit ++ " and needs " ++ show lo ++ " to " ++ show hi
      pure ("available",s,why,JObject
        [ ("check",JString "available"),("status",JString s),("available",JNumber have)
        , ("required",pair2 (lo,hi)),("unit",JString unit),("basis",basisOf drags) ])
    check drags (Return joint force) = do
      (joints,_,_,poses) <- moving "return"
      hinge <- maybe (Left ("return: unknown joint " ++ joint)) Right (lookup joint joints)
      if null drags then Left "return needs at least one friction line" else Right ()
      let k = unitScale hinge
          rate pose = abs (M.findWithDefault 0 joint (poseRates pose))
          stuck = [poseDrive p | p <- poses, rate p < 1e-9]
          holds = [ (k*a0/rate p, k*b0/rate p, poseDrive p) | p <- poses, rate p >= 1e-9, let (a0,b0) = carried static drags p ]
          lo = maximum (0 : [a | (a,_,_) <- holds])
          hi = maximum (0 : [b | (_,b,_) <- holds])
          unit = unitName hinge
          s = if null stuck then status (force > hi) (force <= lo) else "FAIL"
          why = case stuck of
            x:_ -> joint ++ " cannot move the chain at drive " ++ show x
            [] -> show force ++ " " ++ unit ++ " at " ++ joint ++ " against static friction of " ++ show lo ++ " to " ++ show hi
      pure ("return " ++ joint,s,why,JObject
        [ ("check",JString "return"),("joint",JString joint),("status",JString s),("force",JNumber force)
        , ("static_friction",pair2 (lo,hi)),("unit",JString unit),("basis",basisOf drags)
        , ("note",JString "Declared loads are not included: this compares the restoring force with friction alone.") ])
    -- A slide pushed at a distance `arm` from its axis tilts until two opposite
    -- edges of the guide bear. The push is P; moments give each edge a normal of
    -- P * arm / length, and the two drags 2 * mu * P * arm / length. The slide
    -- stays stuck whatever P is once that reaches P: arm >= length / (2 mu).
    check _ (Guide name pair lay len arm gap) = do
      e <- find table pair lay
      let (lo,hi) = eStatic e
          safe = len / (2*hi)
          jams = len / (2*lo)
          s = status (arm < safe) (arm >= jams)
          why = "pushed " ++ show arm ++ " mm off its axis; it binds somewhere between " ++ show safe ++ " and " ++ show jams ++ " mm"
      pure ("guide " ++ name,s,why,JObject $
        [ ("check",JString "guide"),("name",JString name),("status",JString s),("pair",JString (ePair e)),("lay",JString (eLay e))
        , ("length_mm",JNumber len),("arm_mm",JNumber arm),("binding_arm_mm",pair2 (safe,jams)) ]
        ++ [ ("gap_mm",JNumber g) | Just g <- [gap] ]
        ++ [ ("tilt_deg",JNumber (atan (g/len) * 180/pi)) | Just g <- [gap] ]
        ++ [ ("basis",JString (eBasis e)),("source",JString (eSource e)) ])
    -- Lost motion through a chain of fits: each sliding fit can be taken up by its
    -- whole clearance across the feature, which is twice a radial figure.
    check _ (Play name limit chain) = do
      bands <- mapM band (zip chain (drop 1 chain))
      let lo = sum (map fst bands)
          hi = sum (map snd bands)
          rss = sqrt (sum [b*b | (_,b) <- bands])
          s = status (hi <= limit) (lo > limit)
          why = "play of " ++ show lo ++ " to " ++ show hi ++ " mm against a limit of " ++ show limit
      pure ("play " ++ name,s,why,JObject
        [ ("check",JString "play"),("name",JString name),("status",JString s),("chain",JArray (map JString chain))
        , ("limit_mm",JNumber limit),("worst_case_mm",pair2 (lo,hi)),("root_sum_square_mm",JNumber rss)
        , ("basis",JString "declared fits") ])
    check _ _ = Left usage

    band (a,b) = case [f | f@(FitBand x y _ _ _) <- fits, (x,y) == (a,b) || (x,y) == (b,a)] of
      [] -> Left ("play: no fit is declared between " ++ a ++ " and " ++ b)
      [FitBand _ _ intent basis (lo,hi)]
        | intent /= "sliding" -> Right (0,0)
        | otherwise -> let k = if basis == "radial" then 2 else 1 in Right (k * max 0 lo, k * max 0 hi)
      _ -> Left ("play: multiple fits between " ++ a ++ " and " ++ b ++ ". Declare one fit for this pair.")
