{-# LANGUAGE PatternSynonyms #-}

-- | The .assemble subsystem: recursive part references with print
-- counts, orientation declarations, and hints; design-stage outputs
-- (assembled view, packed plate, per-variant scads, manifest).
module Coscad.Assemble
  ( AsmResult (..)
  , FastDecl (..)
  , defaultMaxZ
  , asmFailure
  , loadAssembleFile
  , loadAssembly
  , mechanismFrom, hasMotion, parseMotionLines, selection, sourceFields
  , loadAssemblyText
  , loadAssemblyWith
  , nextManifestPath
  , nextSchema
  , processAssemble
  , resolveAssembly
  )
where

import Control.Monad (unless, void, when)
import Coscad.Dim (Dim(D2), dimOf)
import Coscad.Codegen
import Coscad.Constraint (AsmError (..), Constraint (..), Tolerance (..), defaultTolerance, errorText, solveConstraints)
import Coscad.Format (roundTo3, showD)
import Coscad.Geometry
import qualified Coscad.Mechanism as K
import Coscad.Plan.Options
import Coscad.Image (Scene (..), SceneObject (..), defaultView, renderScenes)
import Coscad.IO (readFileUtf8, writeFileUtf8)
import Coscad.Json
import Coscad.Parser
import Coscad.Report
import Coscad.Shape
import Coscad.Validate (finite, suggestion, maxQuantity)
import Coscad.Variants
import Data.Char (isDigit, isSpace, toLower)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.Maybe (isJust, isNothing)
import System.Directory (doesFileExist, canonicalizePath)
import System.FilePath (dropExtension, takeDirectory, takeExtension, takeFileName, (</>))
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

-- ============================================================
-- ASSEMBLY SUBSYSTEM (.assemble files)
-- ============================================================
-- Union inside a .coscad = one printed solid. Separate references
-- in a .assemble = declared-separate physical objects. Both recurse:
-- a reference may be a .coscad leaf or another .assemble, and a
-- subassembly looks like any other shape from the parent's view.
--
-- Syntax (line oriented, like .coscad):
--   plate 220 220 6 180                   -- bed W D [margin [max height]]
--   bracket ← bracket90.coscad ×4 ▽top seam=rear
--   rail    ← rail200.coscad ×0           -- ×0: assembly-only (premade)
--   corner  ← corner.assemble ×2          -- recursive subassembly
--   asm = rail ⊕ χ 10 bracket             -- assembled view (CoScad expr)
--
-- ▽anchor declares which face goes on the bed; orientation is
-- resolved HERE (upstream), so the slicer never searches for it.
-- Outputs for foo.assemble:
--   foo_asm.png          assembled view, rendered natively (if asm defined)
--   foo_plate.png        all printable instances packed on the bed, rendered natively;
--                        provisional: packed from bounding boxes. The bed that is printed
--                        is `coscad next`'s (measured meshes), and the print tool's
--                        assembly jobs slice that and keep the slicer's picture of it
--   foo_asm.scad, foo_plate.scad, foo_part_<v>.scad
--                        the same geometry as OpenSCAD source: an export for
--                        people who continue in OpenSCAD; coscad never reads it
--   foo_design.json      design manifest: variants + plate placements
--                        (schema coscad.design/1). foo_manifest.json is
--                        written only by `coscad next` (schema coscad.next/1).

data POpt = OCount Int | ODown (Double, Double, Double) String | OHint (String, String)

data AsmStmt
  = APart String FilePath Int (Maybe ((Double, Double, Double), String)) [(String, String)]
  | APlate Double Double Double Double (Maybe Double) (Maybe Layout) -- ^ width, depth, margin, max print height, brim=N for parts that recommend one, layout=NAME
  | AClearance Double
  | AFastener FastDecl
  | APlan [(String, String)]
  | AConstraint (NumEnv -> Either (ParseErrorBundle String Void) Constraint) -- ^ evaluated once the file's numeric bindings are known
  | AMotion K.MotionLine
  | ATolerance Tolerance
  | ADef Def

-- | `fastener M5x8 bracket railA top ×2 nut=dropin at=350,370`: a screw
-- (spec) through the clamped instance into a slot/hole on the host
-- instance's named face (world-frame anchor word). Consumed by `coscad plan`.
-- | A numeric argument of `fixed` or a `mate` option: a literal, or an
-- atom (numeric binding, -atom, parenthesized arithmetic) kept with its
-- offset in the file so it can be evaluated after the bindings resolve
-- and still report errors at its own token.
data NumArg = NumLit Double | NumSrc Int String

-- | What evaluating a 'NumArg' needs: the file (for error positions and
-- excerpts) and the numeric bindings.
data NumEnv = NumEnv FilePath String Ctx

evalNumArg :: NumEnv -> NumArg -> Either (ParseErrorBundle String Void) Double
evalNumArg _ (NumLit v) = Right v
evalNumArg (NumEnv path body ctx) (NumSrc off txt) = snd (runParser' (num ctx <* eof) st)
  where
    st =
      State
        { stateInput = txt
        , stateOffset = off
        , statePosState = PosState {pstateInput = body, pstateOffset = 0, pstateSourcePos = initialPos path, pstateTabWidth = defaultTabWidth, pstateLinePrefix = ""}
        , stateParseErrors = []
        }

-- | Parse one numeric argument without evaluating it. A plain literal is
-- kept as its value; anything else must be one atom, as in `.coscad`
-- argument position: a name, @-atom@, or @( arithmetic )@.
numArg :: String -> String -> (String -> String) -> Parser NumArg
numArg what missing nonFinite = do
  off <- getOffset
  tok <- lookAhead (many (satisfy (not . isSpace)))
  lit <- optional (try (L.signed (pure ()) (try L.float <|> fromIntegral <$> (L.decimal :: Parser Integer)) <* notFollowedBy (satisfy (not . isSpace))))
  case lit of
    Just v -> do
      sc
      unless (finite v) (setOffset off *> fail (nonFinite tok))
      return (NumLit v)
    Nothing -> do
      let numeric = case dropWhile (`elem` "+-") tok of
            c : _ -> isDigit c || c == '.'
            [] -> False
      when (null tok || take 2 tok == "//") (fail missing)
      when (dropWhile (`elem` "+-") tok `elem` ["NaN", "Infinity"]) (fail (nonFinite tok))
      when numeric (fail (what ++ ": '" ++ tok ++ "' is not a number"))
      (txt, _) <- match atomSyntax <?> what
      next <- optional (lookAhead (satisfy (not . isSpace)))
      when (isJust next) (setOffset off *> fail (what ++ ": '" ++ tok ++ "' is not one numeric atom; write arithmetic in parentheses, e.g. (w / 2)"))
      sc
      return (NumSrc off txt)
  where
    atomSyntax = (char '-' *> atomSyntax) <|> parens <|> void (identifier' :: Parser String)
    identifier' = (:) <$> letterChar <*> many (alphaNumChar <|> char '_' <|> oneOf "₀₁₂₃₄₅₆₇₈₉")
    parens = char '(' *> skipMany (parens <|> void (satisfy (\c -> c /= '(' && c /= ')'))) <* (void (char ')') <|> fail "missing ')' in a numeric expression")

data FastDecl = FastDecl
  { fdSpec :: String
  , fdClamped :: String
  , fdHost :: String
  , fdFace :: String
  , fdCount :: Int
  , fdOpts :: [(String, String)]
  , fdLine :: Int
  }
  deriving (Show)

data AsmResult = AsmResult
  { arSource :: FilePath          -- the .assemble file this came from (for diagnostics)
  , arPlate :: (Double, Double, Double)
  , arPlateBrim :: Maybe Double  -- `plate … brim=N`: brim reserved by `next` for parts whose printability recommends one
  , arPlateLayout :: Layout      -- `plate … layout=NAME`: how instances are arranged (default the shelf packer)
  , arPlateMaxZ :: Double        -- `plate W D margin maxZ`: tallest part the printer can build (default 'defaultMaxZ')
  , arAsm :: Maybe Shape
  , arFlat :: [FlatPart]
  , arMode :: SynMode           -- pragma of this .assemble file
  , arClearance :: Double       -- required clearance for `coscad check` (0 = contacts only)
  , arDefs :: [Def]             -- raw asm-side defs (re-resolvable with substitutions)
  , arParts :: [(String, Shape)]  -- top-level part name -> resolved shape
  , arPartMeta :: [(String, (Int, [(String, String)]))] -- top-level part name -> (count, hints)
  , arFasteners :: [FastDecl]   -- `fastener` lines, for `coscad plan`
  , arPlanOpts :: [(String, String)] -- `plan key=value ...` line
  , arConstraints :: [Constraint] -- rigid frames, re-resolved for check/plan
  , arTolerance :: Tolerance -- `tolerance` line: how far a mating loop may miss
  , arChildren :: [(String, AsmResult)] -- resolved recursive declarations, not placements
  , arReferences :: [(String, FilePath, Maybe ((Double,Double,Double),String))]
  , arPartPos :: [(String, String)] -- top-level part name -> declaration file:line:col
  }

asmProgram :: SynMode -> Parser [(SourcePos, AsmStmt)]
asmProgram mode = do
  located <- many ((,,) <$> getOffset <*> getSourcePos <*> asmStmt)
  distinct "part declaration" [(n, o, p) | (o, p, APart n _ _ _ _) <- located]
  distinct "plan option" [(k, o, p) | (o, p, APlan opts) <- located, (k, _) <- opts]
  mapM_ (\(o, _, st) -> case st of
    APart n _ _ _ _ | n `elem` reservedNames mode -> setOffset o *> fail ("reserved word '" ++ n ++ "' cannot be a part name; pick another name")
    _ -> return ()) located
  return [(p, st) | (_, p, st) <- located]
  where
    distinct what = go Map.empty
      where
        go _ [] = return ()
        go seen ((n, o, p) : rest) = case Map.lookup n seen of
          Just first -> setOffset o *> fail ("duplicate " ++ what ++ " '" ++ n ++ "' (first declared at " ++ sourcePosPretty first ++ ")")
          Nothing -> go (Map.insert n p seen) rest

-- Each alternative decides with lookahead only, then commits, so an
-- error inside a statement is reported where it happened.
asmStmt :: Parser AsmStmt
asmStmt =
  plateStmt
    <|> clearanceStmt
    <|> fastenerStmt
    <|> jointStmt
    <|> motionStmt
    <|> planStmt
    <|> toleranceStmt
    <|> fixedStmt
    <|> mateStmt
    <|> (lookAhead (try (identifier *> symbol "←")) *> partStmt)
    <|> (ADef <$> variableDefinition)

-- a bare word (instance names may carry `#2`, specs like M5x8)
word :: Parser String
word = lexeme (some (satisfy (\c -> not (isSpace c) && c /= '=' && c /= '×')))

-- A statement keyword commits only after dispatch, and cannot eat a new line.
statementKeyword :: String -> Parser ()
statementKeyword name = void $ try (string name <* notFollowedBy (alphaNumChar <|> char '_') <* hspace <* notFollowedBy (char '=' <|> char '←'))

-- Motion joints have names independent of the moving parts. A slide
-- measures separation along the parent's normal, a hinge uses mate roll.
parseMotionLines :: FilePath -> String -> Either String [K.MotionLine]
parseMotionLines file input = do
  stmts <- either (Left . prettyBundle) Right (parse (sc *> many motionStmt <* eof) file input)
  pure [m | AMotion m <- stmts]

motionStmt :: Parser AsmStmt
motionStmt = choice
  [ moving "hinge" K.Hinge, moving "slide" K.Slide
  , line "world-slide" (world K.Slide)
  , line "world-hinge" (world K.Hinge)
  , line "couple" (K.Couple <$> identifier <*> identifier <*> number <*> number)
  , line "drive" $ do
      name <- identifier
      a <- number
      b <- number
      _ <- symbol "steps" *> symbol "="
      n <- lexeme L.decimal :: Parser Integer
      unless (n >= 1 && n <= 10000) (fail "drive needs steps=1..10000")
      pure (K.Drive name a b (fromInteger n))
  , line "resist" (K.Resist <$> identifier <*> frameRef <*> ((,,) <$> number <*> number <*> number))
  , line "allow-contact" (K.AllowContact <$> identifier <*> identifier)
  ]
  where
    line key parser = statementKeyword key *> onStatementLine (AMotion <$> parser)
    number = do
      n <- double
      unless (finite n) (fail "motion requires a finite number")
      pure n
    vector = (,,) <$> number <*> number <*> number
    world typ = do
      name <- identifier
      a <- identifier
      axis <- vector
      pivot <- if typ == K.Hinge then vector else pure (0,0,0)
      (seed,lo,hi) <- limits
      pure (K.World (K.Link name typ a "" "" "" seed lo hi) axis pivot)
    moving key typ = line key $ do
      name <- identifier
      a <- identifier
      fa <- frameRef
      b <- identifier
      fb <- frameRef
      (seed,lo,hi) <- limits
      pure (K.Moving (K.Link name typ a fa b fb seed lo hi))
    limits = do
      opts <- many $ do
        k <- identifier
        unless (k `elem` ["initial","min","max"]) (fail "expected initial=, min= or max=")
        v <- symbol "=" *> number
        pure (k,v)
      unless (Set.size (Set.fromList (map fst opts)) == length opts) (fail "duplicate motion option")
      pure (maybe 0 id (lookup "initial" opts), lookup "min" opts, lookup "max" opts)

-- | Use the assembly grammar so comments, bindings and names that
-- resemble motion keywords cannot spuriously trigger a site animation.
hasMotion :: FilePath -> String -> Either String Bool
hasMotion path contents = do
  (mode,body) <- checkedPragma path contents
  parsed <- either (Left . prettyBundle) Right (parse (sc *> asmProgram mode <* eof) path body)
  pure (not (null [() | (_,AMotion _) <- parsed]))

-- | A static assembly retains the first pose as ordinary mating constraints.
-- Recover the named degrees of freedom from the same source buffer without
-- changing the public AsmResult record or the assembly instruction format.
mechanismFrom :: AsmResult -> String -> Either String K.Mechanism
mechanismFrom ar contents = do
  (mode,body) <- checkedPragma (arSource ar) contents
  parsed <- either (Left . prettyBundle) Right (parse (sc *> asmProgram mode <* eof) (arSource ar) body)
  let declarations = [d | (_,AMotion d) <- parsed]
      fixedCount = length [() | (_,AConstraint _) <- parsed]
  K.prepare (arTolerance ar) (arParts ar) (take fixedCount (arConstraints ar)) declarations

fastenerStmt :: Parser AsmStmt
fastenerStmt = do
  pos <- getSourcePos
  statementKeyword "fastener"
  onStatementLine $ do
    spec <- word <?> "screw specification (M5x8 or peg)"
    clamped <- word <?> "clamped part instance"
    host <- word <?> "host part instance"
    face <- word <?> "host face (top bot lft rt fwd bak) or @frame"
    when (take 1 face == "@") $ either fail return (validFrameOption face)
    opts <- options "fastener" $ \opt -> case opt of
      OHint h -> validateFastenerHint h
      OCount n | n < 1 -> Left "fastener count must be at least 1; remove the declaration to omit the joint"
      OCount _ -> Right ()
      _ -> Left "fasteners take ×count and key=value options, not a print orientation"
    let cnt = last (1 : [n | OCount n <- opts])
    return (AFastener (FastDecl spec clamped host face cnt [h | OHint h <- opts] (unPos (sourceLine pos))))

planStmt :: Parser AsmStmt
planStmt = statementKeyword "plan" *> onStatementLine planOptions

-- | `joint screw cap1 hub1 pitch=3`: how MOVING goes onto HOST. The axis
-- comes from the mate between the two (or `axis=face` of the host). Kept
-- with the fastener declarations as spec `joint:KIND`; consumed by `coscad plan`.
jointStmt :: Parser AsmStmt
jointStmt = do
  pos <- getSourcePos
  statementKeyword "joint"
  onStatementLine $ do
    off <- getOffset
    kind <- word <?> "joint kind (push, drop or screw)"
    unless (map toLower kind `elem` jointKinds) $
      setOffset off *> fail ("unknown joint kind '" ++ kind ++ "'" ++ suggestion jointKinds kind ++ "; choose push, drop or screw")
    moving <- word <?> "moving part instance"
    host <- word <?> "host part instance"
    opts <- options "joint" $ \opt -> case opt of
      OHint h -> validateJointHint h
      _ -> Left "joints take key=value options (pitch=, axis=), not a count or a print orientation"
    let hints = [h | OHint h <- opts]
    when (map toLower kind == "screw" && lookup "pitch" hints == Nothing) $
      setOffset off *> fail "a screw joint needs pitch=mm (the thread pitch, for the number of turns)"
    when (map toLower kind /= "screw" && lookup "pitch" hints /= Nothing) $
      setOffset off *> fail "pitch= only applies to screw joints"
    return (AFastener (FastDecl ("joint:" ++ map toLower kind) moving host "" 1 hints (unPos (sourceLine pos))))
  where
    jointKinds = ["push", "drop", "screw"]

fixedStmt :: Parser AsmStmt
fixedStmt = do
  pos <- getSourcePos
  statementKeyword "fixed"
  onStatementLine $ do
    name <- identifier <?> "fixed part instance"
    args <- ([] <$ lookAhead eof) <|> count 6 (numArg "fixed pose" "fixed needs six pose numbers: x y z rx ry rz (mm and degrees; numeric bindings and (arithmetic) allowed)" (const "fixed pose must be finite"))
    return $ AConstraint $ \env -> do
      vs <- mapM (evalNumArg env) args
      let (t, r) = case vs of
            [x, y, z, rx, ry, rz] -> ((x, y, z), (rx, ry, rz))
            _ -> ((0, 0, 0), (0, 0, 0))
      return (Fixed (sourcePosPretty pos) name t r)

mateStmt :: Parser AsmStmt
mateStmt = do
  pos <- getSourcePos
  statementKeyword "mate"
  onStatementLine $ do
    child <- identifier <?> "child part instance"
    cf <- frameRef
    parent <- identifier <?> "parent part instance"
    pf <- frameRef
    opts <- mateOptions []
    return $ AConstraint $ \env -> do
      let get k = maybe (Right 0) (evalNumArg env) (lookup k opts)
      roll <- get "roll"
      gap <- get "gap"
      return (Mate (sourcePosPretty pos) child cf parent pf roll gap)
  where
    mateOptions seen =
      ( do
          off <- getOffset
          _ <- lookAhead (try (identifier *> symbol "="))
          k <- identifier
          _ <- char '=' <* hspace
          when (k `elem` seen) (setOffset off *> fail ("duplicate mate option '" ++ k ++ "'; specify it once"))
          unless (k `elem` ["roll", "gap"]) (setOffset off *> fail ("unknown mate option '" ++ k ++ "'" ++ suggestion ["roll", "gap"] k ++ "; choose roll or gap"))
          let units = if k == "roll" then "angle in degrees" else "distance in mm"
              what = "mate " ++ k ++ " (" ++ units ++ ")"
          v <- numArg what ("missing value after '" ++ k ++ "='") (\raw -> k ++ "=" ++ raw ++ ": expected a finite " ++ units ++ ", positive, zero or negative")
          ((k, v) :) <$> mateOptions (k : seen)
      )
        <|> ( do
                bad <- optional (lookAhead (symbol "×" <|> symbol "▽"))
                when (isJust bad) (fail "mate takes roll=degrees and gap=mm options")
                pure []
            )

-- One shared resolution path for assembled views, tagged planner instances
-- and checker-hidden references. Counts are manufacturing multiplicities;
-- a constrained pose needs a distinct alias for every physical instance.
resolveAssembly :: AsmResult -> VarTable -> Either String VarTable
resolveAssembly ar = either (Left . errorText) Right . resolveAssemblyChecked ar

-- | 'resolveAssembly' keeping the input/design distinction for exit codes.
resolveAssemblyChecked :: AsmResult -> VarTable -> Either AsmError VarTable
resolveAssemblyChecked ar = resolveWithConstraints (arMode ar) (arTolerance ar) (arDefs ar) (arPartMeta ar) (arPartPos ar) (arConstraints ar)

resolveWithConstraints :: SynMode -> Tolerance -> [Def] -> [(String, (Int, [(String,String)]))] -> [(String, String)] -> [Constraint] -> VarTable -> Either AsmError VarTable
resolveWithConstraints mode tol defs meta positions constraints table0 = do
  case [d | d <- defs, defName d == "asm", not (null constraints)] of
    d : _ -> Left (InputError (sourcePosPretty (defPos d) ++ ": assembly constraints generate asm; remove the manual asm = definition or remove fixed/mate statements"))
    [] -> return ()
  case [n | (n,(printCount,_)) <- meta, printCount > 1, not (null constraints)] of
    n : _ -> Left (InputError (declared n ++ ": constrained part '" ++ n ++ "' needs distinct instance names: use separate declarations for each copy (each with ×0 or ×1), not ×2 or larger"))
    [] -> return ()
  table <- fst <$> either (Left . InputError) Right (resolveVariables mode defs table0)
  if null constraints then return table else do
    parts <- mapM (\(n,_) -> maybe (Left (InputError (declared n ++ ": missing constrained instance '" ++ n ++ "'"))) (\s -> Right (n, declared n, s)) (Map.lookup n table0)) meta
    asm <- solveConstraints tol parts constraints
    return (Map.insert "asm" asm table)
  where
    location = case constraints of Fixed loc _ _ _ : _ -> loc; Mate loc _ _ _ _ _ _ : _ -> loc; [] -> "assembly"
    declared n = maybe location id (lookup n positions)

-- Parse line-local options without consuming a following `asm = ...` as a hint.
onStatementLine :: Parser a -> Parser a
onStatementLine p = do
  off <- getOffset
  rest <- expressionString
  -- the inner parse starts at the line's offset in the file, so offsets
  -- inside it (and in its errors) are file offsets
  let st =
        State
          { stateInput = rest
          , stateOffset = off
          , statePosState = PosState {pstateInput = rest, pstateOffset = off, pstateSourcePos = initialPos "", pstateTabWidth = defaultTabWidth, pstateLinePrefix = ""}
          , stateParseErrors = []
          }
  case snd (runParser' (sc *> p <* eof) st) of
    Left e -> parseError (NE.head (bundleErrors e))
    Right a -> return a

-- Check each option at its token, including duplicates, before losing positions.
options :: String -> (POpt -> Either String ()) -> Parser [POpt]
options context validate = go []
  where
    go seen = (do
      off <- getOffset
      opt <- partOpt
      let key = case opt of OHint (k, _) -> k; OCount _ -> "×count"; ODown _ _ -> "▽orientation"
      when (key `elem` seen) (setOffset off *> fail ("duplicate " ++ context ++ " option '" ++ key ++ "'; specify it once"))
      either (\msg -> setOffset off *> fail msg) return (validate opt)
      (opt :) <$> go (key : seen)) <|> pure []

planOptions :: Parser AsmStmt
planOptions = do
  opts <- options "plan" $ \opt -> case opt of
    OHint h -> validatePlanOpt h
    _ -> Left "plan takes key=value options, e.g. plan beam=30 rest=bot,top"
  return (APlan [h | OHint h <- opts])

-- Planner-consumed part hints are checked; other hints remain free metadata.
-- | `tolerance <mm> [<rotation>]`: how far a mating loop may miss and
-- still close (defaults 1e-6 mm and 1e-8; see 'Tolerance').
toleranceStmt :: Parser AsmStmt
toleranceStmt = statementKeyword "tolerance" *> onStatementLine (do
  p <- distance "position tolerance" (> 0) "greater than zero"
  r <- distance "rotation tolerance" (> 0) "greater than zero" <|> pure (tolRotation defaultTolerance)
  return (ATolerance (Tolerance p r)))

clearanceStmt :: Parser AsmStmt
clearanceStmt = statementKeyword "clearance" *> onStatementLine (AClearance <$> distance "clearance" (>= 0) "non-negative")

plateStmt :: Parser AsmStmt
plateStmt = statementKeyword "plate" *> onStatementLine (do
  w <- distance "plate width" (> 0) "greater than zero"
  d <- distance "plate depth" (> 0) "greater than zero"
  off <- getOffset
  m <- distance "plate margin" (>= 0) "non-negative" <|> pure 6
  when (m >= w / 2 || m >= d / 2) (setOffset off *> fail "plate margin must leave usable space: twice the margin must be smaller than width and depth")
  z <- distance "plate max height" (> 0) "greater than zero" <|> pure defaultMaxZ
  brim <- optional (do
    _ <- symbol "brim"
    _ <- char '=' <* hspace
    (symbol "auto" *> pure defaultBrimMm) <|> distance "plate brim" (>= 0) "non-negative (or brim=auto)")
  layout <- optional (do
    _ <- symbol "layout"
    _ <- char '=' <* hspace
    lo <- getOffset
    name <- many (alphaNumChar <|> char '-') <* hspace
    either (\e -> setOffset lo *> fail e) pure (parseLayout name))
  return (APlate w d m z brim layout))

-- | Print height `plate W D margin` assumes without a 4th argument.
-- 250 mm is the stock Bambu Studio printable height of the X1C and the
-- P1S: both machines are 256 mm tall, and Studio keeps 6 mm for Z hop.
-- The A1's Studio profile is 256 mm. The
-- X2D's published main nozzle is 256 x 256 x 260 mm; a print that uses
-- the auxiliary nozzle is 235.5 x 256 x 256 mm. Set the 4th argument for
-- those, or for a smaller machine (@plate 180 180 6 180@ for an A1 mini).
-- The number stays 250 so an assembly that does not name a printer still
-- fits a stock X1C or P1S.
defaultMaxZ :: Double
defaultMaxZ = 250

-- | Width `plate … brim=auto` reserves: Bambu Studio's default brim width.
defaultBrimMm :: Double
defaultBrimMm = 5

distance :: String -> (Double -> Bool) -> String -> Parser Double
distance name valid range = do
  off <- getOffset
  n <- double <?> (name ++ " in mm")
  unless (finite n && valid n) (setOffset off *> fail (name ++ " must be a finite distance in mm, " ++ range))
  return n

partStmt :: Parser AsmStmt
partStmt = do
  name <- identifier
  _ <- char '←' <* hspace
  onStatementLine (partOpts name)

partOpts :: String -> Parser AsmStmt
partOpts name = do
  path <- lexeme (some (satisfy (not . isSpace))) <?> "a part path (.coscad or .assemble)"
  opts <- options "part" $ \opt -> case opt of
    OHint h -> validatePartHint h
    _ -> Right ()
  let cnt = last (1 : [n | OCount n <- opts])
      down = case [(v, raw) | ODown v raw <- opts] of
        (d : _) -> Just d
        [] -> Nothing
      hints = [h | OHint h <- opts]
  return (APart name path cnt down hints)

partOpt :: Parser POpt
partOpt =
  choice
    [ do
        _ <- symbol "×"
        off <- getOffset
        n <- lexeme L.decimal :: Parser Integer
        if n > toInteger maxQuantity
          then setOffset off *> fail ("part/fastener count is too large; maximum is " ++ show maxQuantity)
          else return (OCount (fromInteger n))
    , do
        _ <- symbol "▽"
        (raw, v) <- match anchorVec
        return (ODown v (trim raw))
    , do
        _ <- lookAhead (try (identifier *> symbol "="))
        k <- identifier
        _ <- char '=' <* hspace
        v <- (notFollowedBy (string "//") *> lexeme (some (satisfy (not . isSpace)))) <|> fail ("missing value after '" ++ k ++ "='")
        return (OHint (k, v))
    ]

-- | Load an assembly, flattening any error to its text and discarding
-- warnings (tests and tools that only need the message). Commands use
-- 'loadAssembly' and 'asmFailure'.
loadAssembleFile :: [FilePath] -> FilePath -> IO (Either String AsmResult)
loadAssembleFile visited path = either (Left . errorText) Right <$> loadAssembly silent visited path

-- | A load error as every command reports it: the first line is
-- `Error: file:line:col: reason`, any further lines (`  note: ...`) follow
-- verbatim. Input errors exit 1, design errors exit 2.
asmFailure :: AsmError -> Failure
asmFailure e = case e of
  DesignError _ -> designFailure (errorText e)
  InputError _ -> inputFailure (errorText e)

-- | Load an assembly and everything it references. Warnings (anchors that
-- miss their geometry, print counts that differ from the placements) go
-- to @emit@ as they are found.
loadAssembly :: Emit -> [FilePath] -> FilePath -> IO (Either AsmError AsmResult)
loadAssembly = loadAssemblyWith diskSource

-- | Injectable source reader for consistent editor snapshots. Called for every
-- dependency, including missing files, so clients can track invalidation.
loadAssemblyWith :: (FilePath -> IO (Maybe String)) -> Emit -> [FilePath] -> FilePath -> IO (Either AsmError AsmResult)
loadAssemblyWith reader emit visited path = do
  identity <- canonicalizePath path
  if identity `elem` visited
    then return (Left (InputError (path ++ ": cycle in .assemble references involving this file")))
    else do
      source <- reader path
      case source of
        Nothing -> return (Left (InputError (path ++ ": file not found")))
        Just contents -> loadAssemblyFrom reader emit (identity : visited) path contents

diskSource :: FilePath -> IO (Maybe String)
diskSource path = do
  exists <- doesFileExist path
  if exists then Just <$> readFileUtf8 path else return Nothing

-- | Compatibility entry point: only the root buffer is supplied.
loadAssemblyText :: Emit -> FilePath -> String -> IO (Either AsmError AsmResult)
loadAssemblyText emit path contents = do
  root <- canonicalizePath path
  let reader file = do
        key <- canonicalizePath file
        if key == root then return (Just contents) else diskSource file
  loadAssemblyWith reader emit [] path

loadAssemblyFrom :: (FilePath -> IO (Maybe String)) -> Emit -> [FilePath] -> FilePath -> String -> IO (Either AsmError AsmResult)
loadAssemblyFrom reader emit visited path contents =
          case checkedPragma path contents of
            Left err -> return (Left (InputError err))
            Right (fmode, fbody) -> case parse (sc *> asmProgram fmode <* eof) path fbody of
              Left err -> return (Left (InputError (prettyBundle err)))
              Right located -> do
                let stmts = map snd located
                    positions = [(n, sourcePosPretty p) | (p, APart n _ _ _ _) <- located]
                    dir = takeDirectory path
                    partsS = [p | p@APart {} <- stmts]
                    defs = [d | ADef d <- stmts]
                    plate = last ((220, 220, 6) : [(w, d, m) | APlate w d m _ _ _ <- stmts])
                    plateMaxZ = last (defaultMaxZ : [z | APlate _ _ _ z _ _ <- stmts])
                    plateBrim = last (Nothing : [b | APlate _ _ _ _ b _ <- stmts])
                    plateLayout = last (LayoutShelf : [l | APlate _ _ _ _ _ (Just l) <- stmts])
                    clr = last (0 : [c | AClearance c <- stmts])
                loaded <- mapM (loadRef reader emit visited dir) partsS
                case sequence loaded of
                  Left err -> return (Left err)
                  Right entries | sum [toInteger (fpCount f) | (_, _, fs, _) <- entries, f <- fs] > toInteger maxQuantity ->
                    return (Left (InputError (path ++ ": total expanded print count is too large; maximum is " ++ show maxQuantity)))
                  Right entries -> do
                    let table0 = Map.fromList [(n, s) | (n, s, _, _) <- entries]
                        meta = [(n, (c, h)) | APart n _ c _ h <- partsS]
                        tol = last (defaultTolerance : [t | ATolerance t <- stmts])
                        evaluated = do
                          (nums, _) <- either (Left . InputError) Right (numericPhase fmode defs table0)
                          let env = NumEnv path fbody (topCtx fmode table0 nums (Set.fromList (map defName defs ++ Map.keys table0)) Map.empty)
                          rigid <- mapM (\c -> either (Left . InputError . prettyBundle) Right (c env)) [c | AConstraint c <- stmts]
                          case [d | AMotion d <- stmts] of
                            [] -> pure rigid
                            motion -> do
                              let checked = either (Left . InputError . ((path ++ ": ") ++)) Right
                              model <- checked (K.prepare tol (Map.toList table0) rigid motion)
                              let (start,_,_) = K.driveRange model
                              frozen <- case K.lockEvidence model start of
                                Just reason -> Left (DesignError (path ++ ": " ++ reason))
                                Nothing -> checked (K.initialMates model)
                              pure (rigid ++ frozen)
                    case evaluated >>= \constraints -> (,) constraints <$> resolveWithConstraints fmode tol defs meta positions constraints table0 of
                      Left err -> return (Left err)
                      Right (constraints, table) -> do
                       -- anchors in the asm expression itself; part-level
                       -- warnings were printed when each part was loaded
                       let partWarnings = concat [anchorWarnings sh | (_, sh, _, _) <- entries]
                       case Map.lookup "asm" table of
                         Just a -> mapM_ (emit . Warning . formatAnchorWarning path) (filter (`notElem` partWarnings) (anchorWarnings a))
                         Nothing -> return ()
                       mapM_ (emit . Warning) (countMismatches fmode tol defs meta positions constraints table0)
                       return $
                          Right
                            AsmResult
                              { arSource = path
                              , arPlate = plate
                              , arPlateBrim = plateBrim
                              , arPlateLayout = plateLayout
                              , arPlateMaxZ = plateMaxZ
                              , arAsm = Map.lookup "asm" table
                              , arMode = fmode
                              , arClearance = clr
                              , arDefs = defs
                              , arParts = [(n, s) | (n, s, _, _) <- entries]
                              , arPartMeta = meta
                              , arFasteners = [f | AFastener f <- stmts]
                              , arPlanOpts = concat [o | APlan o <- stmts]
                              , arConstraints = constraints
                              , arTolerance = tol
                              , arChildren = [(n, child) | (n, _, _, Just child) <- entries]
                              , arReferences = [(n, dir </> fst (selection rel), down) | APart n rel _ down _ <- partsS]
                              , arPartPos = positions
                              , arFlat = concat [f | (_, _, f, _) <- entries]
                              }

-- | Printed parts (×n, n > 0) whose count differs from their placements
-- in asm. `next` prints n copies while `plan` and `check` see only the
-- placements, so the difference is reported rather than left silent. It
-- is a warning, not an error: printing spares while showing one copy is a
-- deliberate use. ×0 (assembly-only) parts may be placed any number of
-- times. Placements are counted on asm resolved with every part tagged,
-- the way `plan` builds its instances; a tagged part is not entered, so
-- nested subassemblies count as their own placements.
countMismatches :: SynMode -> Tolerance -> [Def] -> [(String, (Int, [(String, String)]))] -> [(String, String)] -> [Constraint] -> VarTable -> [String]
countMismatches mode tol defs meta positions constraints table0 =
  case resolveWithConstraints mode tol defs meta positions constraints (Map.mapWithKey Tag table0) of
    Left _ -> [] -- the untagged resolve succeeded; nothing to compare
    Right tagged -> case Map.lookup "asm" tagged of
      Nothing -> []
      Just a ->
        let placed = Map.fromListWith (+) [(n, 1 :: Int) | n <- tags (resolve a)]
         in [ maybe "assembly" id (lookup n positions) ++ ": '" ++ n ++ "' is declared ×" ++ show c ++ " but asm places it "
                ++ (if k == 0 then "nowhere" else show k ++ (if k == 1 then " time" else " times"))
                ++ ": next prints " ++ show c ++ " while plan and check see " ++ show k
                ++ "; match ×" ++ show c ++ " to the placements unless the extra copies are spares"
            | (n, (c, _)) <- meta, c > 0, let k = Map.findWithDefault 0 n placed, k /= c ]
  where
    tags sh = case sh of
      Tag n _ -> [n]
      _ -> concatMap tags (shapeChildren sh)

-- Split only a suffix on a part file. Keep the physical path for
-- dependency tracking, buffer lookup and overwrite protection.
selection :: FilePath -> (FilePath, Maybe String)
selection path = case break (== ':') (reverse path) of
  (key, _:base) | takeExtension (reverse base) == ".coscad" -> (reverse base, Just (reverse key))
  _ -> (path, Nothing)

-- A manifest names the file a part came from as a path that exists, so tools that
-- hash or reopen it (cofab, `next`) find it; the selected shape goes beside it.
sourceFields :: FilePath -> [(String, JValue)]
sourceFields src = case selection src of
  (file, Just key) -> [("source", JString file), ("shape", JString key)]
  (file, Nothing) -> [("source", JString file)]

loadRef :: (FilePath -> IO (Maybe String)) -> Emit -> [FilePath] -> FilePath -> AsmStmt -> IO (Either AsmError (String, Shape, [FlatPart], Maybe AsmResult))
loadRef reader emit visited dir (APart name rel cnt down hints) = do
  let (file,key) = selection rel
      p = dir </> file
      referrer = case visited of (v : _) -> takeFileName v; [] -> "the assembly"
  case takeExtension p of
    ".coscad" -> do
      source <- reader p
      case source of
        Nothing -> return (Left (InputError (p ++ ": part file not found (referenced from " ++ referrer ++ ")")))
        Just c -> do
          let selected = do
                (table, mainShape, _, _, bindings) <- parseProgramThermal p c
                case key of
                  Nothing -> Right (table, mainShape)
                  Just k -> case lookup k bindings of
                    Just (Right sh) -> case dimOf sh of
                      Right D2 -> Left (p ++ ": extrude 2D profile " ++ k ++ " before using it as a part")
                      Left err -> Left err
                      _ -> Right (table, sh)
                    Just (Left _) -> Left (p ++ ": expected a shape, got number " ++ k)
                    Nothing -> Left (p ++ ": unknown shape " ++ k)
          case selected of
            Left err -> return (Left (InputError err))
            Right (_, shape) -> do
              mapM_ (emit . Warning . formatAnchorWarning p) (anchorWarnings shape)
              return (Right (name, shape, [FlatPart [] name (dir </> rel) cnt down hints shape], Nothing))
    ".assemble" -> do
      r <- loadAssemblyWith reader emit visited p
      case r of
        Left err -> return (Left err)
        Right ar -> case arAsm ar of
          Nothing -> return (Left (InputError (p ++ ": subassembly has no 'asm' definition")))
          Just _ | any (\f -> toInteger (fpCount f) * toInteger cnt > toInteger maxQuantity) (arFlat ar) ->
            return (Left (InputError (p ++ ": expanded print count for '" ++ name ++ "' is too large; maximum is " ++ show maxQuantity)))
          Just s ->
            return $
              Right
                ( name
                , s
                , [ fp
                      { fpTrail = name : fpTrail fp
                      , fpCount = fpCount fp * cnt
                      , fpHints = fpHints fp ++ hints
                      }
                    | fp <- arFlat ar
                  ]
                , Just ar
                )
    ext -> return (Left (InputError (p ++ ": unsupported part reference (" ++ ext ++ "); use a .coscad or .assemble file")))
loadRef _ _ _ _ _ = return (Left (InputError "internal error: loadRef on non-part statement"))

-- | Manifest schema identifiers. The design stage and `coscad next` write
-- different files with different shapes; consumers check `schema` first.
designSchema, nextSchema :: String
designSchema = "coscad.design/1"
nextSchema = "coscad.next/1"

-- | Design-stage manifest path for an assembly base path.
designManifestPath :: FilePath -> FilePath
designManifestPath base = base ++ "_design.json"

-- | Manufacturing manifest path (`coscad next`) for an assembly base path.
nextManifestPath :: FilePath -> FilePath
nextManifestPath base = base ++ "_manifest.json"

-- | A `<base>_manifest.json` left by a design stage from coscad 1.2 or
-- earlier: it has a `plate` but neither `beds` nor `schema`.
legacyDesignManifest :: String -> Bool
legacyDesignManifest txt = case decode txt of
  Right v -> isJust (lookupKey "plate" v) && isNothing (lookupKey "beds" v) && isNothing (lookupKey "schema" v)
  Left _ -> False

-- | One design-stage print variant: a part in its declared orientation,
-- moved so its bounding box starts at the origin.
data DesignVariant = DesignVariant
  { dvKey :: VKey
  , dvPart :: FlatPart
  , dvShape :: Shape -- ^ oriented and normalised to the origin
  , dvDims :: (Double, Double, Double) -- ^ bounding-box size (w, d, h)
  , dvName :: String -- ^ file-safe id from 'variantNames'
  }

manifestJson ::
  FilePath ->
  String ->
  (Double, Double, Double) ->
  Layout ->
  Double ->
  [DesignVariant] ->
  [[(Placement, DesignVariant)]] ->
  [FlatPart] ->
  String
manifestJson src base (pw, pd, m) layout maxZ variants plates asmOnly =
  encodePretty $
    jobj
      [ ("schema", JString designSchema)
      , ("source", JString src)
      , ("plate", jobj ([("w", jnum3 pw), ("d", jnum3 pd), ("margin", jnum3 m), ("max_z", jnum3 maxZ), ("count", JNumber (fromIntegral (length plates)))]
                         ++ [("layout", JString (layoutName layout)) | layout /= LayoutShelf]))
      , ("variants", jlist (map vj variants))
      , ("placements", jlist [pj i p | (i, ps) <- zip [(1 :: Int) ..] plates, p <- ps])
      , ("assembly_only", jlist (map aj asmOnly))
      ]
  where
    placed = map fst (concat plates)
    vj (DesignVariant k@(srcf, dk) fp _ (w, d, h) vname) =
      jobj $
        [ ("id", JString vname)
        , ("part", JString (fpName fp))
        ]
        ++ sourceFields srcf ++
        [ ("down", JString dk)
        , ("count", JNumber (fromIntegral (length [() | p <- placed, plKey p == k])))
        , ("footprint", jlist (map jnum3 [w, d, h]))
        , ("scad", JString (base ++ "_part_" ++ vname ++ ".scad"))
        , ("hints", jobj [(hk, JString hv) | (hk, hv) <- fpHints fp])
        ]
    pj i (Placement iid _ (w, d) (x, y) b r, v) =
      jobj
        ( [ ("instance", JString iid)
          , ("variant", JString (dvName v))
          , ("plate", JNumber (fromIntegral i))
          , ("x", jnum3 x), ("y", jnum3 y), ("w", jnum3 w), ("d", jnum3 d)
          ]
            ++ [("brim_mm", jnum3 b) | b > 0]
            ++ [("rot_z", JNumber (fromIntegral r)) | r /= 0]
            ++ [e | layout == LayoutRemovable, let (c, why) = removalClearance (designFacts v), e <- [("clearance_mm", jnum3 (max m c)), ("removal", JString why)]]
        )
    aj fp = jobj (("part", JString (fpName fp)) : sourceFields (fpSource fp))
-- | The design stage (@coscad design spec.assemble@): assembled view, packed
-- plates, per-variant scads and the design manifest.
--
-- The layout (@--layout NAME@) overrides the file's @plate … layout=@;
-- 'Nothing' keeps the file's. 1.x also had processAssembleLayout, which
-- this one function now covers.
processAssemble :: Emit -> Maybe Layout -> FilePath -> IO (Either Failure ())
processAssemble emit layoutArg inputFile = runCommand $ do
  r <- loadAssembly emit [] inputFile
  case r of
    Left err -> abort (asmFailure err)
    Right ar -> do
      let base = dropExtension inputFile
          baseName = takeFileName base
          plate@(pw, pd, _) = arPlate ar
          layout = maybe (arPlateLayout ar) id layoutArg
          printable = [fp | fp <- arFlat ar, fpCount fp > 0]
          asmOnly = [fp | fp <- arFlat ar, fpCount fp <= 0]
      case arAsm ar of
        Just s -> do
          writeScad s (base ++ "_asm.scad")
          viewImage (base ++ "_asm.png") [("asm", s, (190, 160, 120))] defaultView
          putStrLn ("Wrote " ++ base ++ "_asm.png (+ .scad export)")
        Nothing -> putStrLn "(no 'asm' defined; skipping assembled view)"
      let mkVariant (k, vname, fp) =
            let oriented = resolve (orientForBed (fpDown fp) (fpShape fp))
                (lo, hi) = bbox oriented
                norm = Translate (vneg lo) oriented
                dims = vsub hi lo
             in DesignVariant {dvKey = k, dvPart = fp, dvShape = norm, dvDims = dims, dvName = vname}
          variants = map mkVariant (printVariants printable)
          byKey = variantMap dvKey variants
          maxZ = arPlateMaxZ ar
      -- The design stage measures the Shape's bounding box, an
      -- approximation of the mesh `coscad next` checks (and refuses).
      mapM_ (\(DesignVariant _ fp _ (_, _, h) vname) ->
        when (h > maxZ + 1e-9) $
          emit $ Warning (vname ++ ": about " ++ showD (roundTo3 h) ++ " mm tall " ++ orientNote fp
            ++ ", over the plate's max height of " ++ showD maxZ ++ " mm; `coscad next` will refuse it unless it is turned"
            ++ " (declare another ▽face) or the plate's 4th argument is raised")) variants
      mapM_
        ( \v -> do
            let f = base ++ "_part_" ++ dvName v ++ ".scad"
            writeScad (dvShape v) f
            putStrLn ("Wrote " ++ f)
        )
        variants
      let instances = printInstances printable
          footprint v = let (w, d, _) = dvDims v in (w, d)
      -- only explicit brim=N hints here: plate brim=N follows the mesh
      -- printability that `coscad next` measures
      items <- orInternal (mapM (\(iid, k, fp) -> (\v -> (iid, k, footprint v, maybe 0 id (brimHint fp))) <$> lookupVariant byKey k) instances)
      -- no mesh at this stage: facts come from the bounding box
      facts <- orInternal (mapM (\(_, k, _) -> designFacts <$> lookupVariant byKey k) instances)
      case packLayoutFacts layout plate (zip items facts) of
        -- a part bigger than the plate: the input is fine, the design is not
        Left err -> abort (designFailure (inputFile ++ ": " ++ err))
        Right packed -> do
          plates <- orInternal (placedVariants byKey packed)
          let nPlates = length plates
              plateFile i = base ++ (if nPlates == 1 then "_plate" else "_plate" ++ show i) ++ ".scad"
          mapM_
            ( \(i, placed) -> do
                let slab = Translate (0, 0, -0.8) (Rectangle pw pd 0.6)
                    plateShape = Union (slab : [Translate (x, y, 0) (turned p (dvShape v)) | (p, v) <- placed, let (x, y) = plAt p])
                    -- the same turn as 'turnZ': +90 about Z, then the original depth along +X
                    turned p s = if plRotZ p == 0 then s else Translate (fst (plSize p), 0, 0) (RotAxis 90 (0, 0, 1) s)
                writeScad plateShape (plateFile i)
                let png = dropExtension (plateFile i) ++ ".png"
                viewImage png [("plate", Union [Translate (x, y, 0) (turned p (dvShape v)) | (p, v) <- placed, let (x, y) = plAt p], (190, 160, 120)), ("bed", slab, (70, 70, 78))] (0.15, -0.9, 1.6)
                putStrLn ("Wrote " ++ png ++ " (" ++ show (length placed) ++ " parts; + .scad export; provisional: packed from bounding boxes, the print bed is `coscad next`'s)")
            )
            (zip [(1 :: Int) ..] plates)
          when (nPlates > 1) $
            putStrLn ("(" ++ show (length instances) ++ " parts need " ++ show nPlates ++ " plates of " ++ showD pw ++ "x" ++ showD pd ++ ")")
          writeFileUtf8 (designManifestPath base) (manifestJson inputFile baseName plate layout (arPlateMaxZ ar) variants plates asmOnly)
          putStrLn ("Wrote " ++ designManifestPath base)
          noteLegacyManifest emit base
  where
    viewImage path objects view = do
      r <- renderScenes [(path, Scene [SceneObject name shape (matIdentity, (0, 0, 0)) colour | (name, shape, colour) <- objects] view)]
      either (\e -> emit (Warning ("preview image not written: " ++ e))) return r


-- | What the layouts know about a variant at the design stage: an
-- estimate from its bounding box (`coscad next` measures the mesh).
designFacts :: DesignVariant -> PartFacts
designFacts v = let (w, d, h) = dvDims v in footprintFacts (w, d) h

-- | How a variant stands on the bed, for messages: its declared face, or
-- as modelled.
orientNote :: FlatPart -> String
orientNote fp = maybe "as modelled" (\(_, l) -> "standing on ▽" ++ l) (fpDown fp)

-- | Explain a stale design manifest under the manufacturing name instead of
-- leaving a file that `bambu-slice.py` will refuse without context. The
-- file is left in place: it may be referenced by the user's own scripts.
noteLegacyManifest :: Emit -> FilePath -> IO ()
noteLegacyManifest emit base = do
  let old = nextManifestPath base
  exists <- doesFileExist old
  when exists $ do
    txt <- readFileUtf8 old
    when (legacyDesignManifest txt) $
      emit $ Note (old ++ " is a design manifest from coscad 1.2 or earlier. The design stage now writes "
        ++ designManifestPath base ++ "; " ++ takeFileName old ++ " is reserved for `coscad next`. Delete it or run `coscad next` to replace it.")
