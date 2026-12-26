-- | Definitions, variable resolution and program entry points
-- over the expression grammar: pragmas, per-definition parsing with
-- retry on missing names, the numeric phase and analysis directives.
module Coscad.Parser.Program
  ( Def (..)
  , checkedPragma
  , expressionString
  , numericPhase
  , parseExpression
  , parseProgram
  , parseProgramNamed
  , parseProgramFull
  , parseProgramThermal
  , prettyBundle
  , resolveVariables
  , variableDefinition
  ) where

import Coscad.Loft (loftErrors)
import Coscad.Dim (Dim (D2), dimOf)
import Coscad.Parser.Core
import Coscad.Parser.Grammar (expression)
import Coscad.Shape
import Coscad.Directive (Analysis (..), Heat (..), Load (..), Thermal (..), Where (..), emptyAnalysis, emptyThermal, faceAnchor)
import Coscad.Validate (validateShape)
import Control.Monad (void, when)
import Data.Char (isAlphaNum, isLetter, isSpace)
import Data.Either (lefts, rights)
import Data.List (dropWhileEnd, foldl', intercalate, isPrefixOf, tails)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map as Map
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char

-- | One `name = expr` definition, with enough source information to
-- report errors at their real file position later (expressions are
-- parsed lazily, once their dependencies are known).
data Def = Def
  { defName :: VarName
  , defExpr :: String -- raw source text of the expression, newlines preserved
  , defPos :: SourcePos -- position of the expression's first character
  , defPrefix :: String -- text preceding the expression on its first line (error display)
  }
  deriving (Show)

-- | Why a definition could not be resolved in this round.
data Failure
  = FSyntax String -- a real parse (or dimension) error, fully rendered
  | FMissing VarName String -- refers to a variable not (yet) in the table; rendered message
  deriving (Show)

-- Try to resolve a single definition against the current table
tryResolveVar :: SynMode -> Map.Map VarName ShapeFun -> Set.Set VarName -> VarTable -> NumTable -> Def -> Either (Def, Failure) (VarName, Shape)
tryResolveVar mode funs own table nums d =
  case runAt (defPos d) (defPrefix d) (defExpr d) (sc *> expression (topCtx mode table nums own funs) <* eof) of
    Right shape -> case dimOf shape >> loftErrors shape >> validateShape shape of
      Right _ -> Right (defName d, shape)
      Left msg -> Left (d, FSyntax (sourcePosPretty (defPos d) ++ ": in '" ++ defName d ++ "': " ++ msg))
    Left err -> case undefinedVarIn err of
      Just v -> Left (d, FMissing v (prettyBundle err))
      Nothing -> Left (d, FSyntax (prettyBundle err))

hasUnsupportedOp :: ParseErrorBundle String Void -> Bool
hasUnsupportedOp b =
  or [unsupportedOpPfx `isPrefixOf` m | FancyError _ fs <- NE.toList (bundleErrors b), ErrorFail m <- Set.toList fs]

-- | A numeric definition that called a built-in function wrongly (a
-- missing argument, sqrt of a negative). When the file defines that name
-- itself the call may be the file's own binding, still unresolved, so the
-- definition is retried instead.
misusedFunction :: [VarName] -> ParseErrorBundle String Void -> Bool
misusedFunction names b =
  or [fn `notElem` names | FancyError _ fs <- NE.toList (bundleErrors b), ErrorFail m <- Set.toList fs, mathErrPfx `isPrefixOf` m, let fn = takeWhile (\c -> isAlphaNum c || c == '_') (drop (length mathErrPfx) m)]

-- Parse a complete program (file name is used in error messages)
parseProgramNamed :: FilePath -> String -> Either String (VarTable, Shape)
parseProgramNamed file input = (\(table, shape, _, _) -> (table, shape)) <$> parseProgramFull file input

-- | Like 'parseProgramNamed', also returning the part's analysis directives
-- (`support`, `load`, `stress` lines) for `coscad stress`.
parseProgramFull :: FilePath -> String -> Either String (VarTable, Shape, Analysis, [(VarName, Either Double Shape)])
parseProgramFull file input = (\(table, shape, analysis, _, defs) -> (table, shape, analysis, defs)) <$> parseProgramThermal file input

-- | Like 'parseProgramFull', also returning the part's thermal lines
-- (`hold`, `heat`, `convect`, `thermal`) for `coscad thermal`.
parseProgramThermal :: FilePath -> String -> Either String (VarTable, Shape, Analysis, Thermal, [(VarName, Either Double Shape)])
parseProgramThermal file input =
  case checkedPragma file input of
    Left err -> Left err
    Right (mode, body) -> case parse (sc *> program file mode <* eof) file body of
        Left err -> Left (prettyBundle err)
        Right result -> result

checkedPragma :: FilePath -> String -> Either String (SynMode, String)
checkedPragma file input = do
  check False 0 (lines input)
  Right (splitPragma input)
  where
    check _ _ [] = Right ()
    check seen off (line : rest)
      | null code = check seen (off + length line + 1) rest
      | take 1 code == "!" =
          if code `notElem` ["!simple", "!glyph"]
            then err ("unknown syntax mode '" ++ code ++ "'; choose !simple or !glyph as the first directive")
            else if seen
              then err "only one syntax mode directive is allowed, before all definitions"
              else check True (off + length line + 1) rest
      | otherwise = check True (off + length line + 1) rest
      where
        code = trim (takeComment line)
        at = off + length (takeWhile isSpace line)
        err msg = case parse (takeP Nothing at *> fail msg :: Parser ()) file input of
          Left e -> Left (prettyBundle e)
          Right _ -> Right ()
    takeComment ('/' : '/' : _) = []
    takeComment (x : xs) = x : takeComment xs
    takeComment [] = []

parseProgram :: String -> Either String (VarTable, Shape)
parseProgram = parseProgramNamed "<input>"

-- | Detect a !simple / !glyph pragma on the first non-comment, non-blank
-- line. The pragma line is blanked (not removed) so error line numbers
-- in the body stay correct.
splitPragma :: String -> (SynMode, String)
splitPragma input = go [] (lines input)
  where
    go _ [] = (ModeLegacy, input)
    go acc (l : rest)
      | blank l = go (acc ++ [l]) rest
      | trim (takeWhile (/= '/') l) == "!simple" = (ModeSimple, unlines (acc ++ ("" : rest)))
      | trim (takeWhile (/= '/') l) == "!glyph" = (ModeGlyph, unlines (acc ++ ("" : rest)))
      | otherwise = (ModeLegacy, input)
    blank l = let t = trim l in null t || take 2 t == "//"

-- Parse the entire program
program :: FilePath -> SynMode -> Parser (Either String (VarTable, Shape, Analysis, Thermal, [(VarName, Either Double Shape)]))
program file mode = do
  items <- many ((IDirective <$> directive) <|> (IShape <$> shapeDefinition) <|> (IVar <$> variableDefinition))
  let varDefs = [d | IVar d <- items]
      shapeDefs = [f | IShape f <- items]
      directives = [d | IDirective d <- items]
      (analysis, thermal) = foldl' addDirective (emptyAnalysis, emptyThermal) directives
  return $ do
    checkCases file directives
    (varTable, nums) <- resolveProgram mode shapeDefs varDefs Map.empty
    let defOf n = maybe (Right (varTable Map.! n)) Left (Map.lookup n nums)
    case Map.lookup "main" varTable of
      Nothing
        | any ((== "main") . defName) varDefs -> Left (file ++ ": 'main' is a number, not a shape; main must be the shape that gets rendered")
        | otherwise -> Left (file ++ ": no 'main' definition found; add a line `main = <shape>` (it is the shape that gets rendered)")
      Just mainShape -> case dimOf mainShape of
        Right D2 ->
          let at = maybe file (sourcePosPretty . defPos) (listToMaybe [d | d <- varDefs, defName d == "main"])
           in Left (at ++ ": 'main' is a 2D profile; extrude it to get a solid (⮕ h main, or |> extrude h)")
        _ -> Right (varTable, mainShape, analysis, thermal, [(defName d, defOf (defName d)) | d <- varDefs])

data Item = IDirective Directive | IShape (VarName, [VarName], Def) | IVar Def

-- | `NAME = shape (a, b) BODY`: a shape with numeric parameters, called as
-- NAME(1, 2). The body is everything after the parameter list. `shape` is
-- a word only here, straight after the `=` and before a parenthesis, so a
-- binding named shape (`shape = box 1 2 3`, `main = shape`) still parses.
shapeDefinition :: Parser (VarName, [VarName], Def)
shapeDefinition = do
  start <- getSourcePos
  (pre, (name, params)) <- match $ do
    name <- try (identifier <* char '=' <* hspace <* keyword "shape" <* lookAhead (char '('))
    _ <- symbol "("
    params <- (identifier <?> "a parameter name") `sepBy` symbol ","
    _ <- (char ')' <?> "',' or ')' after a parameter") <* hspace
    return (name, params)
  pos <- getSourcePos
  emptyExpr <- optional (lookAhead (void newline <|> eof <|> void (string "//")))
  case emptyExpr of
    Just _ -> fail ("missing body in shape definition '" ++ name ++ "'; write " ++ name ++ " = shape (" ++ intercalate ", " params ++ ") <shape>")
    Nothing -> return ()
  expr <- expressionString
  return (name, params, Def name expr pos (linePrefix start pre))

-- ANALYSIS DIRECTIVES -------------------------------------------
-- `support WHERE`, `load WHERE fx fy fz`, `water FACE level [density]`, `gravity [gx gy gz]`,
-- `stress key=value ...`, `case NAME` lines, and the thermal lines `hold WHERE t`,
-- `heat WHERE w`, `convect WHERE film ambient`, `thermal key=value ...`; see
-- Coscad.Directive. A definition named support/load/stress still parses
-- because a directive is never followed by '='.
data Directive = DSupport Where | DLoad Where Load | DSettings [(String, String)] | DCase String
               | DHeat Where Heat | DThermalSettings [(String, String)]

addDirective :: (Analysis, Thermal) -> Directive -> (Analysis, Thermal)
addDirective (a, th) d = case d of
  DSupport w -> (a { aSupports = aSupports a ++ [w] }, th)
  DLoad w f -> case reverse (aCases a) of
    [] -> (a { aLoads = aLoads a ++ [(w, f)] }, th)
    (name, loads) : earlier -> (a { aCases = reverse ((name, loads ++ [(w, f)]) : earlier) }, th)
  DCase name -> (a { aCases = aCases a ++ [(name, [])] }, th)
  DSettings kvs -> (a { aSettings = aSettings a ++ kvs }, th)
  DHeat w heat -> (a, th { thLines = thLines th ++ [(w, heat)] })
  DThermalSettings kvs -> (a, th { thSettings = thSettings th ++ kvs })

-- | Supports are shared by every load case, so one written after a `case`
-- line would read as belonging to that case; refuse it. Case names are unique.
checkCases :: FilePath -> [Directive] -> Either String ()
checkCases file = go []
  where
    go _ [] = Right ()
    go seen (DCase name : rest)
      | name `elem` seen = Left (file ++ ": load case '" ++ name ++ "' is declared twice")
      | otherwise = go (name : seen) rest
    go seen@(_ : _) (DSupport _ : _) =
      Left (file ++ ": a support line follows `case " ++ head' seen ++ "`; supports hold in every load case, so put them before the first `case` line")
    go seen (_ : rest) = go seen rest
    head' = foldr const ""

directive :: Parser Directive
directive = choice
  [ dir "support" (DSupport <$> whereP)
  , dir "load" loadP
  , dir "water" waterP
  , dir "gravity" gravityP
  , dir "stress" (DSettings <$> some (setting "stress" ["material", "safety", "cell", "solver"]))
  , dir "hold" holdP
  , dir "heat" heatP
  , dir "convect" convectP
  , dir "thermal" (DThermalSettings <$> some (setting "thermal" ["material", "cell", "limit", "start", "time", "steps"]))
  , dir "case" (DCase <$> (identifier <?> "load case name"))
  ]
  where
    dir word p = try (keyword word <* notFollowedBy (char '=')) *> p
    whereP = datumWhere <|> (AtBox <$> faceWord)
    datumWhere = do
      _ <- char '@'
      name <- identifier
      face <- optional (try faceWord)
      return (maybe (AtDatum name) (AtDatumFace name) face)
    faceWord = do
      o <- getOffset
      w <- lexeme (some (alphaNumChar <|> char '_' <|> char '+'))
      case faceAnchor w of
        Just v -> return v
        Nothing -> setOffset o *> fail ("'" ++ w ++ "' is not a face anchor; use top, bot, lft, rt, fwd or bak")
    loadP = do
      w <- whereP
      o <- getOffset
      fx <- double <?> "force x in N"
      fy <- double <?> "force y in N"
      fz <- double <?> "force z in N"
      when (fx == 0 && fy == 0 && fz == 0) (setOffset o *> fail "a load needs a nonzero force (N)")
      return (DLoad w (Force (fx, fy, fz)))
    -- Still liquid against a face: the height of its free surface, and its
    -- density in g/cm3 when it is not water.
    waterP = do
      o <- getOffset
      w <- whereP
      case w of
        AtDatum _ -> setOffset o *> fail "water acts on a face; name one (top, bot, lft, rt, fwd, bak), optionally through a datum: water @d lft 70"
        _ -> return ()
      level <- double <?> "height of the liquid surface (z, mm)"
      density <- optional (try (double <?> "liquid density in g/cm3"))
      case density of
        Just d | d <= 0 -> setOffset o *> fail "liquid density must be positive (g/cm3)"
        _ -> return ()
      return (DLoad w (Water level (maybe 1 id density)))
    -- The part's own weight. With no numbers it acts down (0 0 -1 g).
    gravityP = do
      o <- getOffset
      g <- optional (try ((,,) <$> (double <?> "acceleration x in g") <*> (double <?> "acceleration y in g") <*> (double <?> "acceleration z in g")))
      case g of
        Just (0, 0, 0) -> setOffset o *> fail "gravity needs a nonzero acceleration (in g)"
        _ -> return ()
      return (DLoad Everywhere (Gravity (maybe (0, 0, -1) id g)))
    -- The thermal lines of `coscad thermal`. Their place may also be the
    -- whole part: `heat everywhere` is heat generated through the solid and
    -- `convect everywhere` is every exterior face no other line names.
    thermalWhere = (Everywhere <$ keyword "everywhere") <|> whereP
    holdP = do
      o <- getOffset
      w <- thermalWhere
      when (w == Everywhere) (setOffset o *> fail "hold needs a face or a datum: hold bot 60, hold @d lft 60 or hold @d 60")
      t <- double <?> "temperature in C"
      return (DHeat w (Hold t))
    heatP = do
      w <- thermalWhere
      o <- getOffset
      q <- double <?> "heat in W"
      when (q == 0) (setOffset o *> fail "heat needs a nonzero power (W)")
      return (DHeat w (Power q))
    convectP = do
      o <- getOffset
      w <- thermalWhere
      case w of
        AtDatum _ -> setOffset o *> fail "convect acts on a face; name one (top, bot, lft, rt, fwd, bak), optionally through a datum, or write everywhere"
        _ -> return ()
      o' <- getOffset
      film <- double <?> "film coefficient in W/m2K"
      when (film <= 0) (setOffset o' *> fail "the film coefficient must be positive (W/m2K)")
      ambient <- double <?> "surrounding temperature in C"
      return (DHeat w (Convect film ambient))
    setting command keys = do
      o <- getOffset
      -- Backtrack when the next word is not `key=`: it is the next line (a
      -- directive or a definition), not another setting.
      key <- try (identifier <* char '=' <* lookAhead (satisfy (not . isSpace)))
      value <- lexeme (some (satisfy (\c -> not (isSpace c))))
      when (key `notElem` keys) (setOffset o *> fail ("unknown " ++ command ++ " setting '" ++ key ++ "'; use " ++ listOf (map (++ "=") keys)))
      return (key, value)

-- | "a, b or c".
listOf :: [String] -> String
listOf ws = case reverse ws of
  [] -> ""
  [w] -> w
  w : rest -> intercalate ", " (reverse rest) ++ " or " ++ w

-- | The text of the current line up to (not including) the current
-- position: what precedes a lazily-parsed expression, for error quoting.
-- Leading indentation was consumed by the previous lexeme, so it is
-- approximated with spaces (column-accurate for space-indented files).
linePrefix :: SourcePos -> String -> String
linePrefix start matched = replicate (unPos (sourceColumn start) - 1) ' ' ++ matched

-- Parse a variable definition
variableDefinition :: Parser Def
variableDefinition = do
  start <- getSourcePos
  -- '=' must not consume the next definition as its missing expression.
  (pre, name) <- match (identifier <* char '=' <* hspace)
  pos <- getSourcePos
  emptyExpr <- optional (lookAhead (void newline <|> eof <|> void (string "//")))
  case emptyExpr of
    Just _ -> fail ("missing expression after '=' in '" ++ name ++ "'; write " ++ name ++ " = <shape or number>")
    Nothing -> return ()
  expr <- expressionString
  return (Def name expr pos (linePrefix start pre))

-- | The raw source text of an expression, for later parsing with
-- context: the rest of the line, plus any following lines that begin
-- with |> (multi-line pipelines), a boolean glyph (⊕ ⊖ ∩ ...) or `each NAME`
-- (a long polygon, one group of points per line), and every line while a
-- `{` of an `each` group is still open. Newlines are preserved so error
-- positions inside the expression map back to real file lines, and
-- a trailing // comment cannot swallow the continuation lines.
expressionString :: Parser String
expressionString = lexeme (dropWhileEnd isSpace . fst <$> match (firstLine >>= more))
  where
    lineEnd = try (void newline) <|> eof
    -- one line's text, to count its braces (a // comment's are not counted)
    lineText = manyTill anySingle lineEnd
    firstLine = depthAfter 0 <$> lineText
    depthAfter :: Int -> String -> Int
    depthAfter d txt = d + length (filter (== '{') code) - length (filter (== '}') code)
      where code = uncommented txt
    uncommented ('/' : '/' : _) = []
    uncommented (c : r) = c : uncommented r
    uncommented [] = []
    -- comment-only lines may sit between continuation lines
    commentLine = try $ do
      _ <- many (char ' ' <|> char '\t')
      _ <- string "//"
      manyTill anySingle lineEnd
    -- A following line belongs to the expression while a brace is open,
    -- or when it starts with |>, a boolean glyph or `each NAME`.
    more :: Int -> Parser ()
    more depth = (contLine depth >>= more) <|> pure ()
    contLine depth = try $ do
      _ <- many commentLine
      _ <- many (char ' ' <|> char '\t')
      if depth > 0
        then notFollowedBy eof
        else void (lookAhead (string "|>" <|> (pure <$> oneOf "⊕⊛⊖⊝∩⇓⊞↯") <|> try (string "each" <* some (char ' ' <|> char '\t') <* letterChar)))
      depthAfter depth <$> lineText

-- Parse an expression with variable context
parseExpression :: Ctx -> String -> Either String Shape
parseExpression ctx input =
  case parse (sc *> expression ctx <* eof) "" input of
    Left err -> Left (prettyBundle err)
    Right shape -> Right shape

-- | Resolve the numeric bindings among @defs@ (arithmetic over literals
-- and other numeric bindings), returning them and the remaining
-- (shape) definitions. Numbers can only depend on numbers, so they
-- resolve first, in dependency order. A non-finite value is an error at
-- its definition.
numericPhase :: SynMode -> [Def] -> VarTable -> Either String (NumTable, [Def])
numericPhase mode = numericPhaseOwn mode Set.empty

-- | 'numericPhase' in a file that also defines the names @extra@ (its
-- shape definitions), which are not numbers.
numericPhaseOwn :: SynMode -> Set.Set VarName -> [Def] -> VarTable -> Either String (NumTable, [Def])
numericPhaseOwn mode extra defs table0 = go Map.empty Nothing (map withTokens defs)
  where
    own = Set.unions [extra, Set.fromList (map defName defs), Map.keysSet table0]
    -- `fresh` is what the previous round resolved (Nothing: the first
    -- round). A definition is parsed again only when its text mentions a
    -- freshly resolved name; otherwise it would fail exactly as before.
    go nums fresh remaining =
      let step (d, toks)
            | not (retry fresh toks) = (Left (d, toks), Nothing)
            | otherwise = case runAt (defPos d) (defPrefix d) (defExpr d) (sc *> numExpr (topCtx mode table0 nums own Map.empty) <* eof) of
                Right v -> (Right (defName d, v), Nothing)
                -- a numeric definition using ^ or ** is reported as such, not
                -- retried as a shape (which would say "expecting a shape")
                Left e -> (Left (d, toks), if hasUnsupportedOp e || misusedFunction (map defName defs) e then Just e else Nothing)
          attempts = map step remaining
          results = map fst attempts
          found = rights results
          misusedOp = [e | (_, Just e) <- attempts]
       in case misusedOp of
          (e : _) -> Left (prettyBundle e)
          [] -> if null found
            then case [e | (d, _) <- remaining, callsFunction d, Left e <- [runAt (defPos d) (defPrefix d) (defExpr d) (sc *> numExpr (topCtx mode table0 nums own Map.empty) <* eof)]] of
              -- a definition that opens with a function call is a number; its
              -- own error is the one to show, not "undefined variable 'sqrt'"
              (e : _) -> Left (prettyBundle e)
              [] -> Right (nums, map fst remaining)
            else case [d | (d, _) <- remaining, Just v <- [lookup (defName d) found], isNaN v || isInfinite v] of
              (d : _) -> Left (sourcePosPretty (defPos d) ++ ": in '" ++ defName d ++ "': numeric binding must be finite (check division by zero or overflow)")
              [] -> go (foldl' (\acc (n, v) -> Map.insert n v acc) nums found) (Just (Set.fromList (map fst found))) (lefts results)

    callsFunction d = case span (\c -> isAlphaNum c || c == '_') (dropWhile (\c -> isSpace c || c == '(' || c == '-') (defExpr d)) of
      (w, _) -> w `elem` map fst mathFunctions && w `notElem` map defName defs && not (Map.member w table0)

-- | A definition with every name its expression could look up.
withTokens :: Def -> (Def, Set.Set VarName)
withTokens d = (d, identTokens (defExpr d))

-- | Every identifier the parser could read anywhere in @src@: each
-- letter-initial suffix of each run of identifier characters (an
-- over-approximation, which is what scheduling needs).
identTokens :: String -> Set.Set VarName
identTokens src = Set.fromList [t | run <- runs src, t@(c : _) <- tails run, isLetter c]
  where
    identChar c = isAlphaNum c || c == '_' || c `elem` ("₀₁₂₃₄₅₆₇₈₉" :: String)
    runs str = case dropWhile (not . identChar) str of
      [] -> []
      rest -> let (r, more) = span identChar rest in r : runs more

-- | Whether a pending definition must be parsed again this round. A
-- parse reads the tables only for identifiers in its own text, and the
-- tables only grow, so a definition none of whose names changed would
-- fail again exactly as it did: skipping it gives the same rounds, the
-- same results and the same errors as retrying everything.
retry :: Maybe (Set.Set VarName) -> Set.Set VarName -> Bool
retry Nothing _ = True
retry (Just fresh) toks = not (Set.disjoint fresh toks)

-- | Resolve definitions by dependency: each round parses every
-- still-unresolved definition against the table so far; definitions
-- that only fail because they reference not-yet-resolved names are
-- retried next round. When a round makes no progress the remaining
-- failures are classified: real syntax/dimension errors are reported
-- first (all of them, with file:line:col), then references to names
-- that are defined nowhere, and only if neither applies is it a
-- genuine circular dependency.
-- | Also returns the resolved numeric bindings, so callers that
-- re-emit definitions (the words renderer) can print them.
resolveVariables :: SynMode -> [Def] -> VarTable -> Either String (VarTable, NumTable)
resolveVariables mode = resolveProgram mode []

-- | 'resolveVariables' for a file that also has shape definitions. Their
-- bodies are not parsed here: a body is read at each call, with that
-- call's arguments.
resolveProgram :: SynMode -> [(VarName, [VarName], Def)] -> [Def] -> VarTable -> Either String (VarTable, NumTable)
resolveProgram mode shapes varDefs table0 = do
  checkDuplicates
  checkReserved
  checkParams
  (nums, shapeValued) <- numericPhaseOwn mode (Set.fromList (Map.keys funs)) varDefs table0
  go [(d, toks, Nothing) | (d, toks) <- map scheduled shapeValued] table0 nums Nothing
  where
    -- shape definitions take part in the name checks as definitions do
    defs = varDefs ++ [d | (_, _, d) <- shapes]
    funs = Map.fromList [(n, ShapeFun ps (defExpr d) (defPos d) (defPrefix d)) | (n, ps, d) <- shapes]
    known = Set.fromList (map defName defs ++ Map.keys table0)

    -- A definition that calls a shape definition depends on every name the
    -- body reads too, through any definitions that body calls.
    bodyTokens = closure (Map.fromList [(n, identTokens (defExpr d)) | (n, _, d) <- shapes])
    closure m =
      let grow toks = Set.unions (toks : [t | n <- Set.toList toks, Just t <- [Map.lookup n m]])
          m' = Map.map grow m
       in if m' == m then m else closure m'
    scheduled d =
      let (_, toks) = withTokens d
       in (d, Set.unions (toks : [t | n <- Set.toList toks, Just t <- [Map.lookup n bodyTokens]]))

    checkParams = case [ (d, msg) | (n, ps, d) <- shapes, Just msg <- [paramProblem n ps]] of
      ((d, msg) : _) -> Left (sourcePosPretty (defPos d) ++ ": in shape '" ++ defName d ++ "': " ++ msg)
      [] -> Right ()
    paramProblem _ ps = listToMaybe $
      [ "parameter '" ++ p ++ "' is listed twice" | (i, p) <- zip [(0 :: Int) ..] ps, p `elem` take i ps ]
        ++ [ "parameter '" ++ p ++ "' is already a name in this file; pick another name" | p <- ps, p `Set.member` known ]
        ++ [ "parameter '" ++ p ++ "' is a reserved word; pick another name" | p <- ps, p `elem` reservedNames mode || p `elem` map fst mathFunctions ]

    -- Only names dispatched as prefix expressions are reserved. Pipeline
    -- stages and anchor words remain usable as bindings (e.g. x, top).
    checkReserved = case [d | d <- defs, defName d `elem` reservedNames mode || (defName d `Map.member` funs && defName d `elem` map fst mathFunctions)] of
      (d : _) -> Left (sourcePosPretty (defPos d) ++ ": reserved word '" ++ defName d ++ "' cannot be a definition name; pick another name")
      [] -> Right ()

    checkDuplicates =
      case [(a, b) | (i, a) <- zip [(0 :: Int) ..] defs, b <- drop (i + 1) defs, defName a == defName b] of
        ((a, b) : _) ->
          Left (sourcePosPretty (defPos b) ++ ": duplicate definition of '" ++ defName a ++ "' (first defined at " ++ sourcePosPretty (defPos a) ++ ")")
        [] -> case [d | d <- defs, defName d `Map.member` table0] of
          (d : _) -> Left (sourcePosPretty (defPos d) ++ ": '" ++ defName d ++ "' is already the name of a part; pick another name")
          [] -> Right ()

    -- Each round parses the pending definitions against the table so
    -- far; one whose names did not change keeps its last failure (see
    -- 'retry'), so a chain of n definitions costs O(n) parses, not O(n²).
    go [] table nums _ = Right (table, nums)
    go remaining table nums fresh =
      let attempt (d, toks, lastFail) = case lastFail of
            Just f | not (retry fresh toks) -> Left (d, toks, f)
            _ -> case tryResolveVar mode funs known table nums d of
              Right r -> Right r
              Left (_, f) -> Left (d, toks, f)
          results = map attempt remaining
          resolved = rights results
          failed = lefts results
       in if null resolved
            then Left (report [(d, f) | (d, _, f) <- failed])
            else go [(d, toks, Just f) | (d, toks, f) <- failed] (foldl' (\acc (n, sh) -> Map.insert n sh acc) table resolved) nums (Just (Set.fromList (map fst resolved)))

    report failed
      | not (null syntax) = intercalate "\n" syntax
      | not (null undefinedRefs) = intercalate "\n" undefinedRefs
      | otherwise = circularMsg
      where
        syntax = [m | (_, FSyntax m) <- failed]
        undefinedRefs = [m | (_, FMissing v m) <- failed, not (v `Set.member` known)]
        missingOf = Map.fromList [(defName d, v) | (d, FMissing v _) <- failed]
        onCycle start = walk (Map.size missingOf) (Map.lookup start missingOf)
          where
            walk :: Int -> Maybe VarName -> Bool
            walk 0 _ = False
            walk _ Nothing = False
            walk n (Just v)
              | v == start = True
              | otherwise = walk (n - 1) (Map.lookup v missingOf)
        cyc = [d | (d, FMissing _ _) <- failed, onCycle (defName d)]
        members = if null cyc then map fst failed else cyc
        circularMsg =
          "circular dependency: these definitions refer to each other and can never be resolved:\n"
            ++ intercalate "\n" ["  " ++ defName d ++ "  (" ++ sourcePosPretty (defPos d) ++ ")" | d <- members]
