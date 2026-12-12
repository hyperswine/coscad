-- | Parser core: contexts and syntax modes, the lexer, numeric
-- parsers, anchor/frame references and reserved words. Shared by the
-- expression grammar and the program layer; it imports no parser code.
module Coscad.Parser.Core
  ( Parser
  , SynMode (..)
  , Ctx (..)
  , ShapeFun (..)
  , topCtx
  , maxShapeDepth
  , runAt
  , undefinedVarIn
  , prettyBundle
  , glyphOK
  , simpleOK
  , VarName
  , VarTable
  , NumTable
  , sc
  , lexeme
  , symbol
  , keyword
  , identifier
  , double
  , trim
  , num
  , numExpr
  , numName
  , mathFunctions
  , mathErrPfx
  , indexed
  , letBinding
  , letValue
  , srcPos
  , unsupportedOpPfx
  , arg
  , revolveSegs
  , anchorVec
  , pointRef
  , frameRef
  , tuple3
  , undefPfx
  , reservedNames
  ) where

import Coscad.Geometry (PointRef (..))
import Coscad.Shape
import Coscad.Stdlib (standardNames)
import Coscad.Validate (maxSides)
import Control.Monad (when)
import Data.Char (isSpace)
import Data.List (dropWhileEnd, intercalate, isInfixOf, isPrefixOf)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (listToMaybe)
import qualified Data.Set as Set
import qualified Data.Map as Map
import Data.Void (Void)
import Text.Megaparsec
import Text.Megaparsec.Char
import qualified Text.Megaparsec.Char.Lexer as L

-- | Syntax mode, chosen by a pragma on the first code line of a file:
--   !glyph  — glyph operators/shapes (plus legacy lowercase words)
--   !simple — ASCII word set: Translate/Rotate/Scale/Mirror (with .x/.y/.z
--             and (x, y, z) tuple forms), Hull/Intersect/Minkowski/Offset,
--             capitalized shape words, and '*' / '-' for union / difference.
-- No pragma = legacy mode: both sets accepted (backwards compatible).
-- '$' (Haskell-style loose application) and |> pipelines work in ALL modes.
data SynMode = ModeLegacy | ModeGlyph | ModeSimple deriving (Eq, Show)

-- | @cOwn@ is every name the file defines (resolved yet or not), so that
-- a name's meaning never depends on the order definitions resolve in.
-- @cNums@ is what a number's name means here: the file's numbers plus any
-- index or local in scope. @cFile@ is the file's numbers alone, which is
-- all a shape definition's body sees besides its own parameters.
-- @cFileVars@ is the same for shapes: the file's shapes without any local
-- shape a @let@ put into @cVars@ (see 'letValue').
-- @cDepth@ counts shape definitions being expanded around this point.
data Ctx = Ctx
  { cMode :: SynMode
  , cVars :: VarTable
  , cNums :: NumTable
  , cOwn :: Set.Set VarName
  , cFile :: NumTable
  , cFileVars :: VarTable
  , cFuns :: Map.Map VarName ShapeFun
  , cDepth :: Int
  }

-- | A shape definition, `NAME = shape (a, b) BODY`: its parameters and
-- the body's source text. Numbers are evaluated while parsing, so a call
-- is the body read again with the parameters bound, as `repeat` reads its
-- body once per index.
data ShapeFun = ShapeFun
  { sfParams :: [VarName]
  , sfBody :: String
  , sfPos :: SourcePos -- of the body's first character
  , sfPrefix :: String -- text before the body on its first line (error display)
  }

-- | The context at the top of a definition: no index or local in scope.
topCtx :: SynMode -> VarTable -> NumTable -> Set.Set VarName -> Map.Map VarName ShapeFun -> Ctx
topCtx mode vars nums own funs = Ctx mode vars nums own nums vars funs 0

-- | How deep shape definitions may call one another. A definition has no
-- way to stop calling itself, so reaching this depth means a cycle.
maxShapeDepth :: Int
maxShapeDepth = 64

-- | If a parse failed only because an identifier was not in the table,
-- return that identifier.
undefinedVarIn :: ParseErrorBundle String Void -> Maybe VarName
undefinedVarIn b =
  listToMaybe
    [ takeWhile (/= '\'') (drop (length undefPfx + 1) m)
    | FancyError _ fs <- NE.toList (bundleErrors b)
    , ErrorFail m <- Set.toList fs
    , undefPfx `isPrefixOf` m
    ]

-- | Run a parser on a fragment of source text as if it sat at `pos` in
-- the original file, so error positions and the quoted line are right.
runAt :: SourcePos -> String -> String -> Parser a -> Either (ParseErrorBundle String Void) a
runAt pos prefix input p = snd (runParser' p st)
  where
    st =
      State
        { stateInput = input
        , stateOffset = 0
        , statePosState =
            PosState
              { pstateInput = input
              , pstateOffset = 0
              , pstateSourcePos = pos
              , pstateTabWidth = defaultTabWidth
              , pstateLinePrefix = prefix
              }
        , stateParseErrors = []
        }

-- | Render a parse error as `file:line:col: message` on the first line,
-- followed by the source excerpt and caret. Every CoScad diagnostic
-- therefore starts with a position and the reason on one line, which is
-- what editors and pipelines match on; the excerpt is for humans.
prettyBundle :: ParseErrorBundle String Void -> String
prettyBundle bundle =
  case lines (errorBundlePretty bundle) of
    (header : rest) ->
      let (excerpt, msg) = span isExcerpt rest
          reason = intercalate "; " (filter (not . null) (map (dropWhileEnd isSpace) msg))
       in dropWhileEnd isSpace (unlines ((header ++ " " ++ reason) : excerpt))
    [] -> ""
  where
    isExcerpt l = case dropWhile isSpace l of
      '|' : _ -> True
      cs -> let (digits, after) = span (`elem` "0123456789") cs in not (null digits) && take 1 (dropWhile isSpace after) == "|"


glyphOK, simpleOK :: Ctx -> Bool
glyphOK c = cMode c /= ModeSimple
simpleOK c = cMode c /= ModeGlyph

undefPfx :: String
undefPfx = "undefined variable "

type VarName = String

type VarTable = Map.Map VarName Shape

-- | Numeric bindings: `w = 20`, `r = w / 2 - 1`
type NumTable = Map.Map VarName Double

type Parser = Parsec Void String

-- Lexer helpers
sc :: Parser ()
sc = L.space space1 lineComment blockComment
  where
    lineComment = L.skipLineComment "//"
    blockComment = empty

lexeme :: Parser a -> Parser a
lexeme = L.lexeme sc

symbol :: String -> Parser String
symbol = L.symbol sc

-- | Identifier-like keyword (e.g. "xcyl") that must not be a prefix of a
-- longer identifier, so user variables like "xcyl2" still work.
keyword :: String -> Parser String
keyword s = lexeme $ try (string s <* notFollowedBy (alphaNumChar <|> char '_'))

identifier :: Parser String
identifier = lexeme $ do
  first <- letterChar
  rest <- many (alphaNumChar <|> char '_' <|> subscriptChar)
  return (first : rest)
  where
    subscriptChar = oneOf "₀₁₂₃₄₅₆₇₈₉"

double :: Parser Double
double = lexeme $ L.signed sc (try L.float <|> fromIntegral <$> (L.decimal :: Parser Integer))

-- NUMBERS -------------------------------------------------------
-- A numeric argument is a single atom: a literal, a numeric binding's
-- name, a parenthesized arithmetic expression, or a negated atom.
--   box w (h / 2) t      χ (w / 2 + 1) part      ● -r
-- Arithmetic (+ - * /, parens, unary minus) lives inside parentheses
-- or on the right-hand side of a numeric definition, so juxtaposed
-- arguments stay unambiguous.
num :: Ctx -> Parser Double
num ctx = do
  o <- getOffset
  unicodeMinus <- optional (lookAhead (char '−'))
  case unicodeMinus of
    Just _ -> fail "Unicode minus U+2212 is not a numeric sign; replace it with '-'"
    Nothing -> return ()
  v <- choice
    [ do
        _ <- char '-'
        spaced <- optional (lookAhead spaceChar)
        case spaced of
          Just _ -> setOffset o *> fail "a negative argument must touch its operand: use -2 or -w; write (w - 2) for subtraction"
          Nothing -> negate <$> num ctx
    , try double
    , try (between (symbol "(") (symbol ")") (numExpr ctx))
    , try (numName ctx)
    ] <?> "a number (literal, numeric binding, or parenthesized arithmetic)"
  if isNaN v || isInfinite v
    then setOffset o *> fail "numeric argument must be finite (check division by zero or overflow)"
    else return v

numExpr :: Ctx -> Parser Double
numExpr ctx = do
  t <- term
  rest <- many ((,) <$> (symbol "+" <|> symbol "-") <*> term)
  unsupportedOperator
  return (foldl (\a (o, b) -> if o == "+" then a + b else a - b) t rest)
  where
    -- `^` and `**` look like arithmetic but are not operators here; say so
    -- instead of letting the shape parser report "expecting a shape".
    unsupportedOperator = do
      o <- getOffset
      op <- optional (lookAhead (string "**" <|> string "^"))
      case op of
        Just w -> setOffset o *> fail (unsupportedOpPfx ++ "'" ++ w ++ "' is not an arithmetic operator; numbers use + - * / and parentheses (write w * w for w squared)")
        Nothing -> return ()
    term = do
      f <- factor
      -- `**` is not multiplication; leave it for unsupportedOperator
      rest <- many ((,) <$> (lexeme (try (string "*" <* notFollowedBy (char '*'))) <|> symbol "/") <*> factor)
      return (foldl (\a (o, b) -> if o == "*" then a * b else a / b) f rest)
    factor = (symbol "-" *> (negate <$> factor)) <|> atom
    atom =
      choice
        [ lexeme (try L.float <|> fromIntegral <$> (L.decimal :: Parser Integer))
        , between (symbol "(") (symbol ")") (numExpr ctx)
        , mathCall ctx
        , numName ctx
        ]
        <?> "a number, a numeric binding, a function or '('"

-- | Built-in numeric functions, applied by juxtaposition inside
-- arithmetic: @sqrt 2@, @r * cos (i * 30)@, @atan2 dy dx@. Each
-- argument is one atom, as for shapes. Angles are in degrees, like the
-- rotations. @pi@ takes no argument.
mathFunctions :: [(String, (Int, [Double] -> Double))]
mathFunctions =
  [ ("pi", (0, const pi))
  , ("sqrt", (1, one sqrt))
  , ("abs", (1, one abs))
  , ("sin", (1, one (sin . rad)))
  , ("cos", (1, one (cos . rad)))
  , ("tan", (1, one (tan . rad)))
  , ("asin", (1, one (deg . asin)))
  , ("acos", (1, one (deg . acos)))
  , ("atan", (1, one (deg . atan)))
  , ("floor", (1, one (fromInteger . floor)))
  , ("ceil", (1, one (fromInteger . ceiling)))
  , ("round", (1, one (fromInteger . roundHalfUp)))
  , ("atan2", (2, two (\y x -> deg (atan2 y x))))
  , ("hypot", (2, two (\a b -> sqrt (a * a + b * b))))
  , ("min", (2, two min))
  , ("max", (2, two max))
  , ("pow", (2, two (**)))
  , ("mod", (2, two (\a b -> a - b * fromInteger (floor (a / b)))))
  ]
  where
    rad d = d * pi / 180
    deg r = r * 180 / pi
    roundHalfUp :: Double -> Integer
    roundHalfUp v = floor (v + 0.5)
    one f xs = case xs of
      [a] -> f a
      _ -> 0 / 0
    two f xs = case xs of
      [a, b] -> f a b
      _ -> 0 / 0

-- | A function call. A binding of the same name (a file may define
-- @floor = 3@) is that binding, not the function. Once the name is read
-- as a function the call is committed, so a bad argument is reported at
-- the argument.
mathCall :: Ctx -> Parser Double
mathCall ctx = do
  o <- getOffset
  (name, arity, f) <- try $ do
    n <- identifier
    -- not a function: fail where the name starts, so the error that
    -- survives is the binding lookup's
    case lookup n mathFunctions of
      Just (a, g) | not (Map.member n (cNums ctx) || Map.member n (cVars ctx) || Set.member n (cOwn ctx)) -> return (n, a, g)
      _ -> setOffset o *> empty
  args <- region (tag name) (mapM (\k -> arg ctx (mathErrPfx ++ name) (argName arity k)) [1 .. arity])
  let v = f args
  if isNaN v || isInfinite v
    then setOffset o *> fail (mathErrPfx ++ name ++ ": " ++ name ++ " " ++ unwords (map show args) ++ " is not a finite number")
    else return v
  where
    argName arity k = if arity == 1 then "numeric" else ["first", "second"] !! (k - 1)
    -- An error inside an argument names the function, except one about a
    -- name that may simply not be resolved yet (the definition is retried).
    tag fname (FancyError at fs) = FancyError at (Set.map (nameCall fname) fs)
    tag _ e = e
    nameCall fname (ErrorFail m)
      | undefPfx `isPrefixOf` m || mathErrPfx `isPrefixOf` m || "is a shape" `isInfixOf` m = ErrorFail m
      | otherwise = ErrorFail (mathErrPfx ++ fname ++ ": " ++ m)
    nameCall _ e = e

-- | Prefix of every error raised by a call to a numeric function, followed
-- by the function's name; the numeric phase reports these directly.
mathErrPfx :: String
mathErrPfx = "numeric function "

-- | @NAME COUNT@ and then a body parsed once for each index value
-- 0 .. COUNT-1, with NAME bound to that value as a number inside the
-- body. Numbers are evaluated as they are parsed, so repetition is the
-- same source text read again under a different binding.
indexed :: Ctx -> String -> (Ctx -> Parser a) -> Parser [a]
indexed ctx form body = do
  name <- localName ctx form "index"
  co <- getOffset
  n <- arg ctx form "count"
  when (n < 1 || n /= fromInteger (truncate n)) (setOffset co *> fail (form ++ " count must be a whole number, 1 or more (got " ++ show n ++ ")"))
  st <- getParserState
  mapM (\i -> setParserState st *> body ctx {cNums = Map.insert name (fromIntegral i) (cNums ctx)}) [0 .. (round n :: Int) - 1]

-- | @NAME VALUE@ after @let@: the context with NAME bound to that number,
-- for whatever the caller parses next (a shape, or the rest of a group of
-- polygon points). The value is one atom and may use enclosing indices and
-- earlier locals.
letBinding :: Ctx -> Parser Ctx
letBinding ctx = do
  name <- localName ctx "let" "name"
  v <- arg ctx "let" "value"
  return ctx {cNums = Map.insert name v (cNums ctx)}

-- | @NAME VALUE@ after @let@ in a shape position, where VALUE is a number
-- or a shape. The number is tried first, and only a value that does not
-- parse as a number falls back to a shape: a shape cannot start the way a
-- number does (a digit, a sign, a numeric name or a parenthesised sum), so
-- nothing is ambiguous and every existing @let@ reads exactly as before.
-- The caller passes the shape atom parser because this module cannot import
-- the grammar. A local shape goes into 'cVars' for the body; 'cFileVars' is
-- left alone so that a shape definition called from the body still sees only
-- the file's shapes, as it does not see the caller's local numbers.
letValue :: Ctx -> Parser Shape -> Parser Ctx
letValue ctx shapeAtom = do
  name <- localName ctx "let" "name"
  -- try, so a failed number leaves the input untouched for the shape parser
  number <- observing (try (arg ctx "let" "value"))
  case number of
    Right v -> return ctx {cNums = Map.insert name v (cNums ctx)}
    Left numErr -> do
      shape <- observing shapeAtom
      case shape of
        Right s -> return ctx {cVars = Map.insert name s (cVars ctx)}
        -- Both failed. Keep the number's message (the one every let had before
        -- shapes were allowed, e.g. "let is missing or has an invalid value")
        -- unless the shape parser got further, which means the value was meant
        -- as a shape and its own error is the useful one.
        Left shapeErr -> parseError (if errorOffset shapeErr > errorOffset numErr then shapeErr else numErr)

-- | A name introduced inside an expression (an index or a local). It must
-- not be a name the file defines or one already in scope, so that a name
-- means one thing wherever it is read.
localName :: Ctx -> String -> String -> Parser VarName
localName ctx form what = do
  o <- getOffset
  name <- identifier <?> ("a name after " ++ form)
  when (Map.member name (cVars ctx) || Map.member name (cNums ctx) || Set.member name (cOwn ctx))
    (setOffset o *> fail (form ++ " " ++ what ++ " '" ++ name ++ "' is already a name in this file or in an enclosing repeat, each or let; pick another name"))
  return name

-- | Where the next token starts, for attachment nodes (see 'SrcPos').
-- Definitions are parsed at their own position in the file ('runAt'),
-- so this is the real line and column.
srcPos :: Parser SrcPos
srcPos = (\p -> Just (unPos (sourceLine p), unPos (sourceColumn p))) <$> getSourcePos

-- | Prefix of the error for `^` / `**`; the numeric phase reports it
-- directly rather than retrying the definition as a shape.
unsupportedOpPfx :: String
unsupportedOpPfx = "unsupported operator: "

-- | A numeric binding by name; a shape's name here is its own error.
numName :: Ctx -> Parser Double
numName ctx = do
  o <- getOffset
  n <- identifier
  case Map.lookup n (cNums ctx) of
    Just v -> return v
    Nothing
      | Map.member n (cVars ctx) -> setOffset o *> fail ("'" ++ n ++ "' is a shape, not a number")
      | otherwise -> setOffset o *> fail (undefPfx ++ "'" ++ n ++ "'")

-- Name a missing parameter, while preserving undefined-name and numeric errors.
arg :: Ctx -> String -> String -> Parser Double
arg ctx form param = do
  off <- getOffset
  result <- observing (num ctx)
  case result of
    Right n -> return n
    Left e@FancyError {} -> parseError e
    Left _ -> setOffset off *> fail (form ++ " is missing or has an invalid " ++ param ++ " argument")

-- | A revolve segment count: a whole number from 3 to maxSides.
-- Positioned here so the error points at the count, not the profile.
revolveSegs :: Ctx -> Parser Int
revolveSegs ctx = do
  off <- getOffset
  n <- num ctx
  if n >= 3 && n <= fromIntegral maxSides && n == fromInteger (truncate n)
    then return (round n)
    else setOffset off *> fail ("revolve segments must be a whole number from 3 to " ++ show maxSides)

-- | Anchor vector: words like top/bot/lft/rt/fwd/bak/ctr, combinable
-- with '+', e.g. "top+rt" for the top-right edge.
anchorVec :: Parser (Double, Double, Double)
anchorVec = do
  o <- getOffset
  ws <- sepBy1 anchorWord (symbol "+")
  let (xs, ys, zs) = unzip3 ws
      repeatedAxis vs = length (filter (/= 0) vs) > 1
      invalid = any repeatedAxis [xs, ys, zs] || (length ws > 1 && (0, 0, 0) `elem` ws)
  if invalid
    then setOffset o *> fail "invalid anchor combination: choose at most one direction per axis; use ctr alone"
    else return (sum xs, sum ys, sum zs)
  where
    anchorWord =
      choice
        [ (0, 0, 1) <$ (keyword "top" <|> keyword "up"),
          (0, 0, -1) <$ (keyword "bot" <|> keyword "dn" <|> keyword "down"),
          (1, 0, 0) <$ (keyword "rt" <|> keyword "right"),
          (-1, 0, 0) <$ (keyword "lft" <|> keyword "left"),
          (0, -1, 0) <$ (keyword "fwd" <|> keyword "front"),
          (0, 1, 0) <$ (keyword "bak" <|> keyword "back"),
          (0, 0, 0) <$ (keyword "ctr" <|> keyword "center")
        ]

-- Named references are explicit, so bindings and anchor words keep their
-- existing meanings in all syntax modes.
pointRef :: Parser PointRef
pointRef = (symbol "@" *> (NamedPoint <$> identifier)) <|> (BoxPoint <$> anchorVec)

-- | @name, or a dotted path through assembly instance aliases (@q.b).
frameRef :: Parser String
frameRef = symbol "@" *> lexeme (intercalate "." <$> ((:) <$> rawIdent <*> many (try (char '.' *> rawIdent)))) <?> "oriented frame reference (@name or @instance.name)"
  where
    rawIdent = (:) <$> letterChar <*> many (alphaNumChar <|> char '_' <|> oneOf "₀₁₂₃₄₅₆₇₈₉")

-- | A comma tuple: (x, y, z)
tuple3 :: Ctx -> Parser (Double, Double, Double)
tuple3 ctx = between (symbol "(") (symbol ")") $ do
  a <- num ctx
  _ <- symbol ","
  b <- num ctx
  _ <- symbol ","
  c <- num ctx
  return (a, b, c)

-- | Keywords that take precedence over variable lookup in this mode.
reservedNames :: SynMode -> [String]
reservedNames mode =
  standardNames ++ ["pi", "repeat", "let", "sweep", "cube", "box", "sphere", "cyl", "tube", "torus", "wedge", "xcyl", "ycyl", "zcyl", "frustum", "pillar", "spike", "prism", "block", "poly", "loft"]
    ++ if mode == ModeGlyph then [] else
      [ "Sphere", "Cube", "Box", "Cylinder", "Cone", "Tube", "Torus", "Wedge"
      , "Prismoid", "Circle", "Triangle", "Pentagon", "Bezier"
      , "Translate", "Rotate", "Scale", "Mirror", "Extrude", "Revolve", "Loft", "Anchor"
      , "Hull", "Union", "Intersect", "Minkowski", "Offset"
      ]

-- Utility functions
trim :: String -> String
trim = f . f
  where
    f = reverse . dropWhile isSpace
