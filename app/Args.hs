-- | The one argument parser every coscad command uses.
--
-- coscad 1.x matched each command's argument list with its own pattern
-- (@[f, "-o", o]@, @["-o", o, f]@, a positional @--bonded@, @--layout=@ only
-- in the @=@ form), so each command had a slightly different grammar and
-- only @validate@ refused unknown flags. 2.0 describes every command as data
-- ('Command': its positional arguments and its 'Opt's) and parses all of them
-- with the same rules:
--
-- * options may appear anywhere, before or after the files;
-- * a value can be given as @--flag VALUE@ or @--flag=VALUE@ (a two-value
--   option such as @--at X Y@ takes @--at=X,Y@);
-- * an unknown option, a repeated option, a missing value, or a value given
--   to a switch is an error that names the command's @--help@;
-- * @-h@/@--help@ anywhere prints that command's help on stdout;
-- * @--@ ends the options, so a file whose name starts with @-@ still works.
--
-- Why not optparse-applicative: it would be the first new dependency in the
-- pinned freeze file for a binary released on three platforms, and its
-- failure output (its own usage block on stderr, "Invalid option" without
-- the @Error:@ prefix) does not follow coscad's contract that a failure is
-- one @Error: ...@ line on stderr with exit 1, which the editor extension and
-- the Sol scripts read. Adapting its error and help rendering would take
-- more code than these rules, which fit in this module.
module Args
  ( Opt (..)
  , Command (..)
  , Parsed
  , Outcome (..)
  , parseCommand
  , switch
  , value
  , values
  , positionals
  , commandHelp
  ) where

import Data.List (find, intercalate, isPrefixOf)
import Data.Maybe (isJust)

-- | One option. The first name is canonical; the rest are aliases (@-o@ for
-- @--output@). 'optArgs' are the value names: none for a switch, one for
-- most options, two for @--at X Y@.
data Opt = Opt
  { optNames :: [String]
  , optArgs :: [String]
  , optHelp :: String
  }

-- | A command: its name as typed (@"stl"@, @"analyze gears"@), the synopsis
-- of its positional arguments, how many it takes (minimum, maximum), its
-- options, a one-line summary and any further help lines.
data Command = Command
  { cmdName :: String
  , cmdSynopsis :: String
  , cmdArity :: (Int, Maybe Int)
  , cmdOpts :: [Opt]
  , cmdSummary :: String
  , cmdDetails :: [String]
  }

-- | Parsed options (by canonical name, with their values) and positionals.
data Parsed = Parsed [(String, [String])] [String]

data Outcome = ShowHelp | Run Parsed

-- | Parse one command's arguments (everything after the command name).
parseCommand :: Command -> [String] -> Either String Outcome
parseCommand cmd = go [] []
  where
    seeHelp = " (see coscad " ++ cmdName cmd ++ " --help)"
    go opts pos args = case args of
      [] -> finish (reverse opts) (reverse pos)
      ("--" : rest) -> finish (reverse opts) (reverse pos ++ rest)
      (a : rest)
        | a `elem` ["-h", "--help"] -> Right ShowHelp
        | isOption a -> do
            let (name, inline) = splitInline a
            o <- maybe (Left (cmdName cmd ++ ": unknown option " ++ name ++ seeHelp)) Right
                   (find ((name `elem`) . optNames) (cmdOpts cmd))
            let canonical = case optNames o of
                  (n : _) -> n
                  [] -> name
                arity = length (optArgs o)
            if isJust (lookup canonical opts)
              then Left (cmdName cmd ++ ": " ++ canonical ++ " given more than once" ++ seeHelp)
              else pure ()
            (vals, rest') <- takeValues o canonical arity inline rest
            go ((canonical, vals) : opts) pos rest'
        | otherwise -> go opts (a : pos) rest
    -- "-" alone and negative numbers are not options; they only ever appear
    -- as option values, which takeValues consumes before we get here.
    isOption a = "-" `isPrefixOf` a && length a > 1 && not (isNumber a)
    isNumber s = case reads s :: [(Double, String)] of
      [(_, "")] -> True
      _ -> False
    splitInline a
      | "--" `isPrefixOf` a, (n, '=' : v) <- break (== '=') a = (n, Just v)
      | otherwise = (a, Nothing)
    takeValues o canonical arity inline rest = case (arity, inline) of
      (0, Nothing) -> Right ([], rest)
      (0, Just _) -> Left (cmdName cmd ++ ": " ++ canonical ++ " takes no value" ++ seeHelp)
      (1, Just v) -> Right ([v], rest)
      (n, Just v) -> let vs = splitOn ',' v in
        if length vs == n then Right (vs, rest)
        else Left (cmdName cmd ++ ": " ++ canonical ++ " needs " ++ unwords (optArgs o) ++ " (or " ++ canonical ++ "=" ++ intercalate "," (optArgs o) ++ ")" ++ seeHelp)
      (n, Nothing) ->
        let (vs, rest') = splitAt n rest in
        -- a missing value must not silently swallow the next option
        if length vs == n && not (any ("--" `isPrefixOf`) vs) then Right (vs, rest')
        else Left (cmdName cmd ++ ": " ++ canonical ++ " needs " ++ unwords (optArgs o) ++ seeHelp)
    finish opts pos =
      let (lo, hi) = cmdArity cmd
          n = length pos
      in if n < lo || maybe False (n >) hi
           then Left (cmdName cmd ++ " takes " ++ cmdSynopsis cmd ++ seeHelp)
           else Right (Run (Parsed opts pos))
    splitOn c s = case break (== c) s of
      (x, []) -> [x]
      (x, _ : more) -> x : splitOn c more

-- | Was the switch given?
switch :: String -> Parsed -> Bool
switch name (Parsed opts _) = isJust (lookup name opts)

-- | The value of a one-value option.
value :: String -> Parsed -> Maybe String
value name (Parsed opts _) = case lookup name opts of
  Just (v : _) -> Just v
  _ -> Nothing

-- | All values of an option (two for @--at X Y@).
values :: String -> Parsed -> Maybe [String]
values name (Parsed opts _) = lookup name opts

positionals :: Parsed -> [String]
positionals (Parsed _ pos) = pos

-- | @coscad <command> --help@.
commandHelp :: Command -> [String]
commandHelp cmd =
  [ "Usage: coscad " ++ cmdName cmd ++ " " ++ cmdSynopsis cmd ++ (if null (cmdOpts cmd) then "" else " [options]")
  , ""
  , "  " ++ cmdSummary cmd
  ] ++ (if null (cmdDetails cmd) then [] else "" : map ("  " ++) (cmdDetails cmd))
    ++ [ "", "Options:" ]
    ++ map optLine (cmdOpts cmd ++ [Opt ["--help", "-h"] [] "show this help"])
    ++ [ "", "Options take their value as --flag VALUE or --flag=VALUE and may come before or after the files." ]
  where
    optLine o =
      let names = intercalate ", " (reverse (optNames o))
          left = names ++ concatMap (' ' :) (optArgs o)
      in "  " ++ left ++ replicate (max 2 (28 - length left)) ' ' ++ optHelp o
