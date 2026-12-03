-- |
-- Module      : Curly.FromHs.Cpp
-- Description : A module with preprocessor directives, cut at the directives
--
-- curly accepts a directive between the items of a sequence and reads the
-- items of every branch.  from-hs follows that for the outermost sequence:
-- a file is cut at its directive lines, every piece in between has to be a
-- run of complete top-level items (header pragmas, the module header,
-- imports, declarations) and is converted on its own, and the directive
-- lines are copied between the results.
--
-- This module is the textual part: finding the directives, the pieces, the
-- macros a file defines, and a description of where a directive stands when
-- it is not between top-level items.  It has no dependency on GHC.
module Curly.FromHs.Cpp
  ( Piece (..)
  , splitPieces
  , isDirective
  , blankDirectives
  , Macro (..)
  , macrosOf
  , riskyMacros
  , mentions
  , includesOf
  , enclosingConstruct
  , Directive
  , directivesOf
  , directiveDepth
  , Region (..)
  , regions
  , chunkAround
  , looseMinus
  ) where

import Data.Char (isAlphaNum, isSpace)
import Data.Text (Text)
import qualified Data.Text as T

-- | A run of directive lines, or the lines between two such runs.  The
-- number is the line of the first line, from 1.
data Piece
  = Directives Int [Text]
  | Code Int [Text]
  deriving (Eq, Show)

directiveNames :: [Text]
directiveNames =
  ["if", "ifdef", "ifndef", "elif", "else", "endif", "define", "undef", "include", "error", "warning", "line", "pragma"]

-- | A preprocessor directive, by the rule of curly's lexer: @#@ in the
-- first column, blanks, and the name of a directive.
isDirective :: Text -> Bool
isDirective l = case T.uncons l of
  Just ('#', rest) ->
    let (name, after) = T.span isAlphaNum (T.dropWhile (\c -> c == ' ' || c == '\t') rest)
    in name `elem` directiveNames && maybe True (\(c, _) -> not (c == '_' || c == '\'')) (T.uncons after)
  _ -> False

-- | The lines of a file with a flag: is the line (part of) a directive?  A
-- directive that ends in a backslash continues on the next line.
flagged :: [Text] -> [(Bool, Text)]
flagged = go False
  where
    go _ [] = []
    go continued (l : ls)
      | continued || isDirective l = (True, l) : go (continues l) ls
      | otherwise = (False, l) : go False ls
    continues l = "\\" `T.isSuffixOf` T.dropWhileEnd (== '\r') l

splitPieces :: Text -> [Piece]
splitPieces src = go 1 (flagged (T.lines src))
  where
    go _ [] = []
    go n ls@((d, _) : _) =
      let (run, rest) = span ((== d) . fst) ls
          piece = (if d then Directives else Code) n (map snd run)
      in piece : go (n + length run) rest

-- | The text with every directive line emptied; the other lines keep their
-- numbers.
blankDirectives :: Text -> Text
blankDirectives src = T.unlines [if d then "" else l | (d, l) <- flagged (T.lines src)]

-- | A macro defined by a @#define@.
data Macro = Macro
  { mcName   :: Text
  , mcParams :: Bool   -- ^ defined with a parameter list
  , mcAtom   :: Bool   -- ^ the body is a single name or literal
  } deriving (Eq, Show)

-- | The macros that the directives of a text define.
macrosOf :: Text -> [Macro]
macrosOf src = concatMap define (joined (flagged (T.lines src)))
  where
    -- a directive with its continuation lines, as one line
    joined [] = []
    joined ((True, l) : rest)
      | isDirective l =
          let (more, rest') = continuation l rest
          in T.unwords (map dropBackslash (l : more)) : joined rest'
    joined (_ : rest) = joined rest
    continuation l rest
      | "\\" `T.isSuffixOf` T.dropWhileEnd (== '\r') l, ((True, next) : rest') <- rest =
          let (more, rest'') = continuation next rest' in (next : more, rest'')
      | otherwise = ([], rest)
    dropBackslash l = let t = T.dropWhileEnd (== '\r') l in maybe t id (T.stripSuffix "\\" t)
    define l = case T.stripPrefix "define" (T.stripStart (T.drop 1 l)) of
      Just rest | Just (c, _) <- T.uncons rest, isSpace c ->
        let (name, after) = T.span isNameChar (T.stripStart rest)
            params = "(" `T.isPrefixOf` after
            body = T.strip (if params then T.drop 1 (T.dropWhile (/= ')') after) else after)
            atom = not (T.null body) && T.all (\c -> isNameChar c || c == '.' || c == '#') body
        in [Macro name params atom | not (T.null name)]
      _ -> []

isNameChar :: Char -> Bool
isNameChar c = isAlphaNum c || c == '_' || c == '\''

-- | The macros that do not stand for a single token: text that uses one of
-- them reads differently before and after the preprocessor.
riskyMacros :: [Macro] -> [Text]
riskyMacros ms = [mcName m | m <- ms, mcParams m || not (mcAtom m)]

-- | Does the text use one of the names as a whole word?
mentions :: [Text] -> Text -> Bool
mentions names t = not (null names) && any (`elem` names) (identifiers t)
  where
    identifiers s = case T.break isNameChar s of
      (_, rest) | T.null rest -> []
                | otherwise -> let (w, more) = T.span isNameChar rest in w : identifiers more

-- | The files named by @#include "file"@ directives.
includesOf :: Text -> [Text]
includesOf src =
  [ T.takeWhile (/= '"') (T.drop 1 arg)
  | (True, l) <- flagged (T.lines src), isDirective l
  , Just rest <- [T.stripPrefix "include" (T.stripStart (T.drop 1 l))]
  , let arg = T.stripStart rest
  , "\"" `T.isPrefixOf` arg ]

-- | What a line is inside of, for a message: the kind of the top-level item
-- that starts last before the line.
enclosingConstruct :: [Text] -> Int -> Text
enclosingConstruct ls line = go (reverse (take (line - 1) (flagged ls)))
  where
    go [] = "the file header"
    go ((True, _) : rest) = go rest
    go ((False, l) : rest) = case T.uncons l of
      Nothing -> go rest
      Just (c, _)
        | isSpace c || c `elem` (")]},|=" :: String) -> go rest
        | "--" `T.isPrefixOf` l -> go rest
        | "{-#" `T.isPrefixOf` l -> "a pragma"
        | "{-" `T.isPrefixOf` l || "-}" `T.isSuffixOf` T.stripEnd l -> "a comment"
        | otherwise -> case T.takeWhile isNameChar l of
            "module" -> "the module header"
            "import" -> "an import"
            "data" -> "a data declaration"
            "newtype" -> "a data declaration"
            "type" -> "a type declaration"
            "class" -> "a class declaration"
            "instance" -> "an instance declaration"
            "foreign" -> "a foreign declaration"
            _ -> "a function or value definition"

-- | A directive: its first line, and its lines (continuation lines included).
type Directive = (Int, [Text])

-- | The directives of a run of directive lines that starts at the given line.
directivesOf :: Int -> [Text] -> [Directive]
directivesOf _ [] = []
directivesOf n (l : ls) =
  let (more, rest) = break isDirective ls
  in (n, l : more) : directivesOf (n + 1 + length more) rest

-- | What a directive does to the nesting of conditionals: it opens one,
-- closes one, or continues the one that is open ('Nothing' for @#else@ and
-- @#elif@); other directives leave it alone.
directiveDepth :: Directive -> Maybe Int
directiveDepth (_, ls) = case ls of
  (l : _) -> case T.takeWhile isAlphaNum (T.dropWhile (\c -> c == ' ' || c == '\t') (T.drop 1 l)) of
    name | name `elem` ["if", "ifdef", "ifndef"] -> Just 1
         | name == "endif" -> Just (-1)
         | name `elem` ["else", "elif"] -> Nothing
    _ -> Just 0
  [] -> Just 0

-- | A part of a file between directives at the top level: the lines from
-- 'rgStart' to 'rgEnd', and the directives inside it.
data Region = Region
  { rgStart :: Int
  , rgEnd   :: Int
  , rgInner :: [Directive]
  } deriving (Eq, Show)

-- | Cut a file at its directives.  A directive is at the top level when the
-- code after it starts a new top-level item (in the first column); one that
-- is followed by the continuation of an item is inside that item, and so
-- are the directives that close the conditionals opened inside an item.
-- 'Left' is the line of a directive of a conditional that begins inside an
-- item and ends outside it, or the other way round.
regions :: Text -> Either Int [Either Directive Region]
regions src = go Nothing [] (splitPieces src)
  where
    go cur pend [] = close cur pend []
    go cur pend (p : rest) = case p of
      Directives n ls -> go cur (pend ++ directivesOf n ls) rest
      Code n ls
        | all blank ls -> go cur pend rest
        | Just r <- cur, continuation (ls : [more | Code _ more <- rest]) ->
            go (Just r { rgEnd = n + length ls - 1, rgInner = rgInner r ++ pend }) [] rest
        | otherwise -> do
            before <- close cur pend []
            (before ++) <$> go (Just (Region n (n + length ls - 1) [])) [] rest
    -- end a region: the directives after it that close what is open in it
    -- belong to it, the others stand at the top level
    close Nothing pend more = Right (map Left pend ++ more)
    close (Just r) pend more = do
      depth <- depthOf 0 (rgInner r)
      (inner, outer) <- either (\n -> Left (if n == 0 then maybe (rgStart r) fst (lastOf (rgInner r)) else n)) Right
                          (balance depth pend)
      let end = case reverse inner of
            ((n, ls) : _) -> n + length ls - 1
            [] -> rgEnd r
      Right (Right r { rgEnd = end, rgInner = rgInner r ++ inner } : map Left outer ++ more)
    depthOf d [] = Right d
    depthOf d (x@(n, _) : xs) = case directiveDepth x of
      Just k | d + k >= 0 -> depthOf (d + k) xs
      Nothing | d > 0 -> depthOf d xs
      _ -> Left n
    balance 0 pend = Right ([], pend)
    balance d (x@(n, _) : xs) = case directiveDepth x of
      Just k | k <= 0 -> do
        (inner, outer) <- balance (d + k) xs
        Right (x : inner, outer)
      Nothing -> do
        (inner, outer) <- balance d xs
        Right (x : inner, outer)
      _ -> Left n
    balance _ [] = Left 0
    lastOf xs = case reverse xs of { (x : _) -> Just x; [] -> Nothing }
    blank = T.null . T.strip
    -- the first line of code decides, in this piece or (when it holds only
    -- comments) in a later one
    continuation pieces = case dropWhile (\l -> blank l || lineComment l) (concat pieces) of
      (l : _) | Just (c, _) <- T.uncons l -> isSpace c || c `elem` (")]},|=" :: String)
      _ -> False

lineComment :: Text -> Bool
lineComment l = "--" `T.isPrefixOf` T.stripStart l

-- | The top-level item around a line, by the look of the lines: it starts
-- at the last line at or before it that has code in the first column, and
-- ends before the next such line, without the blank lines and comments in
-- front of that one.  The arguments are the lines of the file, the first
-- and last line to look at, and the line.  'Nothing' when the conditionals
-- of the directives inside the item are not closed inside it.
chunkAround :: [Text] -> Int -> Int -> Int -> Maybe (Int, Int)
chunkAround allLines from to line
  | from > to = Nothing
  | balanced 0 [l | (_, (True, l)) <- inside, isDirective l] = Just (start, end)
  | otherwise = Nothing
  where
    numbered = takeWhile ((<= to) . fst) (dropWhile ((< from) . fst) (zip [1 ..] (flagged allLines)))
    starts (_, (d, l)) = not d && case T.uncons l of
      Just (c, _) -> not (isSpace c) && not (lineComment l) && c `notElem` (")]},|=" :: String)
      Nothing -> False
    start = case [n | x@(n, _) <- numbered, n <= line, starts x] of
      [] -> from
      ns -> last ns
    next = case [n | x@(n, _) <- numbered, n > max line start, starts x] of
      (n : _) -> n
      [] -> to + 1
    body = [x | x@(n, _) <- numbered, n >= start, n < next]
    trailing (_, (d, l)) = not d && (T.null (T.strip l) || lineComment l)
    inside = reverse (dropWhile trailing (reverse body))
    end = case reverse inside of
      ((n, _) : _) -> n
      [] -> start
    balanced :: Int -> [Text] -> Bool
    balanced d [] = d == 0
    balanced d (l : ls) = case directiveDepth (0, [l]) of
      Just k -> d + k >= 0 && balanced (d + k) ls
      Nothing -> d > 0 && balanced d ls

-- | A minus sign that @LexicalNegation@ could read in another way than
-- Haskell 2010 does: any that is not a binary minus directly after its
-- left operand or with a blank on both sides.  The answer is the index of its line.  Comments and string
-- literals are left out roughly, which errs on the side of an answer.
looseMinus :: [Text] -> Maybe Int
looseMinus ls = case [i | (i, l) <- zip [0 ..] ls, not (isDirective l), loose (code l)] of
  (i : _) -> Just i
  [] -> Nothing
  where
    code l = fst (T.breakOn "--" (withoutStrings l))
    withoutStrings l = case T.breakOn "\"" l of
      (a, rest) | T.null rest -> a
                | otherwise -> a <> "\"\"" <> withoutStrings (afterString (T.drop 1 rest))
    afterString t = case T.break (\c -> c == '"' || c == '\\') t of
      (_, rest) -> case T.uncons rest of
        Just ('\\', more) -> afterString (T.drop 1 more)
        Just (_, more) -> more
        Nothing -> ""
    symbol c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)
    loose l = or
      [ not (binary before after)
      | (before, rest) <- zip (T.inits l) (T.tails l)
      , Just ('-', after) <- [T.uncons rest]
      , maybe True (not . symbol . snd) (T.unsnoc before)
      , maybe True (not . symbol . fst) (T.uncons after) ]
    -- directly after an operand, or between blanks with an operand in front
    binary before after =
      closes before
      || (" " `T.isSuffixOf` before && " " `T.isPrefixOf` after && closes (T.stripEnd before))
    closes t = maybe False (\(_, c) -> isAlphaNum c || c `elem` (")]}'\"_#" :: String)) (T.unsnoc t)
