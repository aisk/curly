-- |
-- Module      : Curly.Lsp.Outline
-- Description : What the syntax tree alone gives an editor
--
-- Document symbols (the outline), folding ranges and selection ranges, all
-- read off the syntax tree of one file.  Nothing here knows about types or
-- about other files, and all of it works on a file with syntax errors: the
-- tree is lossless and the parts that did not parse are just not named.
module Curly.Lsp.Outline
  ( documentSymbols
  , foldingRanges
  , selectionRanges
    -- * As data
  , Symbol (..)
  , symbols
  , Fold (..)
  , folds
  ) where

import Data.Array (elems, (!))
import Data.Function (on)
import Data.List (groupBy, sortOn)
import qualified Data.Set as S
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Cst
import Curly.Json
import Curly.Lsp.Position
import Curly.Parser
import Curly.Position
import Curly.Syntax
import Curly.Token

-- ---------------------------------------------------------------------------
-- Symbols

data Symbol = Symbol
  { symName     :: Text
  , symKind     :: Int    -- ^ the SymbolKind of LSP
  , symSpan     :: Span   -- ^ the whole declaration, with its signature
  , symNameSpan :: Span
  , symChildren :: [Symbol]
  } deriving (Eq, Show)

kFunction, kVariable, kStruct, kConstructor, kField, kInterface, kMethod, kObject, kTypeParameter :: Int
kFunction = 12
kVariable = 13
kStruct = 23
kConstructor = 9
kField = 8
kInterface = 11
kMethod = 6
kObject = 19
kTypeParameter = 26

-- | The declarations of a file, in source order.  The clauses of a function
-- and its signature are one symbol; constructors, fields, methods and
-- local functions are children.
symbols :: ParseResult -> [Symbol]
symbols parsed = declSymbols kFunction (moduleDecls (moduleView (parseTree parsed)))

declSymbols :: Int -> [Decl] -> [Symbol]
declSymbols functionKind = merge . concatMap one
  where
    one d = case d of
      DSig n ns _ -> [Symbol (nameText name) functionKind sp (nameSpan name) [] | Just sp <- [nodeSpan n], name <- ns]
      DDefaultSig n ns _ -> [Symbol (nameText name) functionKind sp (nameSpan name) [] | Just sp <- [nodeSpan n], name <- ns]
      DPatSynSig n ns _ -> [Symbol (nameText name) kConstructor sp (nameSpan name) [] | Just sp <- [nodeSpan n], name <- ns]
      DFn n fn -> [Symbol (nameText name) functionKind sp (nameSpan name) (locals n) | Just sp <- [nodeSpan n], Just name <- [fnName fn]]
      DLet n pat _ _ -> case patNode pat of
        Just p | Just sp <- nodeSpan n, Just psp <- nodeSpan p ->
          [Symbol (compact p) kVariable sp psp (locals n)]
        _ -> []
      DData n dd -> typeSymbol kStruct n (dataHead dd) (dataChildren (dataBody dd))
      DNewtype n dd -> typeSymbol kStruct n (dataHead dd) (dataChildren (dataBody dd))
      DDataInstance n _ dd -> typeSymbol kStruct n (dataHead dd) (dataChildren (dataBody dd))
      DTypeAlias n hd _ -> typeSymbol kTypeParameter n hd []
      DTypeFamily n fam -> typeSymbol kTypeParameter n (famHead fam) []
      DDataFamily n hd _ -> typeSymbol kStruct n hd []
      DClass n cls -> headed kInterface "" n (classHead cls) (declSymbols kMethod (fromMaybe [] (classBody cls)))
      DInstance n inst -> headed kObject "instance " n (instHead inst) (declSymbols kMethod (fromMaybe [] (instBody inst)))
      DPatSyn n ps -> [Symbol (nameText name) kConstructor sp (nameSpan name) [] | Just sp <- [nodeSpan n], Just name <- [psName ps]]
      DForeign n f -> [Symbol (nameText name) kFunction sp (nameSpan name) [] | Just sp <- [nodeSpan n], Just name <- [forName f]]
      _ -> []

    -- a type is named by its constructor; a class and an instance by their whole head
    typeSymbol kind n hd children = case typeNode hd >>= headToken of
      Just t | Just sp <- nodeSpan n -> [Symbol (tokText t) kind sp (tokSpan t) children]
      _ -> []
    headed kind prefix n hd children = case typeNode hd of
      Just h | Just sp <- nodeSpan n, Just hsp <- nodeSpan h -> [Symbol (prefix <> compact h) kind sp hsp children]
      _ -> []
    headToken h = listToMaybe [t | t <- nodeTokens h, tokKind t `elem` [TkConId, TkQConId, TkConSym, TkVarSym, TkBacktick]]

    dataChildren = \case
      DataEmpty -> []
      DataConstrs cs -> concatMap constr cs
      DataShorthand _ fs -> concatMap fieldSymbols fs
      DataGadt _ gs ->
        [ Symbol (nameText name) kConstructor sp (nameSpan name) (case gcBody g of
            GadtRecord fs _ -> concatMap fieldSymbols fs
            GadtPrefix _ _ -> [])
        | g <- gs, Just sp <- [nodeSpan (gcNode g)], name <- gcNames g ]
    constr c = case (conBody c, nodeSpan (conNode c)) of
      (ConPrefix name _, Just sp) -> [Symbol (nameText name) kConstructor sp (nameSpan name) []]
      (ConRecord name fs, Just sp) -> [Symbol (nameText name) kConstructor sp (nameSpan name) (concatMap fieldSymbols fs)]
      (ConInfix _ (op : _) _, Just sp) -> [Symbol (tokText op) kConstructor sp (tokSpan op) []]
      _ -> []
    fieldSymbols f = [Symbol (nameText name) kField sp (nameSpan name) [] | Just sp <- [nodeSpan (fdNode f)], name <- fdNames f]

    -- the `fn`s defined anywhere inside a declaration, and the `let`s of its
    -- where clause
    locals n = declSymbols kFunction (concatMap nested (childNodes n))
    nested c
      | nodeKind c == KDFn = [declView c]
      | nodeKind c == KWhereClause = [declView d | body <- childNodes c, d <- childNodes body, nodeKind d `elem` [KDFn, KDLet, KDSig]]
      | otherwise = concatMap nested (childNodes c)

    -- symbols of one name that follow each other are one: a signature and
    -- its definition, the clauses of a function
    merge (a : b : rest)
      | symName a == symName b, symKind a == symKind b, symKind a `elem` [kFunction, kMethod, kConstructor, kVariable] =
          merge (a { symSpan = spanUnion (symSpan a) (symSpan b)
                   , symNameSpan = symNameSpan b
                   , symChildren = symChildren a ++ symChildren b } : rest)
    merge (a : rest) = a : merge rest
    merge [] = []

-- | The source of a node on one line.
compact :: Node -> Text
compact n = T.strip (T.concat [tokText t <> (if tokWsAfter t then " " else "") | t <- nodeTokens n])

-- | @textDocument\/documentSymbol@: the hierarchical form.
documentSymbols :: Encoding -> Text -> ParseResult -> Value
documentSymbols enc src parsed = JArray (map symbol (symbols parsed))
  where
    index = lineIndex src
    symbol s = JObject
      [ ("name", JString (if T.null (symName s) then "_" else symName s))
      , ("kind", JInt (toInteger (symKind s)))
      , ("range", rangeJson enc index (spanUnion (symSpan s) (symNameSpan s)))
      , ("selectionRange", rangeJson enc index (symNameSpan s))
      , ("children", JArray (map symbol (symChildren s)))
      ]

rangeJson :: Encoding -> LineIndex -> Span -> Value
rangeJson enc index (Span s e) = JObject [("start", position s), ("end", position e)]
  where
    position p =
      let (line, character) = offsetToLsp enc index (posOffset p)
      in JObject [("line", JInt (toInteger line)), ("character", JInt (toInteger character))]

-- ---------------------------------------------------------------------------
-- Folding

-- | Lines from 0, both visible ends included in the fold: an editor shows
-- the first line and hides the rest up to the last.
data Fold = Fold
  { foldStart :: Int
  , foldEnd   :: Int
  , foldKind  :: Maybe Text   -- ^ @comment@, @imports@ or none
  } deriving (Eq, Show)

-- | What can be folded: brackets that span lines (the line of the closing
-- bracket stays visible), declarations that span lines, block comments,
-- runs of line comments, and the imports.  There is one fold per first
-- line: that of the outermost bracket opened on the line, or else the
-- longest.
folds :: ParseResult -> [Fold]
folds parsed = concatMap pick (groupBy ((==) `on` (foldStart . snd)) (sortOn (foldStart . snd) candidates'))
  where
    candidates' = [(bracket, f) | (bracket, f) <- map ((,) True) brackets ++ map ((,) False) (declarations ++ comments ++ imports), foldEnd f > foldStart f]
    pick group = take 1 (sortOn (negate . foldEnd) (case filter fst group of
      [] -> map snd group
      bracketed -> map snd bracketed))
    tokens = parseTokenArray parsed
    root = parseTree parsed
    startLine = posLine . spanStart
    -- the last line a span has text on
    endLine sp = let e = spanEnd sp in if posCol e == 1 && posLine e > startLine sp then posLine e - 1 else posLine e
    fold kind a b = Fold (a - 1) (b - 1) kind

    brackets =
      [ fold Nothing (startLine (tokSpan t)) (startLine (tokSpan close) - 1)
      | t <- elems tokens, isOpener (tokKind t), tokMatch t >= 0
      , let close = tokens ! tokMatch t, tokIndex close > tokIndex t ]

    declarations =
      [ fold Nothing (startLine sp) (endLine sp)
      | n <- declNodes root, Just sp <- [nodeSpan n] ]
    declNodes n = concat [c : declNodes c | c <- childNodes n, nested (nodeKind c)]
    nested k = isDeclKind k && k /= KImport || k `elem` [KDeclBody, KWhereClause, KGadtBody, KEBlock, KEqRhs]

    comments = blockComments ++ lineComments
    trivia = concat [tokLeading t ++ tokTrailing t | t <- elems tokens]
    blockComments =
      [ fold (Just "comment") (startLine (triviaSpan tr)) (endLine (triviaSpan tr))
      | tr <- trivia, triviaKind tr `elem` [TrBlockComment, TrDocBlock] ]
    -- line comments on consecutive lines, each alone on its line
    lineComments = [fold (Just "comment") a b | (a, b) <- runs (S.toAscList commentLines), b > a]
    commentLines = S.fromList
      [ line
      | tr <- trivia, triviaKind tr `elem` [TrLineComment, TrDocLine, TrDocAfter]
      , let line = startLine (triviaSpan tr), line `S.notMember` tokenLines ]
    tokenLines = S.fromList (concat
      [ [startLine (tokSpan t) .. posLine (spanEnd (tokSpan t))]
      | t <- elems tokens, tokKind t /= TkEOF, not (tokAuto t) ])
    -- the first and the last of each run of consecutive numbers
    runs (a : rest) = go a a rest
      where
        go first prev (b : more) | b == prev + 1 = go first b more
        go first prev more = (first, prev) : runs more
    runs [] = []

    imports = case mapMaybe nodeSpan [c | c <- childNodes root, nodeKind c == KImport] of
      [] -> []
      spans@(first : _) -> [fold (Just "imports") (startLine first) (maximum (map endLine spans))]

-- | @textDocument\/foldingRange@.
foldingRanges :: ParseResult -> Value
foldingRanges parsed = JArray
  [ JObject ([("startLine", JInt (toInteger (foldStart f))), ("endLine", JInt (toInteger (foldEnd f)))]
             ++ [("kind", JString k) | Just k <- [foldKind f]])
  | f <- folds parsed ]

-- ---------------------------------------------------------------------------
-- Selection ranges

-- | @textDocument\/selectionRange@: for each position the token there and
-- the syntax tree nodes around it, from the inside out.
selectionRanges :: Encoding -> Text -> ParseResult -> [(Int, Int)] -> Value
selectionRanges enc src parsed positions = JArray (map one positions)
  where
    index = lineIndex src
    root = parseTree parsed
    tokens = [t | t <- elems (parseTokenArray parsed), tokKind t /= TkEOF, not (tokAuto t)]
    whole = Span startPos (advanceText src startPos)
    one position =
      let offset = positionToOffset enc index position
          spans = dedup (maybe [] around (tokenAt offset) ++ [whole])
      in chain spans
    -- the token the offset is in, or the one that ends there
    tokenAt offset = listToMaybe
      ([t | t <- tokens, posOffset (spanStart (tokSpan t)) <= offset, offset < posOffset (spanEnd (tokSpan t))]
       ++ [t | t <- tokens, posOffset (spanEnd (tokSpan t)) == offset])
    around t = tokSpan t : mapMaybe nodeSpan (ancestors t root [])
    ancestors t n acc = case [c | c <- childNodes n, holds t c] of
      (c : _) -> ancestors t c (n : acc)
      [] -> n : acc
    holds t c = case (firstToken c, lastToken c) of
      (Just a, Just b) -> tokIndex a <= tokIndex t && tokIndex t <= tokIndex b
      _ -> False
    -- each range has to contain the one before it, and be larger
    dedup (a : b : rest)
      | spanStart b <= spanStart a && spanEnd a <= spanEnd b && b /= a = a : dedup (b : rest)
      | otherwise = dedup (a : rest)
    dedup xs = xs
    chain [] = JNull
    chain (sp : outer) = JObject (("range", rangeJson enc index sp) : [("parent", chain outer) | not (null outer)])
