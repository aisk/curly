-- |
-- Module      : Curly.FromHs.Doc
-- Description : The line-based printer of from-hs
--
-- A document is a non-empty list of lines.  Horizontal composition glues the
-- first line of the right operand to the last line of the left one and keeps
-- the other lines where they are: every multi-line construct of curly is a
-- brace block whose inner lines are indented relative to the line that opens
-- it, never relative to a column, so no "hanging" layout is needed.
--
-- A line keeps its comments apart from its code.  Composition appends code
-- to code, so a comment always ends up at the end of the physical line and
-- can never swallow code that is appended later.
module Curly.FromHs.Doc
  ( Doc
  , text
  , emptyDoc
  , isEmptyDoc
  , isSingleLine
  , hasComment
  , hasVerbatim
  , width
  , (<+>)
  , hcat
  , hsep
  , vcat
  , punctuate
  , commaSep
  , listed
  , indent
  , braces
  , commentLine
  , withTrailingComment
  , appendToCode
  , verbatimLines
  , render
  ) where

import Data.Text (Text)
import qualified Data.Text as T

data Line = Line
  { lnIndent   :: !Int       -- ^ in steps of two columns; -1: verbatim, never indented
  , lnCode     :: !Text
  , lnComments :: [Text]
  } deriving (Eq, Show)

newtype Doc = Doc [Line]
  deriving (Eq, Show)

instance Semigroup Doc where
  Doc as <> Doc bs = case (reverse as, bs) of
    ([], _) -> Doc bs
    (_, []) -> Doc as
    (l : ras, b : rest) ->
      Doc (reverse ras ++ [Line (lnIndent l) (lnCode l <> lnCode b) (lnComments l ++ lnComments b)] ++ rest)

instance Monoid Doc where
  mempty = emptyDoc

emptyDoc :: Doc
emptyDoc = Doc [Line 0 "" []]

-- | Code; a line break in the text starts a new line that is not indented
-- further (string gaps).
text :: Text -> Doc
text t = case T.splitOn "\n" t of
  [] -> emptyDoc
  (l : ls) -> Doc (Line 0 l [] : [Line (-1) x [] | x <- ls])

isEmptyDoc :: Doc -> Bool
isEmptyDoc (Doc ls) = all (\l -> T.null (lnCode l) && null (lnComments l)) ls

isSingleLine :: Doc -> Bool
isSingleLine (Doc ls) = length ls <= 1

hasComment :: Doc -> Bool
hasComment (Doc ls) = any (not . null . lnComments) ls

-- | Does the document hold a line that is written as it is (a raw block, a
-- preprocessor directive)?
hasVerbatim :: Doc -> Bool
hasVerbatim (Doc ls) = any ((< 0) . lnIndent) ls

-- | The width of the code of a single-line document.
width :: Doc -> Int
width (Doc ls) = maximum (0 : map (T.length . lnCode) ls)

(<+>) :: Doc -> Doc -> Doc
a <+> b
  | isEmptyDoc a = b
  | isEmptyDoc b = a
  | otherwise = a <> text " " <> b

infixr 6 <+>

hcat :: [Doc] -> Doc
hcat = foldr (<>) emptyDoc

hsep :: [Doc] -> Doc
hsep = foldr (<+>) emptyDoc

vcat :: [Doc] -> Doc
vcat ds = case concat [ls | Doc ls <- ds] of
  [] -> emptyDoc
  ls -> Doc ls

punctuate :: Doc -> [Doc] -> [Doc]
punctuate _ [] = []
punctuate _ [d] = [d]
punctuate p (d : ds) = (d <> p) : punctuate p ds

commaSep :: [Doc] -> Doc
commaSep = hcat . punctuate (text ", ")

indent :: Doc -> Doc
indent (Doc ls) = Doc [if lnIndent l < 0 then l else l { lnIndent = lnIndent l + 1 } | l <- ls]

-- | @{ a; b }@ on one line when the items are short and carry no comments,
-- otherwise one item per line.
braces :: Bool -> [Doc] -> Doc
braces _ [] = text "{}"
braces allowInline items
  | allowInline, all isSingleLine items, not (any hasComment items), not (any hasVerbatim items)
  , sum (map width items) + 2 * length items <= 60, length items <= 2 =
      text "{ " <> hcat (punctuate (text "; ") items) <> text " }"
  | otherwise = vcat [text "{", indent (vcat items), text "}"]

-- | A line that holds a comment only.
commentLine :: Text -> Doc
commentLine c = Doc [Line 0 "" [c]]

-- | Attach a comment to the end of the last line.
withTrailingComment :: Doc -> Text -> Doc
withTrailingComment (Doc ls) c = case reverse ls of
  [] -> commentLine c
  (l : rest) -> Doc (reverse (l { lnComments = lnComments l ++ [c] } : rest))

-- | Lines that are written as they are, whatever the nesting (raw blocks).
verbatimLines :: [Text] -> Doc
verbatimLines ls = Doc [Line (-1) l [] | l <- ls]

render :: Doc -> Text
render (Doc ls) = T.unlines (map line ls)
  where
    line l =
      let pad = T.replicate (2 * max 0 (lnIndent l)) " "
          code = lnCode l
          cs = T.intercalate " " (lnComments l)
      in T.stripEnd $ case (T.null code, null (lnComments l)) of
           (True, True) -> ""
           (False, True) -> pad <> code
           (True, False) -> pad <> cs
           (False, False) -> pad <> code <> "  " <> cs

-- | Append code to the last line that has code (the lines after it hold
-- comments only).
appendToCode :: Doc -> Text -> Doc
appendToCode (Doc ls) t = case break (not . T.null . lnCode) (reverse ls) of
  (after, l : before) -> Doc (reverse before ++ [l { lnCode = lnCode l <> t }] ++ reverse after)
  (_, []) -> Doc ls <> text t

-- | A bracketed, comma-separated list: on one line when it is short,
-- otherwise one item per line (line breaks inside brackets mean nothing in
-- curly, N1).
listed :: Text -> Text -> [Doc] -> Doc
listed open close items
  | length items < 2 || sum (map width items) + 2 * length items <= 88 = text open <> commaSep items <> text close
  | otherwise = vcat [text open, indent (vcat (go items)), text close]
  where
    go [] = []
    go [d] = [d]
    go (d : ds) = appendToCode d "," : go ds
