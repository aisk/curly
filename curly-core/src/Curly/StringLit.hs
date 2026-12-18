-- |
-- Module      : Curly.StringLit
-- Description : String literals: interpolation and several lines
--
-- A string literal is one token, or, if it contains @${e}@ or @#{e}@, several: the
-- text in front of the first expression, the texts between, and the one
-- after the last.  This module turns their texts into Haskell literals.
--
-- > "n = ${n}, ok"        "n = "  ", ok"
-- > """
-- >   a
-- >     b
-- >   """                 "a\n  b"
--
-- Escapes are those of Haskell, @\\$@ is a dollar sign and @\\#@ a hash.  The lines of a
-- literal in triple quotes are treated the way GHC does with
-- @MultilineStrings@: the blanks that all lines but the first have in
-- common are removed, blank lines are empty, and so is the break after the
-- opening and the one before the closing quotes.
module Curly.StringLit
  ( haskellStrings
  , isMultiline
  ) where

import Data.Char (isControl, isSpace)
import Data.Text (Text)
import qualified Data.Text as T

isMultiline :: Text -> Bool
isMultiline = T.isPrefixOf "\"\"\""

-- | The texts of the tokens of one literal, in order, to as many Haskell
-- literals.
haskellStrings :: [Text] -> [Text]
haskellStrings toks = case toks of
  [] -> []
  (t : _) | not (isMultiline t) -> map (quoted . dollars) (bodies 1)
          | otherwise -> map (quoted . raw . dollars) (T.split (== hole) (undent (T.intercalate (T.singleton hole) (map gaps (bodies 3)))))
  where
    quoted s = "\"" <> s <> "\""
    -- the opening is the quotes or a `}`, the end is the quotes, a `${` or a `#{`
    bodies q =
      [ T.drop (if i == 0 then q else 1) (T.dropEnd (if i == length toks - 1 then q else 2) t)
      | (i, t) <- zip [0 ..] toks ]
    -- stands for an expression while the lines are put in order; it cannot
    -- come from the source, where the lexer takes it for what it is: an
    -- unexpected character
    hole = '\0'

-- Walk over a text with its escapes as units.
onEscapes :: (Text -> Text) -> (Char -> Text) -> Text -> Text
onEscapes escape plain = T.concat . go
  where
    go t = case T.uncons t of
      Nothing -> []
      Just ('\\', r) | not (T.null r) -> escape (T.take 2 t) : go (T.drop 1 r)
      Just (c, r) -> plain c : go r

dollars :: Text -> Text
dollars = onEscapes (\e -> if e == "\\$" then "$" else if e == "\\#" then "#" else e) T.singleton

-- Remove the string gaps, whose line breaks do not count as lines.
gaps :: Text -> Text
gaps t = case T.breakOn "\\" t of
  (before, rest)
    | T.null rest -> before
    | Just (c, _) <- T.uncons (T.drop 1 rest), isSpace c ->
        before <> gaps (T.drop 1 (T.dropWhile isSpace (T.drop 1 rest)))
    | otherwise -> before <> T.take 2 rest <> gaps (T.drop 2 rest)

-- Characters that cannot stand in a Haskell literal.
raw :: Text -> Text
raw = onEscapes id $ \c -> case c of
  '\n' -> "\\n"
  '\t' -> "\\t"
  '"' -> "\\\""
  _ | isControl c -> "\\" <> T.pack (show (fromEnum c)) <> "\\&"
    | otherwise -> T.singleton c

undent :: Text -> Text
undent body = trim (T.intercalate "\n" (zipWith line [0 :: Int ..] ls))
  where
    ls = map (T.dropWhileEnd (== '\r')) (T.splitOn "\n" body)
    blank = T.all isSpace
    leading l = let (ws, r) = T.span (`elem` (" \t" :: String)) l in T.concatMap (\c -> if c == '\t' then T.replicate 8 " " else " ") ws <> r
    common = case [T.length (T.takeWhile (== ' ') (leading l)) | l <- drop 1 ls, not (blank l)] of
      [] -> 0
      ns -> minimum ns
    line i l | i == 0 = if blank l then "" else l
             | blank l = ""
             | otherwise = T.drop common (leading l)
    trim s = let a = maybe s id (T.stripPrefix "\n" s) in maybe a id (T.stripSuffix "\n" a)
