-- |
-- Module      : Curly.Emit.Raw
-- Description : Raw Haskell blocks (invariant E6)
--
-- A raw block is written in place and verbatim: its text stays on the lines
-- and columns it has in the source.  Two things are done to it.
--
-- /Declaration position./  The surrounding module, class, instance and where
-- bodies are explicit braces in the output, where GHC's layout algorithm
-- does not insert semicolons.  'completeSemicolons' does the outermost level
-- of the layout algorithm on GHC's behalf:
--
-- 1. the text is scanned with "Curly.HsLex" (comments, strings, string gaps
--    and character literals are skipped; @(@ @[@ @{@ are counted); the
--    column of the first token is the base column @c@;
-- 2. every later line whose first token is at column @c@ with bracket depth
--    0 gets a @;@;
-- 3. if the token before such a line is a dangling layout keyword, an
--    explicit @{}@ is written after it first;
-- 4. the @;@ is the first token of its line and moves nothing: it replaces
--    the blank at column @c-1@, or for @c = 1@ it is written as
--    @;{-\# COLUMN 1 \#-}@;
-- 5. the separator after the block is placed by the token walk
--    ("Curly.Emit.Monad"), which is told here whether the text leaves an
--    implicit layout block open;
-- 6. a line that starts left of @c@ at depth 0 is an error.
--
-- @mdo@ and @rec@ are layout keywords only under @RecursiveDo@ (@rec@ also
-- under @Arrows@), and curly sees only the extensions of the file header,
-- not those of the cabal file.  The two uses of "is this a layout keyword"
-- therefore differ.  Rule 3 writes a @{}@ and must be right: it takes the
-- two words for keywords only if the file switches the extension on.
-- Rule 5 only chooses a more careful place for the separator: it takes them
-- for keywords in every file, since the extension may be on from outside.
--
-- /Every position./  A line comment on the last line of the block would
-- swallow whatever the emitter writes after the block (the closing
-- parenthesis, a brace, a semicolon), so it is blanked out.
module Curly.Emit.Raw
  ( RawParts (..)
  , splitRaw
  , RawDecl (..)
  , completeSemicolons
  , blankFinalComment
  ) where

import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.HsLex
import Curly.Lexer (isIdentChar)

-- | The delimiters and the content of a raw block token.
data RawParts = RawParts
  { rawOpen    :: !Text   -- ^ @[hs|@ or @[hs:TAG|@
  , rawContent :: !Text
  , rawClose   :: !Text   -- ^ @|]@ or @|TAG]@
  }

splitRaw :: Text -> RawParts
splitRaw t =
  let tag = T.takeWhile isIdentChar (T.drop 4 t)
      long = ":" `T.isPrefixOf` T.drop 3 t
      (open, close)
        | long = ("[hs:" <> tag <> "|", "|" <> tag <> "]")
        | otherwise = ("[hs|", "|]")
      body = T.drop (T.length open) t
  in if close `T.isSuffixOf` body
       then RawParts open (T.dropEnd (T.length close) body) close
       else RawParts open body ""   -- unterminated; the lexer has reported it

data RawDecl = RawDecl
  { rdText      :: !Text        -- ^ the content with semicolons and empty blocks added
  , rdBaseCol   :: !(Maybe Int) -- ^ @c@, or Nothing for a block without tokens
  , rdOpenBlock :: !Bool        -- ^ a layout keyword is not followed by @{@: an implicit block may be open at the end
  , rdDedent    :: [(Int, Int)] -- ^ mapped positions of lines that start left of @c@ (rule 6)
  }

-- | Apply rules 1–4 and 6 to the content of a raw declaration block that
-- starts at the given mapped line and column.  @recursiveDo@: the file
-- switches on @RecursiveDo@, so @mdo@ and @rec@ are keywords in the block.
-- @cpp@: the file switches on @CPP@, so a line that starts with a directive
-- is left to the preprocessor and takes no part in the layout.
completeSemicolons :: Bool -> Bool -> (Int, Int) -> Text -> RawDecl
completeSemicolons recursiveDo cpp (line, col) content0 =
  let content = blankFinalComment content0
      toks = filter (not . hsIsTrivia)
        (hsLex defaultHsLexOptions { hsStartLine = line, hsStartCol = col, hsRecursiveDo = recursiveDo, hsCpp = cpp } content)
  in case toks of
       [] -> RawDecl content Nothing False []
       (t0 : _) ->
         let c = hsCol t0
             (edits, dedent) = scan c (0 :: Int) Nothing toks
             final = case reverse toks of
               (l : rest) | dangling (firstOf rest) l -> [(hsEndOffset l, 0, " {}")]
               _ -> []
         in RawDecl
              { rdText = applyEdits (edits ++ final) content
              , rdBaseCol = Just c
              , rdOpenBlock = opensImplicit toks
              , rdDedent = dedent
              }
  where
    firstOf xs = case xs of
      (x : _) -> Just x
      [] -> Nothing

    -- is `t` a layout keyword with nothing after it (as far as the caller looks)?
    dangling beforeIt t = hsLayoutKeyword beforeIt t

    scan _ _ _ [] = ([], [])
    scan c depth prev (t : rest) =
      let lineStart = hsFirstOnLine t && prev /= Nothing
          here
            | lineStart && depth == 0 && hsCol t == c =
                let block = case prev of
                      Just (pp, p) | dangling pp p -> [(hsEndOffset p, 0, " {}")]
                      _ -> []
                in (block ++ [semicolonEdit c t], [])
            | lineStart && depth == 0 && hsCol t < c = ([], [(hsLine t, hsCol t)])
            | otherwise = ([], [])
          depth' = case (hsKind t, hsText t) of
            (HsSpecial, x) | x `elem` ["(", "[", "{"] -> depth + 1
                           | x `elem` [")", "]", "}"] -> max 0 (depth - 1)
            _ -> depth
          (es, ds) = scan c depth' (Just (fmap snd prev, t)) rest
      in (fst here ++ es, snd here ++ ds)

    -- Rule 4.  The character before the token decides how the `;` gets in.
    semicolonEdit c t =
      let off = hsOffset t
          before = if off > 0 then T.index content0' (off - 1) else '\n'
      in if c > 1 && before == ' ' then (off - 1, 1, ";")
         else if c > 1 && before == '\t'
           -- the tab ends at column c-1: spell it out so that `;` can take its last cell
           then let lineText = T.takeWhileEnd (/= '\n') (T.take (off - 1) content0')
                    startCol = virtualCol lineText
                in (off - 1, 1, T.replicate (c - 1 - startCol) " " <> ";")
         else (off, 0, ";{-# COLUMN " <> T.pack (show c) <> " #-}")

    content0' = blankFinalComment content0

    -- the virtual column after a line prefix that starts at column 1
    virtualCol = T.foldl' (\k ch -> if ch == '\t' then ((k - 1) `div` 8 + 1) * 8 + 1 else k + 1) (1 :: Int)

    -- `mdo` and `rec` count even as identifiers: see the module header
    maybeLayoutKeyword before t =
      hsLayoutKeyword before t || (hsKind t == HsVarId && hsText t `elem` ["mdo", "rec"])
    opensImplicit ts = or
      [ maybeLayoutKeyword before t && not (followedByBrace after)
      | (before, t, after) <- zip3 (Nothing : map Just ts) ts (drop 1 (map Just ts) ++ [Nothing]) ]
    followedByBrace next = case next of
      Just n -> hsKind n == HsSpecial && hsText n == "{"
      Nothing -> False

-- Edits are (offset, characters to delete, text to insert); they never overlap.
applyEdits :: [(Int, Int, Text)] -> Text -> Text
applyEdits edits text = foldl one text (reverse (sortOn (\(o, _, _) -> o) edits))
  where one t (off, del, ins) = T.take off t <> ins <> T.drop (off + del) t

-- | Replace a line comment on the last line of a raw block by blanks.
blankFinalComment :: Text -> Text
blankFinalComment content =
  case reverse (hsLex defaultHsLexOptions content) of
    (t : _) | hsKind t == HsLineComment, not (T.any (== '\n') (T.drop (hsOffset t) content)) ->
      T.take (hsOffset t) content <> T.replicate (T.length content - hsOffset t) " "
    _ -> content
