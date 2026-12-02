-- |
-- Module      : Curly.Lsp.Header
-- Description : Is this @.hs@ file a curly source?
--
-- A curly source can be named @Foo.hs@ and start with
-- @{-\# OPTIONS_GHC -F -pgmF curly \#-}@; the language
-- server tells these files from Haskell by that header.  The header is
-- read the way GHC reads it, since GHC decides whether curly runs: with
-- Haskell's lexical rules, up to the first thing that is neither white space
-- nor a comment nor a pragma.  A curly comment (@//@, @/* */@) before the
-- pragma therefore hides it, from GHC and from this module alike.
module Curly.Lsp.Header
  ( preprocessorOptions
  , headerOptions
  ) where

import Data.Char (isSpace)
import Data.Text (Text)
import qualified Data.Text as T

-- | If the file header makes curly the preprocessor (the last @-pgmF@ of
-- its @OPTIONS_GHC@ pragmas names a program called @curly@), the arguments
-- it passes to it with @-optF@.
preprocessorOptions :: Text -> Maybe [Text]
preprocessorOptions src = case reverse programs of
  (p : _) | isCurly p -> Just arguments
  _ -> Nothing
  where
    (programs, arguments) = split (headerOptions src)
    split = \case
      ("-pgmF" : p : more) -> program p (split more)
      ("-optF" : a : more) -> argument a (split more)
      (o : more)
        | Just p <- attached "-pgmF" o -> program p (split more)
        | Just a <- attached "-optF" o -> argument a (split more)
        | otherwise -> split more
      [] -> ([], [])
    program p (ps, as) = (p : ps, as)
    argument a (ps, as) = (ps, a : as)
    -- -pgmFcurly and -pgmF=curly
    attached flag o = case T.stripPrefix flag o of
      Just rest | not (T.null rest) -> Just (maybe rest id (T.stripPrefix "=" rest))
      _ -> Nothing
    isCurly p = T.takeWhileEnd (\c -> c /= '/' && c /= '\\') p `elem` ["curly", "curly.exe"]

-- | The words of the @OPTIONS_GHC@ (and @OPTIONS@) pragmas of a file header,
-- in order.  Quotes around a word are removed; quoted white space is not
-- understood.
headerOptions :: Text -> [Text]
headerOptions = go
  where
    go t0 =
      let t = T.dropWhile isSpace t0
      in if "{-#" `T.isPrefixOf` t
           then case T.breakOn "#-}" (T.drop 3 t) of
             (_, rest) | T.null rest -> []
             (body, rest) -> pragma (T.words body) ++ go (T.drop 3 rest)
           else if "{-" `T.isPrefixOf` t
             then maybe [] go (blockComment (1 :: Int) (T.drop 2 t))
             else if lineComment t
               then go (T.dropWhile (/= '\n') t)
               else []

    pragma (name : ws) | T.toUpper name `elem` ["OPTIONS_GHC", "OPTIONS"] = map unquote ws
    pragma _ = []

    unquote w = case T.stripPrefix "\"" w >>= T.stripSuffix "\"" of
      Just inner -> inner
      Nothing -> w

    -- `--` and more dashes start a comment unless a symbol character follows
    -- (`-->` is an operator)
    lineComment t =
      let (dashes, rest) = T.span (== '-') t
      in T.length dashes >= 2 && maybe True (not . isSymbolChar . fst) (T.uncons rest)

    isSymbolChar c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)

    -- the text after a nested comment
    blockComment 0 t = Just t
    blockComment n t =
      let rest = T.dropWhile (\c -> c /= '-' && c /= '{') t
      in if "-}" `T.isPrefixOf` rest then blockComment (n - 1) (T.drop 2 rest)
         else if "{-" `T.isPrefixOf` rest then blockComment (n + 1) (T.drop 2 rest)
         else if T.null rest then Nothing
         else blockComment n (T.drop 1 rest)
