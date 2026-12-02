-- |
-- Module      : Curly.Pragma
-- Description : What curly reads out of the text of a pragma
--
-- Pragmas are Haskell's, and most of them pass through the translator
-- unread.  Two things are read, and they are read here so that the parser,
-- the emitter and the checker of the emission invariants agree:
--
-- * the extension switches of the file header.  @LANGUAGE@ pragmas and the
--   @-X@ flags of @OPTIONS_GHC@ pragmas are one list of switches to GHC, in
--   the order they are written, and so they are here ('extensionSwitches',
--   'switchedOn');
-- * which declaration pragmas have content in curly notation
--   ('contentPragmas'): the lexer reads those token by token instead of as
--   one opaque token.
module Curly.Pragma
  ( -- * The parts of a pragma
    pragmaWord
  , pragmaBody
    -- * Extension switches of the file header
  , extensionSwitches
  , switchedOn
  , lexicalExtensions
    -- * Pragmas with curly content
  , contentPragmas
  , isContentPragma
  ) where

import Data.Char (isAlphaNum, isSpace, isUpper)
import Data.Text (Text)
import qualified Data.Text as T

-- | The upper-cased first word of a pragma, given its text from @{-\#@ on
-- (the closing @\#-}@ may be missing): @LANGUAGE@, @OPTIONS_GHC@, ...
pragmaWord :: Text -> Text
pragmaWord = T.toUpper . T.takeWhile (\c -> isAlphaNum c || c == '_') . T.dropWhile isSpace . T.drop 3

-- | What follows the first word of a complete pragma, without the @\#-}@.
pragmaBody :: Text -> Text
pragmaBody text =
  let inner = T.dropWhile isSpace (T.drop 3 text)
      rest = T.dropWhile (\c -> isAlphaNum c || c == '_') inner
  in if "#-}" `T.isSuffixOf` rest then T.dropEnd 3 rest else rest

-- | The extension switches a file header pragma makes, in order, as the
-- extension name and whether it is switched on: the names of a @LANGUAGE@
-- pragma and the @-X@ flags of an @OPTIONS_GHC@ (or @OPTIONS@) pragma.
-- @NoFoo@ switches @Foo@ off.  Any other pragma makes none.
extensionSwitches :: Text -> [(Text, Bool)]
extensionSwitches text = case pragmaWord text of
  "LANGUAGE" -> [switch e | e <- map T.strip (T.splitOn "," (pragmaBody text)), not (T.null e)]
  name | name `elem` ["OPTIONS_GHC", "OPTIONS"] ->
    [switch e | w <- T.words (pragmaBody text), Just e <- [T.stripPrefix "-X" w], not (T.null e)]
  _ -> []
  where
    switch e = case T.stripPrefix "No" e of
      Just rest | Just (c, _) <- T.uncons rest, isUpper c -> (rest, False)
      _ -> (e, True)

-- | Is the extension on after these switches?  The last switch that names
-- it decides; an extension nobody names is off.
switchedOn :: Text -> [(Text, Bool)] -> Bool
switchedOn ext switches = case [on | (e, on) <- switches, e == ext] of
  [] -> False
  ons -> last ons

-- | Extensions that change how source text is split into tokens.  curly's
-- lexer has none of these modes, so a file header may not switch them on.
lexicalExtensions :: [Text]
lexicalExtensions =
  [ "QuasiQuotes", "TemplateHaskell", "TemplateHaskellQuotes", "MagicHash", "UnboxedTuples"
  , "UnboxedSums", "OverloadedLabels", "ImplicitParams", "LinearTypes", "MultilineStrings"
  , "Arrows", "StaticPointers", "CPP" ]

-- | The declaration pragmas whose content is a type or an expression and is
-- therefore written in curly notation and translated.  Every other pragma
-- is copied as it stands.
contentPragmas :: [Text]
contentPragmas = ["SPECIALIZE", "SPECIALISE", "RULES", "ANN", "COMPLETE"]

-- | Does the text, which starts with @{-\#@, open a pragma with curly
-- content?  Returns the length of the opening (@{-\# SPECIALIZE@).
isContentPragma :: Text -> Maybe Int
isContentPragma text =
  let ws = T.takeWhile isSpace (T.drop 3 text)
      word = T.takeWhile (\c -> isAlphaNum c || c == '_') (T.drop (3 + T.length ws) text)
  in if T.toUpper word `elem` contentPragmas then Just (3 + T.length ws + T.length word) else Nothing
