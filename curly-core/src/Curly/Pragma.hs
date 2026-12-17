-- |
-- Module      : Curly.Pragma
-- Description : What can be read off the text of a pragma
module Curly.Pragma
  ( pragmaWord
  , extensionSwitches
  , switchedOn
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
  where switch = extensionSwitch

-- | One extension name as it is written in a @LANGUAGE@ pragma or after
-- @-X@: @Foo@ switches @Foo@ on, @NoFoo@ switches it off.
extensionSwitch :: Text -> (Text, Bool)
extensionSwitch e = case T.stripPrefix "No" e of
  Just rest | Just (c, _) <- T.uncons rest, isUpper c -> (rest, False)
  _ -> (e, True)

-- | Is the extension on after these switches?  The last switch that names
-- it decides; an extension nobody names is off.
switchedOn :: Text -> [(Text, Bool)] -> Bool
switchedOn ext switches = case [on | (e, on) <- switches, e == ext] of
  [] -> False
  ons -> last ons
