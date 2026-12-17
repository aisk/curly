-- |
-- Module      : Curly.ToHs
-- Description : curly to Haskell, for GHC and for readers
module Curly.ToHs
  ( toHs
  , Pretty (..)
  , PrettyForm (..)
  , toHsPretty
  , haskellDifference
  ) where

import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T

import Curly.Diagnostic
import Curly.Emit
import Curly.HsLex
import Curly.ToHs.Compare
import Curly.ToHs.Parse
import Curly.ToHs.Pretty

-- | What @curly build@ writes; @Left@ with the rule and the text of every
-- error.
toHs :: EmitOptions -> Text -> Either [(Text, Text)] Text
toHs opts src = case emitSource opts src of
  (_, Just r) -> Right (erText r)
  (diags, Nothing) -> Left [(diagRule d, renderDiagnostic (T.unpack (eoLinePath opts)) src d) | d <- diags, isError d]

-- | How far 'toHsPretty' got.
data PrettyForm
  = PrettyLayout            -- ^ layout in place of braces and semicolons
  | PrettyBraces Text       -- ^ only the position pragmas are gone, and why
  deriving (Eq, Show)

data Pretty = Pretty
  { prText     :: Text
  , prForm     :: PrettyForm
  , prVerified :: Bool
    -- ^ GHC's parser read the text and the emitter's output as the same tree
  , prRejected :: Maybe (Text, String)
    -- ^ the text with layout that was not used, and how its tree differs
  } deriving (Eq, Show)

-- | curly to Haskell for readers: no position pragmas and, where it can be
-- done, layout in place of the braces and semicolons ("Curly.ToHs.Pretty").
-- The text with layout is only returned when GHC's parser reads it as the
-- tree of the emitter's own output; otherwise the braces stay.
toHsPretty :: EmitOptions -> Text -> Either [(Text, Text)] Pretty
toHsPretty opts src = pretty <$> toHs opts { eoPositions = PositionsHeader } src
  where
    path = T.unpack (eoLinePath opts)
    pretty hs =
      let lexOptions = defaultHsLexOptions { hsQuasiQuotes = named "QuasiQuotes", hsThQuotes = named "TemplateHaskell" }
          header = T.unwords (map hsText (takeWhile (\t -> hsKind t == HsPragma || hsIsTrivia t) (hsLex defaultHsLexOptions hs)))
          named e = e `elem` T.split (\c -> c == ',' || c == ' ') header
          difference = haskellDifference path hs
          braces why rejected = let text = faithful lexOptions hs in Pretty text (PrettyBraces why) (isNothing (difference text)) rejected
      in case prettyLayout lexOptions hs of
           Nothing -> braces "the translation has layout that cannot be kept" Nothing
           Just text -> case difference text of
             Nothing -> Pretty text PrettyLayout True Nothing
             Just d -> braces "with layout the translation would not be the same program" (Just (text, d))

-- | How the syntax trees of two Haskell texts differ ("Curly.ToHs.Compare");
-- 'Nothing' if they do not.  A text GHC's parser does not read differs from
-- everything.
haskellDifference :: FilePath -> Text -> Text -> Maybe String
haskellDifference path a b = case (parseHaskell path a, parseHaskell path b) of
  (Right m, Right n) -> compareModules m n
  (Left failure, _) -> Just failure
  (_, Left failure) -> Just failure
