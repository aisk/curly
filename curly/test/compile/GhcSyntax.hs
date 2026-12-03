-- |
-- GHC's own lexer and parser, from the @ghc@ library that ships with the
-- compiler (no ghc-lib-parser).
--
-- 'ghcTokens' lexes a generated file the way GHC does when it compiles it:
-- the @LINE@ and @COLUMN@ pragmas are honoured, so the positions of the
-- tokens are the positions GHC reports in its diagnostics.
{-# LANGUAGE TypeApplications #-}
module GhcSyntax
  ( GhcToken (..)
  , ghcTokens
  , ghcParses
  ) where

import Data.Char (isSpace)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import qualified GHC.Data.EnumSet as ES
import GHC.Data.FastString
import GHC.Data.StringBuffer
import GHC.Driver.Flags (Language (..))
import GHC.Driver.Session (flagSpecFlag, flagSpecName, impliedXFlags, languageExtensions, xFlags)
import qualified GHC.LanguageExtensions as LE
import qualified GHC.Parser as P
import GHC.Parser.Lexer
import GHC.Parser.Errors.Ppr ()
import GHC.Parser.Errors.Types (PsMessage)
import GHC.Types.Error (defaultDiagnosticOpts, errorsFound)
import GHC.Types.SourceText
import GHC.Types.SrcLoc
import GHC.Utils.Error (DiagOpts (..), pprMessages)
import GHC.Utils.Outputable (defaultSDocContext, ppr, showSDocUnsafe)

data GhcToken = GhcToken
  { gtLine :: !Int
  , gtCol  :: !Int
  , gtKind :: !String   -- ^ @"id"@, @"sym"@, @"lit"@ or @"other"@
  , gtText :: !String   -- ^ source text; for @"other"@ the name of the token constructor
  } deriving (Eq, Show)

-- The extensions in force: GHC2021 plus the LANGUAGE pragmas of the file,
-- with the extensions those imply.
extensions :: T.Text -> ES.EnumSet LE.Extension
extensions src = foldl switch (ES.fromList (languageExtensions (Just GHC2021))) (concatMap named pragmas)
  where
    switch set (True, e) = turnOn set e
    switch set (False, e) = ES.delete e set
    turnOn set e = foldl (\s (_, on, e') -> if on then ES.insert e' s else ES.delete e' s)
                         (ES.insert e set) [i | i@(e0, _, _) <- impliedXFlags, e0 == e]
    pragmas = concatMap names (T.splitOn "{-# LANGUAGE " src)
    names chunk = case T.breakOn "#-}" chunk of
      (body, rest) | not (T.null rest), T.length body < 400 -> map T.strip (T.splitOn "," body)
      _ -> []
    -- @NoFoo@ turns @Foo@ off
    named n = case [flagSpecFlag f | f <- xFlags, flagSpecName f == T.unpack n] of
      [] -> [(False, flagSpecFlag f) | Just off <- [T.stripPrefix "No" n], f <- xFlags, flagSpecName f == T.unpack off]
      es -> [(True, e) | e <- es]

parserState :: FilePath -> T.Text -> PState
parserState name src =
  let diag = DiagOpts ES.empty ES.empty False False Nothing defaultSDocContext
      opts = mkParserOpts (extensions src) diag [] False False False True
      input = stringBufferFromByteString (TE.encodeUtf8 src)
  in initParserState opts input (mkRealSrcLoc (mkFastString name) 1 1)

-- | The tokens of a file, or the reason the lexer stopped.
ghcTokens :: FilePath -> T.Text -> Either String [GhcToken]
ghcTokens name src =
  let go = lexer False (\lt -> case unLoc lt of { ITeof -> return []; _ -> (lt :) <$> go })
  in case unP go (parserState name src) of
       POk _ ts -> Right (concatMap token ts)
       PFailed st -> Left (showSDocUnsafe (ppr (getPsErrorMessages st)))

token :: Located Token -> [GhcToken]
token (L sp t) = case sp of
  RealSrcSpan r _ -> [GhcToken (srcSpanStartLine r) (srcSpanStartCol r) kind text]
  _ -> []
  where
    (kind, text) = case t of
      ITvarid s -> ("id", unpackFS s)
      ITconid s -> ("id", unpackFS s)
      ITqvarid (m, s) -> ("id", unpackFS m ++ "." ++ unpackFS s)
      ITqconid (m, s) -> ("id", unpackFS m ++ "." ++ unpackFS s)
      ITvarsym s -> ("sym", unpackFS s)
      ITconsym s -> ("sym", unpackFS s)
      ITqvarsym (m, s) -> ("sym", unpackFS m ++ "." ++ unpackFS s)
      ITqconsym (m, s) -> ("sym", unpackFS m ++ "." ++ unpackFS s)
      ITinteger il -> ("lit", st (il_text il))
      ITrational fl -> ("lit", st (fl_text fl))
      ITstring s _ -> ("lit", st s)
      ITchar s _ -> ("lit", st s)
      -- MagicHash literals: the text is compared without the hashes
      ITprimchar s _ -> ("lit", st s)
      ITprimstring s _ -> ("lit", st s)
      ITprimint s _ -> ("lit", st s)
      ITprimword s _ -> ("lit", st s)
      ITprimfloat fl -> ("lit", st (fl_text fl))
      ITprimdouble fl -> ("lit", st (fl_text fl))
      _ -> ("other", takeWhile (not . isSpace) (show t))
    st (SourceText s) = s
    st NoSourceText = "?"

-- | 'Nothing' if GHC's parser accepts the file, otherwise its messages.
ghcParses :: FilePath -> T.Text -> Maybe String
ghcParses name src = case unP P.parseModule (parserState name src) of
  POk st _
    | errorsFound (getPsErrorMessages st) -> Just (messages st)
    | otherwise -> Nothing
  PFailed st -> Just (messages st)
  where
    messages st = showSDocUnsafe (pprMessages (defaultDiagnosticOpts @PsMessage) (getPsErrorMessages st))
