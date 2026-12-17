{-# LANGUAGE TypeApplications #-}
-- |
-- Module      : Curly.ToHs.Parse
-- Description : GHC's parser
--
-- This is one of the two modules of the package that use the GHC API (the
-- other is "Curly.ToHs.Compare").  The extensions in force are those of
-- GHC2021 and of the pragmas of the file, which is where the emitter names
-- everything it needs.
module Curly.ToHs.Parse
  ( parseHaskell
  ) where

import Data.List (foldl')
import Data.Text (Text)
import qualified Data.Text.Encoding as TE

import qualified GHC.Data.EnumSet as ES
import GHC.Data.FastString (mkFastString)
import GHC.Data.StringBuffer (stringBufferFromByteString)
import GHC.Driver.Flags (Language (..))
import GHC.Driver.Session (flagSpecFlag, flagSpecName, impliedXFlags, languageExtensions, xFlags)
import GHC.Hs (GhcPs, HsModule)
import qualified GHC.LanguageExtensions as LE
import qualified GHC.Parser as P
import GHC.Parser.Errors.Ppr ()
import GHC.Parser.Errors.Types (PsMessage)
import GHC.Parser.Header (getOptions)
import GHC.Parser.Lexer
import GHC.Types.Error (defaultDiagnosticOpts, errorsFound)
import GHC.Types.SrcLoc
import GHC.Utils.Error (DiagOpts (..), pprMessages)
import GHC.Utils.Outputable (defaultSDocContext, showSDocUnsafe)

applyExtension :: ES.EnumSet LE.Extension -> String -> ES.EnumSet LE.Extension
applyExtension set name = case [flagSpecFlag f | f <- xFlags, flagSpecName f == name] of
  (e : _) -> turnOn e
  [] -> case name of
    ('N' : 'o' : rest) | (e : _) <- [flagSpecFlag f | f <- xFlags, flagSpecName f == rest] -> turnOff e
    _ -> set
  where
    turnOn e = foldl' (\s (_, on, e') -> if on then ES.insert e' s else ES.delete e' s)
                      (ES.insert e set) [i | i@(e0, _, _) <- impliedXFlags, e0 == e]
    turnOff e = ES.delete e set

mkOpts :: ES.EnumSet LE.Extension -> Bool -> ParserOpts
mkOpts exts posPragmas =
  let diag = DiagOpts ES.empty ES.empty False False Nothing defaultSDocContext
      names = map flagSpecName xFlags
      supported = ["Haskell98", "Haskell2010", "GHC2021", "Safe", "Trustworthy", "Unsafe"] ++ names ++ map ("No" ++) names
  in mkParserOpts exts diag supported False False True posPragmas

-- | The extensions in force in a file.
extensionsOf :: Text -> ES.EnumSet LE.Extension
extensionsOf src =
  let base = ES.fromList (languageExtensions (Just GHC2021))
      buf = stringBufferFromByteString (TE.encodeUtf8 src)
      (_, opts) = getOptions (mkOpts base True) buf "<to-hs>"
  in foldl' applyExtension base [name | o <- opts, '-' : 'X' : name <- [unLoc o]]

-- | Parse a module, honouring @LINE@ and @COLUMN@ pragmas; @Left@ with the
-- messages of the parser.
parseHaskell :: FilePath -> Text -> Either String (HsModule GhcPs)
parseHaskell path src = case unP P.parseModule st of
  POk st' m
    | errorsFound (getPsErrorMessages st') -> Left (messages st')
    | otherwise -> Right (unLoc m)
  PFailed st' -> Left (messages st')
  where
    opts = mkOpts (extensionsOf src) True
    st = initParserState opts (stringBufferFromByteString (TE.encodeUtf8 src)) (mkRealSrcLoc (mkFastString path) 1 1)
    messages s = showSDocUnsafe (pprMessages (defaultDiagnosticOpts @PsMessage) (getPsErrorMessages s))
