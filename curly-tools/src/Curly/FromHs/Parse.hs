{-# LANGUAGE TypeApplications #-}
-- |
-- Module      : Curly.FromHs.Parse
-- Description : GHC's parser, as from-hs needs it
--
-- This is one of the three modules of the package that use the GHC API (the
-- others are "Curly.FromHs.Convert" and "Curly.FromHs.Compare").  It uses
-- the @ghc@ library that ships with the compiler instead of
-- @ghc-lib-parser@; nothing here is specific to one or the other except the
-- package name.
--
-- The extensions in force come from a base language, from extension names
-- given by the caller (the @default-extensions@ of a package), and from the
-- @LANGUAGE@ and @OPTIONS_GHC -X@ pragmas of the file.
module Curly.FromHs.Parse
  ( Parsed (..)
  , Comment (..)
  , CommentKind (..)
  , ParseOptions (..)
  , defaultParseOptions
  , ParseFailure (..)
  , parseHaskell
  , parseFragment
  , extensionsOf
  , sliceSpan
  , spanStart
  , spanEnd
  ) where

import Data.List (foldl')
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.IntMap.Strict as IM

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

import Curly.FromHs.Cpp (blankDirectives)

data CommentKind = LineComment | BlockComment
  deriving (Eq, Show)

-- | A comment of the source, with the text GHC's lexer gives (delimiters included).
data Comment = Comment
  { cmKind  :: !CommentKind
  , cmStart :: !(Int, Int)     -- ^ line and column, from 1
  , cmEnd   :: !(Int, Int)     -- ^ exclusive
  , cmText  :: !Text
  } deriving (Eq, Show)

data Parsed = Parsed
  { pdModule     :: Located (HsModule GhcPs)
  , pdComments   :: [Comment]            -- ^ in source order; pragmas of the file header are comments here
  , pdExtensions :: ES.EnumSet LE.Extension
  , pdSource     :: Text
  , pdLines      :: IM.IntMap Text   -- ^ by line number, from 1
  }

data ParseOptions = ParseOptions
  { poLanguage   :: !(Maybe Language)   -- ^ 'Nothing': what @ghc@ uses on its own (GHC2021)
  , poExtensions :: [String]            -- ^ names as in a @LANGUAGE@ pragma, @NoX@ included
  , poPosPragmas :: !Bool               -- ^ honour @LINE@ and @COLUMN@ (for generated files)
  , poPreprocessed :: !Bool             -- ^ the text is the output of the preprocessor: @CPP@ is not a reason to refuse it
  } deriving (Eq, Show)

defaultParseOptions :: ParseOptions
defaultParseOptions = ParseOptions Nothing [] False False

data ParseFailure
  = UsesCpp
  | ParseError String
  deriving (Eq, Show)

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
extensionsOf :: ParseOptions -> Text -> ES.EnumSet LE.Extension
extensionsOf po src =
  let base = ES.fromList (languageExtensions (Just (maybe GHC2021 id (poLanguage po))))
      given = foldl' applyExtension base (poExtensions po)
      -- the header is read before the preprocessor runs: the pragmas of all
      -- branches count, and a directive line is not a token
      buf = stringBufferFromByteString (TE.encodeUtf8 (blankDirectives src))
      (_, opts) = getOptions (mkOpts given True) buf "<from-hs>"
      names = concatMap (optionExts . unLoc) opts
  in foldl' applyExtension given names
  where
    optionExts o = case o of
      ('-' : 'X' : name) -> [name]
      "-cpp" -> ["CPP"]
      _ -> []

-- | Parse a module; the comments come from a separate run of the lexer.
parseHaskell :: ParseOptions -> FilePath -> Text -> Either ParseFailure Parsed
parseHaskell po path src
  | ES.member LE.Cpp exts && not (poPreprocessed po) = Left UsesCpp
  | otherwise = case parseFragment exts (poPosPragmas po) path 1 src of
      Right (m, comments) -> Right (Parsed m comments exts src (IM.fromList (zip [1 ..] (T.lines src))))
      Left msg -> Left (ParseError msg)
  where
    exts = extensionsOf po src

-- | Parse a piece of a file that starts at the given line as a module of
-- its own: a module header and its body, or imports and declarations
-- without a header.
parseFragment :: ES.EnumSet LE.Extension -> Bool -> FilePath -> Int -> Text
              -> Either String (Located (HsModule GhcPs), [Comment])
parseFragment exts posPragmas path line src = case unP P.parseModule st of
  POk st' m
    | errorsFound (getPsErrorMessages st') -> Left (messages st')
    | otherwise -> Right (m, comments)
  PFailed st' -> Left (messages st')
  where
    opts = mkOpts exts posPragmas
    buf = stringBufferFromByteString (TE.encodeUtf8 src)
    start = mkRealSrcLoc (mkFastString path) line 1
    st = initParserState opts buf start
    messages s = showSDocUnsafe (pprMessages (defaultDiagnosticOpts @PsMessage) (getPsErrorMessages s))
    comments = case lexTokenStream opts buf start of
      POk _ toks -> concatMap comment toks
      PFailed _ -> []
    comment (L sp t) = case (t, sp) of
      (ITlineComment s _, RealSrcSpan r _) -> [mk LineComment s r]
      (ITblockComment s _, RealSrcSpan r _) -> [mk BlockComment s r]
      _ -> []
    mk k s r = Comment k (srcSpanStartLine r, srcSpanStartCol r) (srcSpanEndLine r, srcSpanEndCol r) (T.pack s)

spanStart, spanEnd :: SrcSpan -> Maybe (Int, Int)
spanStart sp = case sp of
  RealSrcSpan r _ -> Just (srcSpanStartLine r, srcSpanStartCol r)
  _ -> Nothing
spanEnd sp = case sp of
  RealSrcSpan r _ -> Just (srcSpanEndLine r, srcSpanEndCol r)
  _ -> Nothing

-- | The source text between two positions (the end is exclusive).  GHC's
-- columns advance to the next tab stop at a tab, so a column is turned into
-- a character index by replaying the line.
sliceSpan :: Parsed -> (Int, Int) -> (Int, Int) -> Text
sliceSpan pd (l1, c1) (l2, c2)
  | l1 == l2 = T.take (ix l2 c2 - ix l1 c1) (T.drop (ix l1 c1) (lineAt l1))
  | otherwise = T.intercalate "\n" $
      [T.drop (ix l1 c1) (lineAt l1)] ++ [lineAt l | l <- [l1 + 1 .. l2 - 1]] ++ [T.take (ix l2 c2) (lineAt l2)]
  where
    lineAt l = IM.findWithDefault "" l (pdLines pd)
    ix l c = go 1 0 (T.unpack (lineAt l))
      where
        go col i cs
          | col >= c = i
          | otherwise = case cs of
              [] -> i
              ('\t' : rest) -> go (((col - 1) `div` 8 + 1) * 8 + 1) (i + 1) rest
              (_ : rest) -> go (col + 1) (i + 1) rest
