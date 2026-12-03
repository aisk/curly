-- |
-- Module      : Curly.FromHs
-- Description : from-hs: Haskell source to curly source
--
-- The pipeline, and the round trip that checks it:
--
-- > H --fromHs--> C --toHs (curly-core)--> H'        compare (parse H) (parse H')
module Curly.FromHs
  ( Options (..)
  , defaultOptions
  , Skip (..)
  , describeSkip
  , skipCategory
  , Result (..)
  , fromHs
  , toHs
  , toHsWith
  , Pretty (..)
  , PrettyForm (..)
  , toHsPretty
  , haskellDifference
  , RoundTrip (..)
  , roundTrip
  , cabalSettings
  , Language (..)
  , module Curly.FromHs.Convert
  , module Curly.FromHs.Parse
  ) where

import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.List (isSuffixOf, nub)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (takeDirectory, (</>))

import qualified GHC.Data.EnumSet as ES
import GHC.Driver.Flags (Language (..))
import qualified GHC.LanguageExtensions as LE
import GHC.Types.SrcLoc (unLoc)

import Curly.Diagnostic
import Curly.Emit
import Curly.Format
import Curly.HsLex
import Curly.Parser (parseExtensions, parseModuleWith)
import Curly.ToHs.Pretty
import Curly.FromHs.Compare
import Curly.FromHs.Convert
import Curly.FromHs.Parse

data Options = Options
  { optParse   :: ParseOptions
  , optConvert :: ConvertOptions
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options defaultParseOptions defaultConvertOptions

-- | Why a module was not converted.
data Skip
  = SkipCpp
  | SkipLiterate
  | SkipPositionPragmas   -- ^ @LINE@ or @COLUMN@ pragmas: a generated file, positions do not index its text
  | SkipParse String
  | SkipAbandon Abandon
  deriving (Eq, Show)

describeSkip :: Skip -> Text
describeSkip s = case s of
  SkipCpp -> "the module uses CPP"
  SkipLiterate -> "literate Haskell"
  SkipPositionPragmas -> "the file has LINE or COLUMN pragmas (a generated file)"
  SkipParse msg -> "GHC's parser rejects the module: " <> T.pack (takeWhile (/= '\n') (dropWhile isSpace msg))
  SkipAbandon a -> describeAbandon a

-- | A short name for statistics.
skipCategory :: Skip -> Text
skipCategory s = case s of
  SkipCpp -> "cpp"
  SkipLiterate -> "literate"
  SkipPositionPragmas -> "position-pragmas"
  SkipParse _ -> "ghc-parse-error"
  SkipAbandon a -> case a of
    AbNegationFixity{} -> "negation-unknown-fixity"
    AbRawNegation{} -> "negation-in-raw-block"
    AbOther t -> "other:" <> t

data Result = Result
  { rsParsed    :: Parsed
  , rsConverted :: Converted
  }

fromHs :: Options -> FilePath -> Text -> Either Skip Result
fromHs opts path src
  | ".lhs" `isSuffixOf` path = Left SkipLiterate
  | otherwise = case parseHaskell (optParse opts) path src of
      Left UsesCpp -> Left SkipCpp
      Left (ParseError msg)
        | hasPositionPragma src -> Left SkipPositionPragmas
        | otherwise -> Left (SkipParse msg)
      Right pd
        -- the lexer was told not to honour position pragmas, so a real one
        -- is a block comment here (one in a string or a line comment is not)
        | any (\c -> cmKind c == BlockComment && hasPositionPragma (cmText c)) (pdComments pd) -> Left SkipPositionPragmas
        | otherwise -> case convertModule (optConvert opts) pd of
            Left a -> Left (SkipAbandon a)
            Right c -> Right (Result pd (formatted c))
  where
    -- The converter writes every declaration without regard to its width;
    -- curly's formatter breaks the lines that are too wide and settles the
    -- indentation.  It changes no token, so the result of the conversion
    -- stands; should it refuse the text, the text stays as it is.
    formatted c =
      case formatSource defaultFormatOptions { fmtExtensions = map T.pack (poExtensions (optParse opts)) } (cvText c) of
        Right text -> c { cvText = text }
        Left _ -> c

-- | curly to Haskell with curly-core's emitter.
toHs :: FilePath -> Text -> Either [(Text, Text)] Text
toHs = toHsWith []

-- | 'toHs' with extensions that are on without being named in the file: the
-- settings of the package the Haskell module came from.
toHsWith :: [Text] -> FilePath -> Text -> Either [(Text, Text)] Text
toHsWith exts path src = case emitSource (defaultEmitOptions (T.pack path)) { eoExtensions = exts } src of
  (_, Just r) -> Right (erText r)
  (diags, Nothing) -> Left [(diagRule d, renderDiagnostic path src d) | d <- diags, isError d]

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
-- tree of the emitter's own output; otherwise the braces stay.  A file with
-- preprocessor directives cannot be parsed before the preprocessor has run,
-- so it keeps its braces and is not verified.
toHsPretty :: [Text] -> FilePath -> Text -> Either [(Text, Text)] Pretty
toHsPretty exts path src =
  case emitSource (defaultEmitOptions (T.pack path)) { eoExtensions = exts, eoPositions = PositionsHeader } src of
    (diags, Nothing) -> Left [(diagRule d, renderDiagnostic path src d) | d <- diags, isError d]
    (_, Just r) ->
      let hs = erText r
          on e = S.member e (parseExtensions (parseModuleWith exts src))
          -- the lexical modes of the output are those of the source
          lexOptions = defaultHsLexOptions
            { hsCpp = on "CPP", hsQuasiQuotes = on "QuasiQuotes"
            , hsThQuotes = on "TemplateHaskell" || on "TemplateHaskellQuotes"
            , hsUnboxed = on "UnboxedTuples" || on "UnboxedSums", hsMultiline = on "MultilineStrings"
            , hsMagicHash = on "MagicHash", hsRecursiveDo = named "RecursiveDo", hsArrows = named "Arrows" }
          -- the emitter switches these on in the header of its output when the source needs them
          header = T.unwords (map hsText (takeWhile (\t -> hsKind t == HsPragma || hsIsTrivia t) (hsLex defaultHsLexOptions hs)))
          named e = on e || e `elem` T.split (\c -> c == ',' || c == ' ') header
          po = defaultParseOptions { poExtensions = map T.unpack exts }
          reference = parseHaskell po { poPosPragmas = True } path hs
          difference = haskellDifference exts path hs
          sameTree text = difference text == Nothing
          braces why rejected = let text = faithful lexOptions hs in Pretty text (PrettyBraces why) (sameTree text) rejected
      in Right $ case (reference, prettyLayout lexOptions hs) of
           (Left UsesCpp, _) -> braces "the file uses the preprocessor" Nothing
           (Left (ParseError _), _) ->
             braces "GHC's parser does not read the translation (an extension that is not named in the file?)" Nothing
           (_, Nothing) -> braces "the translation has layout that cannot be kept" Nothing
           (Right _, Just text) -> case difference text of
             Nothing -> Pretty text PrettyLayout True Nothing
             Just d -> braces "with layout the translation would not be the same program" (Just (text, d))

-- | How the syntax trees of two Haskell texts differ, as the round-trip
-- comparer sees them ("Curly.FromHs.Compare"); 'Nothing' if they do not.
-- The first text may have position pragmas.  A text GHC's parser does not
-- read differs from everything.
haskellDifference :: [Text] -> FilePath -> Text -> Text -> Maybe String
haskellDifference exts path reference text =
  case (parseHaskell po { poPosPragmas = True } path reference, parseHaskell po path text) of
    (Right a, Right b) -> compareModules Nothing (unLoc (pdModule a)) (unLoc (pdModule b))
    (Left failure, _) -> Just (show failure)
    (_, Left failure) -> Just (show failure)
  where po = defaultParseOptions { poExtensions = map T.unpack exts }

data RoundTrip
  = RoundTripOk
  | CurlyRejected [(Text, Text)]  -- ^ curly-core does not accept what from-hs wrote: rule and message
  | GeneratedRejected String      -- ^ GHC's parser does not accept what the emitter wrote
  | AstDiffers String
  deriving (Eq, Show)

-- | @H → curly → H'@ and the comparison of the two trees.
roundTrip :: Options -> FilePath -> Result -> RoundTrip
roundTrip opts path (Result pd cv) = case toHsWith (map T.pack (poExtensions (optParse opts))) (path ++ ".curly") (cvText cv) of
  Left diags -> CurlyRejected diags
  Right hs' ->
    -- the generated file is read with the extensions of the original (the
    -- ones that do not come from its own pragmas are project settings) plus
    -- its own header, which adds the emitter's automatic extensions
    let po = (optParse opts) { poPosPragmas = True }
    in case parseHaskell po (path ++ ".gen.hs") hs' of
         Left failure -> GeneratedRejected (show failure)
         Right pd' ->
           let lexNeg = ES.member LE.LexicalNegation (pdExtensions pd)
               scopes = if lexNeg then Nothing else Just (cvNegScopes cv)
           in maybe RoundTripOk AstDiffers (compareModules scopes (unLoc (pdModule pd)) (unLoc (pdModule pd')))

-- | The @default-language@ and @default-extensions@ of the package a file
-- belongs to: the nearest @.cabal@ file above it, read textually, all
-- components together (cruder than parsing the file with Cabal-syntax).
cabalSettings :: FilePath -> IO (Maybe Language, [String])
cabalSettings file = go (takeDirectory file) (8 :: Int)
  where
    go _ 0 = pure (Nothing, [])
    go dir n = do
      ok <- doesDirectoryExist dir
      names <- if ok then listDirectory dir else pure []
      case [dir </> f | f <- names, ".cabal" `isSuffixOf` f] of
        (c : _) -> parse <$> TIO.readFile c
        [] | takeDirectory dir == dir -> pure (Nothing, [])
           | otherwise -> go (takeDirectory dir) (n - 1)
    parse src =
      let ls = map (T.takeWhile (/= '\r')) (T.lines src)
          fields = collect ls
          exts = nub (concat [ws | (k, ws) <- fields, k `elem` ["default-extensions", "extensions"]])
          lang = case [w | (k, w : _) <- fields, k == "default-language"] of
            ws | "Haskell98" `elem` ws -> Just Haskell98
               | "Haskell2010" `elem` ws -> Just Haskell2010
               | "GHC2021" `elem` ws -> Just GHC2021
               | otherwise -> Just Haskell2010   -- what cabal assumes without the field
      in (lang, map T.unpack exts)
    collect [] = []
    collect (l : ls) =
      let stripped = T.stripStart l
          indentOf = T.length l - T.length stripped
          (key, rest) = T.breakOn ":" stripped
      in if not (T.null rest) && T.all (\c -> isAlphaNum c || c == '-') key && not (T.null key)
           then let (cont, more) = span (\x -> T.null (T.strip x) || T.length x - T.length (T.stripStart x) > indentOf) ls
                    body = T.unwords (T.drop 1 rest : cont)
                    ws = filter (not . T.null) (T.words (T.map (\c -> if c == ',' then ' ' else c) body))
                in (T.toLower key, ws) : collect more
           else collect ls

-- | A @LINE@ or @COLUMN@ pragma with its number (text that only mentions
-- the pragma, as the emitter's own source does, is not one).
hasPositionPragma :: Text -> Bool
hasPositionPragma src = any pragma (drop 1 (T.splitOn "{-#" src))
  where
    pragma rest =
      let t = T.stripStart rest
          after = case (T.stripPrefix "LINE" t, T.stripPrefix "COLUMN" t) of
            (Just r, _) -> Just r
            (_, Just r) -> Just r
            _ -> Nothing
      in case after of
           Just r | Just (c, _) <- T.uncons (T.stripStart r) -> isDigit c && T.stripStart r /= r
           _ -> False
