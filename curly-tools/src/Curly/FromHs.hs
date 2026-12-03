-- |
-- Module      : Curly.FromHs
-- Description : from-hs: Haskell source to curly source
--
-- The pipeline, and the round trip that checks it:
--
-- > H --fromHs--> C --toHs (curly-core)--> H'        compare (parse H) (parse H')
--
-- A module with preprocessor directives is cut at the directives
-- ("Curly.FromHs.Cpp") and its round trip is checked after the preprocessor
-- has run on both sides ('roundTripIO').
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
  , roundTripIO
  , resolveIncludes
  , cabalSettings
  , cabalIncludeDirs
  , Language (..)
  , module Curly.FromHs.Convert
  , module Curly.FromHs.Parse
  ) where

import Control.Exception (IOException, SomeException, evaluate, try)
import Control.Monad (forM, unless, void)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, isDigit, isSpace)
import qualified Data.IntMap.Strict as IM
import Data.List (isInfixOf, isSuffixOf, nub, sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import qualified Data.Text.IO as TIO
import System.Directory (doesDirectoryExist, doesFileExist, getTemporaryDirectory, listDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, takeExtension, (</>))
import System.IO (hClose, hGetContents, openTempFile)
import System.Process
import System.Timeout (timeout)

import qualified GHC.Data.EnumSet as ES
import GHC.Driver.Flags (Language (..))
import qualified GHC.LanguageExtensions as LE
import GHC.Hs (getLocA, hsmodDecls, hsmodImports, hsmodName)
import GHC.Types.SrcLoc (unLoc)

import Curly.Diagnostic
import Curly.Emit
import Curly.Format
import Curly.HsLex
import Curly.Parser (parseExtensions, parseModuleWith)
import Curly.ToHs.Pretty
import Curly.FromHs.Compare
import Curly.FromHs.Convert
import Curly.FromHs.Cpp
import Curly.FromHs.Parse

data Options = Options
  { optParse    :: ParseOptions
  , optConvert  :: ConvertOptions
  , optIncludes :: [(Text, Text)]
    -- ^ the files a module with CPP includes, by the name in the directive,
    --   with their text ('resolveIncludes'): the macros they define are known
  , optIncludeDirs :: [FilePath]   -- ^ where the preprocessor looks for included files
  } deriving (Eq, Show)

defaultOptions :: Options
defaultOptions = Options defaultParseOptions defaultConvertOptions [] []

-- | Why a module was not converted.
data Skip
  = SkipCppPosition Int Text
    -- ^ the line of a preprocessor directive that cannot be kept, and what
    --   it is inside of
  | SkipCppParse String        -- ^ a piece between directives that GHC's parser rejects for another reason
  | SkipCppInclude Text        -- ^ an @#include@ of Haskell source
  | SkipCppHeaders             -- ^ a module header in more than one branch
  | SkipLiterate
  | SkipPositionPragmas   -- ^ @LINE@ or @COLUMN@ pragmas: a generated file, positions do not index its text
  | SkipParse String
  | SkipAbandon Abandon
  deriving (Eq, Show)

describeSkip :: Skip -> Text
describeSkip s = case s of
  SkipCppPosition line inside ->
    "the preprocessor directive at line " <> T.pack (show line) <> " is inside " <> inside
    <> " (curly has no place for a directive in the module header or in an import, or for a conditional that begins in one declaration and ends in another)"
  SkipCppParse msg ->
    "GHC's parser rejects a part of the module before the preprocessor has run: "
    <> T.pack (takeWhile (/= '\n') (dropWhile isSpace msg))
  SkipCppInclude file -> "the module includes Haskell source with #include \"" <> file <> "\""
  SkipCppHeaders -> "the module header is written in more than one branch of a preprocessor conditional"
  SkipLiterate -> "literate Haskell"
  SkipPositionPragmas -> "the file has LINE or COLUMN pragmas (a generated file)"
  SkipParse msg -> "GHC's parser rejects the module: " <> T.pack (takeWhile (/= '\n') (dropWhile isSpace msg))
  SkipAbandon a -> describeAbandon a

-- | A short name for statistics.
skipCategory :: Skip -> Text
skipCategory s = case s of
  SkipCppPosition _ inside -> "cpp: directive inside " <> inside
  SkipCppParse _ -> "cpp: not parsed before preprocessing"
  SkipCppInclude _ -> "cpp: #include of Haskell source"
  SkipCppHeaders -> "cpp: several module headers"
  SkipLiterate -> "literate"
  SkipPositionPragmas -> "position-pragmas"
  SkipParse _ -> "ghc-parse-error"
  SkipAbandon a -> case a of
    AbNegationFixity{} -> "negation-unknown-fixity"
    AbRawNegation{} -> "negation-in-raw-block"
    AbDirective{} -> "cpp: directive not between items"
    AbOther t -> "other:" <> t

data Result = Result
  { rsParsed    :: Parsed
    -- ^ for a module with CPP: the first piece, with the comments of all pieces
  , rsConverted :: Converted
  , rsCpp       :: Bool     -- ^ the module has CPP on: its round trip needs the preprocessor
  }

fromHs :: Options -> FilePath -> Text -> Either Skip Result
fromHs opts path src
  | ".lhs" `isSuffixOf` path = Left SkipLiterate
  | ES.member LE.Cpp (extensionsOf (optParse opts) src) = fromHsCpp opts path src
  | otherwise = case parseHaskell (optParse opts) path src of
      Left UsesCpp -> fromHsCpp opts path src
      Left (ParseError msg)
        | hasPositionPragma src -> Left SkipPositionPragmas
        | otherwise -> Left (SkipParse msg)
      Right pd
        -- the lexer was told not to honour position pragmas, so a real one
        -- is a block comment here (one in a string or a line comment is not)
        | any (\c -> cmKind c == BlockComment && hasPositionPragma (cmText c)) (pdComments pd) -> Left SkipPositionPragmas
        | otherwise -> case convertModule (optConvert opts) pd of
            Left a -> Left (SkipAbandon a)
            Right c -> Right (Result pd (formatted opts c) False)

-- The converter writes every declaration without regard to its width;
-- curly's formatter breaks the lines that are too wide and settles the
-- indentation.  It changes no token, so the result of the conversion
-- stands; should it refuse the text, the text stays as it is.
formatted :: Options -> Converted -> Converted
formatted opts c =
  case formatSource defaultFormatOptions { fmtExtensions = map T.pack (poExtensions (optParse opts)) } (cvText c) of
    Right text -> c { cvText = text }
    Left _ -> c

-- | A module with CPP on.  The file is cut at the directives that stand
-- between top-level items ("Curly.FromHs.Cpp"); every part in between is
-- parsed as a module of its own, with the lines of the directives inside
-- its declarations emptied, so that the parser sees the items of every
-- branch.  The parts are converted with the bindings and imports of all of
-- them in view, and the directive lines are copied to where they stood.
fromHsCpp :: Options -> FilePath -> Text -> Either Skip Result
fromHsCpp opts path src = do
  case [f | f <- includesOf src, takeExtension (T.unpack f) `notElem` [".h", ".hpp", ".inc", ".def"]] of
    (f : _) -> Left (SkipCppInclude f)
    [] -> Right ()
  parts <- either (Left . position) Right (regions src)
  parsed <- forM parts $ \p -> case p of
    Left d -> Right (Left d)
    Right r -> Right <$> parseRegion r []
  let pieces = [(pd, inner, chunks) | Right (pd, inner, chunks, _) <- parsed]
      pds = [pd | (pd, _, _) <- pieces]
  unless (length [() | pd <- pds, Just _ <- [hsmodName (unLoc (pdModule pd))]] <= 1) (Left SkipCppHeaders)
  cvs <- case convertFragments (optConvert opts) macros pieces of
    Left (AbDirective l) -> Left (position l)
    Left a -> Left (SkipAbandon a)
    Right cs -> Right cs
  let whole = Converted
        { cvText = assemble (weave parsed cvs)
        , cvDecls = sum (map cvDecls cvs)
        , cvRaw = concatMap cvRaw cvs
        , cvNegScopes = M.unions (map cvNegScopes cvs)
        }
  first <- case pds of
    (pd : _) -> Right pd
    [] -> case parseFragment exts False path 1 "" of
      Right (m, _) -> Right (Parsed m [] exts src lineMap)
      Left msg -> Left (SkipCppParse msg)
  Right (Result first { pdComments = concatMap pdComments pds } (formatted opts whole) True)
  where
    exts = extensionsOf (optParse opts) src
    allLines = T.lines src
    lineMap = IM.fromList (zip [1 ..] allLines)
    macros = riskyMacros (concatMap macrosOf (src : map snd (optIncludes opts)))
    position l = SkipCppPosition l (enclosingConstruct allLines l)
    -- Parse a part with the lines of the directives inside its items
    -- emptied.  A top-level item that the parser refuses (two branches of a
    -- conditional that do not read as one item, the use of a macro) is
    -- taken out and kept as text, and the rest is parsed again.
    parseRegion r chunks =
      let n = rgStart r
          inChunk l = any (\(a, b) -> l >= a && l <= b) chunks
          inner = [d | d@(l, _) <- rgInner r, not (inChunk l)]
          emptied = S.fromList (concat [[l .. l + length ls - 1] | (l, ls) <- inner])
          ls = [ if S.member l emptied || inChunk l then "" else t
               | (l, t) <- zip [n ..] (take (rgEnd r - n + 1) (drop (n - 1) allLines)) ]
          texts = [(a, take (b - a + 1) (drop (a - 1) allLines)) | (a, b) <- sortOn fst chunks]
      in case parseFragment exts False path n (T.unlines ls) of
        Left msg
          | hasPositionPragma src -> Left SkipPositionPragmas
          | Just c <- newChunk r chunks msg -> parseRegion r (c : chunks)
          | otherwise -> Left (obstacle r ls msg)
        Right (m, cs)
          | any (\c -> cmKind c == BlockComment && hasPositionPragma (cmText c)) cs -> Left SkipPositionPragmas
          | indented (unLoc m) -> Left (position (n - 1))
          | otherwise -> Right (Parsed m cs exts src lineMap, inner, texts, ls)
    -- The item to take out after a parse error: the one the error is in,
    -- or the one before it when the error is at the first token of an item
    -- (the parser then expected more of the item before).
    newChunk r chunks msg
      | length chunks >= 40 || any (`isInfixOf` msg) ["lexical error", "unterminated", "GHC-21231"] = Nothing
      | otherwise = case errorPosition msg of
          Just (l, c) | l >= rgStart r, l <= rgEnd r ->
            let here = chunkAround allLines (rgStart r) (rgEnd r) l
                before = case here of
                  Just (a, _) | a == l, c == 1, a > rgStart r -> chunkAround allLines (rgStart r) (rgEnd r) (lastCode (a - 1))
                  _ -> Nothing
                lastCode k = case [i | i <- [k, k - 1 .. rgStart r], not (T.null (T.strip (allLines !! (i - 1))))] of
                  (i : _) -> i
                  [] -> k
                fresh x = x `notElem` chunks
                plain (a, b) = not (any (\t -> "module " `T.isPrefixOf` t || "import " `T.isPrefixOf` t) (take (b - a + 1) (drop (a - 1) allLines)))
            in case filter (\x -> fresh x && plain x) (maybe [] (: []) before ++ maybe [] (: []) here) of
                 (x : _) -> Just x
                 [] -> Nothing
          _ -> Nothing
    errorPosition msg = case T.splitOn ":" (T.pack (dropWhile isSpace msg)) of
      (_ : l : c : _) | number l, number c -> Just (read (T.unpack l) :: Int, read (T.unpack c) :: Int)
      _ -> Nothing
    number t = not (T.null t) && T.all isDigit t
    startsInColumnOne sp = maybe True ((== 1) . snd) (spanStart sp)
    indented m = not (all (startsInColumnOne . getLocA) (hsmodImports m) && all (startsInColumnOne . getLocA) (hsmodDecls m))
    -- Why a part does not parse: it ends in the middle of something, or it
    -- is not Haskell before the preprocessor has run.
    obstacle r ls msg
      | rgEnd r < length allLines, errorLine >= lastCodeLine = position (rgEnd r + 1)
      | otherwise = SkipCppParse msg
      where
        lastCodeLine = rgStart r + length (dropWhileEnd' (T.null . T.strip) ls) - 1
        errorLine = case T.splitOn ":" (T.pack (dropWhile isSpace msg)) of
          (_ : l : _) | not (T.null l), T.all isDigit l -> read (T.unpack l)
          _ -> maxBound :: Int
    dropWhileEnd' f = reverse . dropWhile f . reverse
    weave (Left (_, ls) : rest) cs = Left ls : weave rest cs
    weave (Right (_, _, _, ls) : rest) (c : cs) = Right (ls, cvText c) : weave rest cs
    weave _ _ = []
    -- A blank line of the source next to a directive is kept as one blank line.
    assemble parts = T.unlines (squeeze (concatMap part parts))
    part (Left ls) = map (T.dropWhileEnd (== '\r')) ls
    part (Right (ls, text))
      | T.null (T.strip text) = ["" | any blank ls]
      | otherwise = ["" | maybe False blank (safeHead ls)] ++ dropWhileEnd' T.null (dropWhile T.null (T.lines text))
                    ++ ["" | maybe False blank (safeHead (reverse ls))]
    blank = T.null . T.strip
    safeHead xs = case xs of { (x : _) -> Just x; [] -> Nothing }
    squeeze (a : b : more) | T.null a && T.null b = squeeze (b : more)
    squeeze (a : more) = a : squeeze more
    squeeze [] = []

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
  | NotPreprocessed String
    -- ^ a module with CPP that could not be compared: the preprocessor did
    --   not run, or failed on the original, or GHC does not parse what it
    --   made of the original
  deriving (Eq, Show)

-- | @H → curly → H'@ and the comparison of the two trees.
roundTrip :: Options -> FilePath -> Result -> RoundTrip
roundTrip opts path (Result _ cv True) =
  case toHsWith (map T.pack (poExtensions (optParse opts))) (path ++ ".curly") (cvText cv) of
    Left diags -> CurlyRejected diags
    Right _ -> NotPreprocessed "the round trip of a module with CPP needs the preprocessor"
roundTrip opts path (Result pd cv False) = case toHsWith (map T.pack (poExtensions (optParse opts))) (path ++ ".curly") (cvText cv) of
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

-- | 'roundTrip', and for a module with CPP the round trip through the
-- preprocessor: @ghc -E@ runs on the original and on the translation, with
-- the macros GHC defines by itself and every @MIN_VERSION_@ macro the file
-- asks for and GHC does not define taken as true, and the two results are
-- compared.  This checks the branches that these definitions select, not
-- the others.
roundTripIO :: Options -> FilePath -> Result -> IO RoundTrip
roundTripIO opts path r@(Result pd cv isCpp)
  | not isCpp = pure (roundTrip opts path r)
  | otherwise = case toHsWith (map T.pack (poExtensions (optParse opts))) (path ++ ".curly") (cvText cv) of
      Left diags -> pure (CurlyRejected diags)
      Right hs' -> do
        original <- preprocess (pdSource pd)
        case original of
          Left err -> pure (NotPreprocessed ("the preprocessor fails on the module: " ++ err))
          Right a -> case parseHaskell po path a of
            Left failure -> pure (NotPreprocessed ("GHC does not parse the preprocessed module: " ++ show failure))
            Right pa -> do
              generated <- preprocess hs'
              pure $ case generated of
                Left err -> GeneratedRejected ("the preprocessor fails on the translation: " ++ err)
                Right b -> case parseHaskell po (path ++ ".gen.hs") b of
                  Left failure -> GeneratedRejected (show failure)
                  Right pb ->
                    let lexNeg = ES.member LE.LexicalNegation (pdExtensions pa)
                        scopes = if lexNeg then Nothing else Just (cvNegScopes cv)
                    in maybe RoundTripOk AstDiffers (compareModules scopes (unLoc (pdModule pa)) (unLoc (pdModule pb)))
  where
    po = (optParse opts) { poPosPragmas = True, poPreprocessed = True }
    preprocess = runPreprocessor (takeDirectory path : optIncludeDirs opts) (pdSource pd)

-- | Run @ghc -E -cpp@ on a text.  @reference@ is the text whose
-- @MIN_VERSION_@ macros get a definition.
runPreprocessor :: [FilePath] -> Text -> Text -> IO (Either String Text)
runPreprocessor dirs reference text = do
  tmp <- getTemporaryDirectory
  r <- try $ do
    (input, h1) <- openTempFile tmp "fromhs.hs"
    hClose h1
    (macros, h2) <- openTempFile tmp "fromhs.h"
    hClose h2
    let output = input ++ "pp"
        cleanup = mapM_ (\f -> void (try (removeFile f) :: IO (Either IOException ()))) [input, macros, output]
    BS.writeFile input (TE.encodeUtf8 text)
    TIO.writeFile macros (T.unlines (concat
      [ ["#ifndef " <> m, "#define " <> m <> "(a,b,c) 1", "#endif"] | m <- versionMacros ]))
    let args = ["-E", "-cpp", "-optP-include", "-optP" ++ macros] ++ map ("-I" ++) dirs ++ [input, "-o", output]
    result <- runLimited 60 "ghc" args
    out <- case result of
      Just (ExitSuccess, _) -> do
        there <- doesFileExist output
        if there then Right . TE.decodeUtf8With TE.lenientDecode <$> BS.readFile output
                 else pure (Left "the preprocessor wrote nothing")
      Just (_, err) ->
        let ls = filter (not . null) (lines err)
            fatal = [l | l <- ls, "fatal error" `isInfixOf` l]
        in pure (Left (unwords (map (dropWhile isSpace) (if null fatal then take 3 ls else take 1 fatal))))
      Nothing -> pure (Left "the preprocessor did not finish in 60 seconds")
    _ <- either (const (pure 0)) (evaluate . T.length) out
    cleanup
    pure out
  pure (either (\e -> Left (takeWhile (/= '\n') (show (e :: SomeException)))) id r)
  where
    versionMacros = nub
      [ "MIN_VERSION_" <> name
      | rest <- drop 1 (T.splitOn "MIN_VERSION_" reference)
      , let name = T.takeWhile (\c -> isAlphaNum c || c == '_') rest
      , not (T.null name) ]

-- | Run a program with a limit in seconds; 'Nothing' when it was stopped at
-- the limit.  The result is the exit code and standard error.
runLimited :: Int -> FilePath -> [String] -> IO (Maybe (ExitCode, String))
runLimited seconds prog args =
  withCreateProcess (proc prog args) { std_in = NoStream, std_out = CreatePipe, std_err = CreatePipe, create_group = True } $
    \_ mo me ph -> do
      -- the outputs are small; they are read after the process has ended
      r <- timeout (seconds * 1000000) (waitForProcess ph)
      case r of
        Just code -> do
          err <- maybe (pure "") (\h -> hGetContents h >>= \s -> evaluate (length s) >> pure s) me
          maybe (pure ()) hClose mo
          pure (Just (code, err))
        Nothing -> do
          void (try (interruptProcessGroupOf ph) :: IO (Either SomeException ()))
          terminateProcess ph
          _ <- waitForProcess ph
          pure Nothing

-- | The files a module includes with @#include "file"@, looked up next to
-- the module and in the given directories, and the files those include.
resolveIncludes :: [FilePath] -> FilePath -> Text -> IO [(Text, Text)]
resolveIncludes dirs path src = reverse <$> go (3 :: Int) [] (includesOf src)
  where
    -- the files found so far, the last one first
    go _ done [] = pure done
    go depth done (name : rest)
      | depth == 0 || name `elem` map fst done = go depth done rest
      | otherwise = do
          found <- firstExisting [d </> T.unpack name | d <- takeDirectory path : dirs]
          case found of
            Nothing -> go depth done rest
            Just f -> do
              text <- TE.decodeUtf8With TE.lenientDecode <$> BS.readFile f
              done' <- go (depth - 1) ((name, text) : done) (includesOf text)
              go depth done' rest
    firstExisting [] = pure Nothing
    firstExisting (f : fs) = do
      there <- doesFileExist f
      if there then pure (Just f) else firstExisting fs

-- | The @default-language@ and @default-extensions@ of the package a file
-- belongs to: the nearest @.cabal@ file above it, read textually, all
-- components together (cruder than parsing the file with Cabal-syntax).
cabalSettings :: FilePath -> IO (Maybe Language, [String])
cabalSettings file = do
  found <- cabalFields file
  pure $ case found of
    Nothing -> (Nothing, [])
    Just (_, fields) ->
      let exts = nub (concat [ws | (k, ws) <- fields, k `elem` ["default-extensions", "extensions"]])
          lang = case [w | (k, w : _) <- fields, k == "default-language"] of
            ws | "Haskell98" `elem` ws -> Just Haskell98
               | "Haskell2010" `elem` ws -> Just Haskell2010
               | "GHC2021" `elem` ws -> Just GHC2021
               | otherwise -> Just Haskell2010   -- what cabal assumes without the field
      in (lang, map T.unpack exts)

-- | Where the preprocessor finds the files a module of the package
-- includes: the directory of the nearest @.cabal@ file and its
-- @include-dirs@.
cabalIncludeDirs :: FilePath -> IO [FilePath]
cabalIncludeDirs file = do
  found <- cabalFields file
  pure $ case found of
    Nothing -> []
    Just (dir, fields) -> nub (dir : [dir </> T.unpack d | (k, ds) <- fields, k == "include-dirs", d <- ds])

-- | The directory and the fields of the nearest @.cabal@ file above a file,
-- each field with the words of its value.
cabalFields :: FilePath -> IO (Maybe (FilePath, [(Text, [Text])]))
cabalFields file = go (takeDirectory file) (8 :: Int)
  where
    go _ 0 = pure Nothing
    go dir n = do
      ok <- doesDirectoryExist dir
      names <- if ok then listDirectory dir else pure []
      case [dir </> f | f <- names, ".cabal" `isSuffixOf` f] of
        (c : _) -> (\src -> Just (dir, collect (map (T.takeWhile (/= '\r')) (T.lines src)))) <$> TIO.readFile c
        [] | takeDirectory dir == dir -> pure Nothing
           | otherwise -> go (takeDirectory dir) (n - 1)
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
