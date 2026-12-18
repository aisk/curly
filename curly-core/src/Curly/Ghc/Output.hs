-- |
-- Module      : Curly.Ghc.Output
-- Description : The diagnostics in the output of a build
--
-- GHC compiles what curly generates, and thanks to the @LINE@ and @COLUMN@
-- pragmas its diagnostics already name the @.curly@ file, line and column.
-- This module finds them in the output of a build command: GHC's own, or
-- that of cabal, stack or ghcid around it.
--
-- Two formats are read, and a build may mix them:
--
-- * the text format of every GHC,
--
--   > src/Foo.curly:7:21: error: [GHC-83865]
--   >     • Couldn't match expected type ‘Double’ with actual type ‘Int’
--   >   |
--   > 7 |   Rect(w, h) -> w * length(h)
--   >   |                     ^^^^^^^^
--
--   with the position written @7:21@, @7:21-28@ or @(7,21)-(9,4)@, the
--   error code and the warning flags in brackets or absent, and the message
--   on the following indented lines or (older compilers, short messages) on
--   the header line itself;
--
-- * the JSON objects, one per line, of @-fdiagnostics-as-json@ (GHC 9.10
--   and later).
--
-- What the formats say about the end of a span differs, and was checked
-- against GHC 9.4.8, 9.6.6 and 9.12.4:
--
-- * By default the text format gives the start only.  The length of the
--   caret line under the excerpt then gives the end on the same line, and a
--   caret line that ends in @...@ says that the span goes on.
-- * With @-ferror-spans@ the header has both ends, and the end column is
--   that of the last character.
-- * In JSON the end column is the one after the last character.
--
-- Here the end is always exclusive ('ghcEnd').  Lines and columns are GHC's:
-- from 1, a column is a code point, a tab moves to the next column @8k+1@.
--
-- curly's own diagnostics have the same shape with a rule identifier in the
-- brackets (@[syntax/juxtaposition]@), so a build that runs @curly build@
-- first yields those too ('ghcRule').
module Curly.Ghc.Output
  ( GhcSeverity (..)
  , GhcDiagnostic (..)
  , Chunk (..)
  , buildOutputChunks
  , buildOutputChunksFrom
  , parseBuildOutput
  , splitBuildPrefix
  , ghcCodeText
  ) where

import Data.Char (isAlphaNum, isAsciiLower, isDigit, isSpace)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Read as TR

import Curly.Json

data GhcSeverity = GhcError | GhcWarning
  deriving (Eq, Ord, Show)

data GhcDiagnostic = GhcDiagnostic
  { ghcFile     :: !FilePath
    -- ^ as written: relative to the directory the compiler ran in, or absolute
  , ghcStart    :: !(Int, Int)           -- ^ line and column
  , ghcEnd      :: !(Maybe (Int, Int))
    -- ^ line and column after the last character, when the output tells
  , ghcOpenEnd  :: !Bool
    -- ^ the span goes on after 'ghcEnd', on later lines (a caret line that
    -- ends in @...@)
  , ghcSeverity :: !GhcSeverity
  , ghcCode     :: !(Maybe Int)          -- ^ @[GHC-83865]@
  , ghcFlags    :: [Text]                -- ^ @[-Wunused-imports]@: @unused-imports@
  , ghcRule     :: !(Maybe Text)         -- ^ @[lint/shadowing-let]@: a diagnostic of curly itself
  , ghcMessage  :: !Text                 -- ^ without the indentation and the excerpt
  , ghcPackage  :: !(Maybe Text)
    -- ^ the package the build tool said it was building when the diagnostic
    -- appeared; with parallel builds that can be another one
  } deriving (Eq, Show)

-- | @GHC-83865@, as in the output and in the error index.
ghcCodeText :: Int -> Text
ghcCodeText n = "GHC-" <> T.justifyRight 5 '0' (T.pack (show n))

-- | A piece of build output, in order.  The lines are as they were printed
-- (without the line terminator), so that writing all of them reproduces the
-- output.
data Chunk
  = ChunkLine Text
    -- ^ a line that belongs to no diagnostic
  | ChunkDiagnostic GhcDiagnostic [Text] [Text]
    -- ^ a diagnostic, the lines of its header and message, and the lines of
    -- its source excerpt (none for JSON or when the compiler printed none)
  deriving (Eq, Show)

parseBuildOutput :: Text -> [GhcDiagnostic]
parseBuildOutput out = [d | ChunkDiagnostic d _ _ <- buildOutputChunks out]

buildOutputChunks :: Text -> [Chunk]
buildOutputChunks = buildOutputChunksFrom . T.lines

-- | The same for output that is already split into lines.  The result is
-- lazy: a chunk needs only the lines up to the one after it, so output can
-- be handled while the build is running.
buildOutputChunksFrom :: [Text] -> [Chunk]
buildOutputChunksFrom = go Nothing . map prepare
  where
    prepare raw = let (pkg, clean) = stripPrefixes raw in Line raw clean pkg

    go _ [] = []
    go pkg (l : rest)
      | Just p <- buildingPackage (lineText l) = ChunkLine (lineRaw l) : go (Just p) rest
      | Just d <- jsonDiagnostic pkg' (lineText l) = ChunkDiagnostic d [lineRaw l] [] : go pkg rest
      | Just h <- parseHeader (lineText l) =
          let (body, rest') = span (continues . lineText) rest
              (message, excerpt, carets) = splitExcerpt (fst (hdrStart h)) body
          in ChunkDiagnostic (diagnostic pkg' h (map lineText message) carets)
                             (map lineRaw (l : message)) (map lineRaw excerpt)
               : go pkg rest'
      | otherwise = ChunkLine (lineRaw l) : go pkg rest
      where pkg' = case linePackage l of
              Just p -> Just p
              Nothing -> pkg

    -- the message and the excerpt are indented, except for the excerpt line
    -- that starts with its line number; a blank line ends them
    continues t = case T.uncons t of
      Just (c, _)
        | c == ' ' || c == '\t' -> True
        | isDigit c -> " |" `T.isPrefixOf` T.dropWhile isDigit t
      _ -> False

data Line = Line
  { lineRaw     :: Text
  , lineText    :: Text         -- ^ without colours, carriage return and build tool prefix
  , linePackage :: Maybe Text   -- ^ from a @package> @ prefix
  }

-- Remove a trailing carriage return, the escape sequences of a coloured
-- terminal, and the @package> @ in front of every line of a stack build.
stripPrefixes :: Text -> (Maybe Text, Text)
stripPrefixes raw =
  let t = stripAnsi (T.dropWhileEnd (== '\r') raw)
  in case toolPrefix t of
       Just (name, _, body) -> (Just name, body)
       Nothing -> (Nothing, t)

-- The name of the package, the prefix as it is written, and the rest of a
-- line of a stack build of several packages: @pkg> text@, with the names
-- padded to the same width, @pkg   > text@.
toolPrefix :: Text -> Maybe (Text, Text, Text)
toolPrefix t =
  let (name, rest) = T.span (\c -> isAlphaNum c || c `elem` ("-_." :: String)) t
      afterPad = T.dropWhile (== ' ') rest
      pad = T.length rest - T.length afterPad
  in case T.stripPrefix "> " afterPad of
       Just body | not (T.null name), pad <= 40 -> Just (name, T.take (T.length name + pad + 2) t, body)
       _ | not (T.null name), afterPad == ">" -> Just (name, t, "")
         | otherwise -> Nothing

-- | A line of build output without the @package> @ that stack writes in
-- front of it, and that prefix (empty if the line has none), so that the
-- line can be changed and written with its prefix again.
splitBuildPrefix :: Text -> (Text, Text)
splitBuildPrefix raw = case toolPrefix raw of
  Just (_, prefix, body) -> (prefix, body)
  Nothing -> ("", raw)

stripAnsi :: Text -> Text
stripAnsi t
  | T.any (== '\ESC') t = go t
  | otherwise = t
  where
    go s = case T.break (== '\ESC') s of
      (before, rest)
        | T.null rest -> before
        | Just csi <- T.stripPrefix "\ESC[" rest ->
            before <> go (T.drop 1 (T.dropWhile (\c -> not (c >= '@' && c <= '~')) csi))
        | otherwise -> before <> go (T.drop 1 rest)

-- @Building library for pkg-a-0.1.0.0...@ and the like, as cabal prints
-- them: the name of the package.
buildingPackage :: Text -> Maybe Text
buildingPackage t
  | any (`T.isPrefixOf` t) ["Building ", "Preprocessing ", "Configuring "]
  , (_, rest) <- T.breakOnEnd " for " t
  , let name = packageName (T.dropWhileEnd (== '.') rest)
  , not (T.null name), T.all (not . isSpace) name
  = Just name
  | otherwise = Nothing
  where
    -- pkg-a-0.1.0.0: the version is the part after the last dash, when it is one
    packageName ident = case T.breakOnEnd "-" ident of
      (before, version)
        | not (T.null before), not (T.null version), T.all (\c -> isDigit c || c == '.') version ->
            T.dropEnd 1 before
      _ -> ident

-- ---------------------------------------------------------------------------
-- The text format

data Header = Header
  { hdrFile     :: FilePath
  , hdrStart    :: (Int, Int)
  , hdrEnd      :: Maybe (Int, Int)   -- ^ exclusive
  , hdrSeverity :: GhcSeverity
  , hdrCode     :: Maybe Int
  , hdrFlags    :: [Text]
  , hdrRule     :: Maybe Text
  , hdrRest     :: Text               -- ^ a message on the header line
  }

-- @path:POS: severity: [tags] rest@.  The path can contain colons and
-- spaces, so the position is looked for after every colon, from the left.
parseHeader :: Text -> Maybe Header
parseHeader t
  | T.null t || isSpace (T.head t) = Nothing
  | otherwise = listToMaybe (mapMaybe at (T.breakOnAll ":" t))
  where
    at (file, rest)
      -- a time of day in front of a log line is not a file
      | T.null file || T.all isDigit file = Nothing
      | otherwise = do
          (start, end, afterPos) <- position (T.drop 1 rest)
          afterColon <- T.stripPrefix ":" afterPos
          (severity, afterSeverity) <- severityWord (T.stripStart afterColon)
          let (code, flags, rule, message) = tags (T.stripStart afterSeverity)
          pure (Header (T.unpack file) start end severity code flags rule message)

    severityWord s = listToMaybe
      [ (sev, rest)
      | (word, sev) <- [("error:", GhcError), ("warning:", GhcWarning), ("Error:", GhcError), ("Warning:", GhcWarning)]
      , Just rest <- [T.stripPrefix word s] ]

    tags s = case bracket s of
      Just (inner, rest)
        | Just n <- T.stripPrefix "GHC-" inner, Right (code, "") <- TR.decimal n ->
            let (_, fs, r, m) = tags rest in (Just code, fs, r, m)
        | flags@(_ : _) <- warningFlags inner ->
            let (c, fs, r, m) = tags rest in (c, flags ++ fs, r, m)
        | isRule inner -> let (c, fs, _, m) = tags rest in (c, fs, Just inner, m)
      _ -> (Nothing, [], Nothing, s)

    bracket s = do
      body <- T.stripPrefix "[" s
      let (inner, rest) = T.break (== ']') body
      if T.null rest then Nothing else Just (inner, T.stripStart (T.drop 1 rest))

    -- [-Wunused-imports], [-Wunused-imports, -Werror=unused-imports] (9.4),
    -- [-Wunused-imports, Werror=unused-imports] (later)
    warningFlags inner =
      let entries = map T.strip (T.splitOn "," inner)
          isFlag e = "-W" `T.isPrefixOf` e || "Werror=" `T.isPrefixOf` e
      in if all isFlag entries
           then [f | e <- entries, Just f <- [T.stripPrefix "-W" e], not ("error=" `T.isPrefixOf` f), not (T.null f)]
           else []

    -- family/rule-name
    isRule inner = case T.splitOn "/" inner of
      [family, name] -> ok family && ok name
      _ -> False
      where ok w = not (T.null w) && T.all (\c -> isAsciiLower c || isDigit c || c == '-') w

-- A position and what follows it: @7:21@, @7:21-28@, @(7,21)-(9,4)@.
position :: Text -> Maybe ((Int, Int), Maybe (Int, Int), Text)
position s = case T.uncons s of
  Just ('(', s1) -> do
    (a, s2) <- pair s1
    s3 <- T.stripPrefix "-(" s2
    ((l2, c2), s4) <- pair s3
    pure (a, Just (l2, c2 + 1), s4)
  _ -> do
    (line, s1) <- number s
    s2 <- T.stripPrefix ":" s1
    (col, s3) <- number s2
    case T.stripPrefix "-" s3 >>= number of
      Just (col2, s4) -> pure ((line, col), Just (line, col2 + 1), s4)
      Nothing -> pure ((line, col), Nothing, s3)
  where
    number x = case TR.decimal x of
      Right (n, rest) | n >= (1 :: Int), n < 100000000 -> Just (n, rest)
      _ -> Nothing
    pair x = do
      (l, x1) <- number x
      x2 <- T.stripPrefix "," x1
      (c, x3) <- number x2
      x4 <- T.stripPrefix ")" x3
      pure ((l, c), x4)

-- The excerpt is the last three lines of a diagnostic:
--
-- >   |
-- > 7 |   source text
-- >   |   ^^^^^
--
-- It is told from message lines that happen to contain a bar by its shape
-- and by the line number.  The result: the message lines, the excerpt
-- lines, and the number of carets with whether @...@ follows them.
splitExcerpt :: Int -> [Line] -> ([Line], [Line], Maybe (Int, Bool))
splitExcerpt line body = case splitAt (length body - 3) body of
  (message, excerpt@[a, b, c])
    | Just "" <- gutter "" (lineText a)
    , Just _ <- gutter (T.pack (show line)) (lineText b)
    , Just marks <- gutter "" (lineText c)
    , let (carets, rest) = T.span (== '^') (T.stripStart marks)
    , not (T.null carets), rest `elem` ["", "..."]
    -> (message, excerpt, Just (T.length carets, rest == "..."))
  _ -> (body, [], Nothing)
  where
    -- the text after the bar, if the line has this number in front of it
    gutter number t =
      let (digits, rest) = T.span isDigit (T.stripStart t)
      in if digits /= number then Nothing
         else case T.stripPrefix "|" (T.stripStart rest) of
           Just after | T.null number || not (T.null (T.takeWhile (== ' ') rest)) -> Just (T.stripEnd after)
           _ -> Nothing

diagnostic :: Maybe Text -> Header -> [Text] -> Maybe (Int, Bool) -> GhcDiagnostic
diagnostic pkg h body carets = GhcDiagnostic
  { ghcFile = hdrFile h
  , ghcStart = hdrStart h
  , ghcEnd = case (hdrEnd h, carets) of
      (Just end, _) -> Just end
      (Nothing, Just (n, _)) -> Just (fst (hdrStart h), snd (hdrStart h) + n)
      (Nothing, Nothing) -> Nothing
  , ghcOpenEnd = case (hdrEnd h, carets) of
      (Nothing, Just (_, open)) -> open
      _ -> False
  , ghcSeverity = hdrSeverity h
  , ghcCode = hdrCode h
  , ghcFlags = hdrFlags h
  , ghcRule = hdrRule h
  , ghcMessage = T.intercalate "\n" ([hdrRest h | not (T.null (hdrRest h))] ++ dedent body)
  , ghcPackage = pkg
  }

dedent :: [Text] -> [Text]
dedent ls = map (T.stripEnd . T.drop indent) trimmed
  where
    trimmed = reverse (dropWhile (T.null . T.strip) (reverse ls))
    indent = case [T.length (T.takeWhile (== ' ') l) | l <- trimmed, not (T.null (T.strip l))] of
      [] -> 0
      ns -> minimum ns

-- ---------------------------------------------------------------------------
-- JSON

-- One object of @-fdiagnostics-as-json@.  A diagnostic without a span (a
-- message about the command line, say) is left to the surrounding text.
jsonDiagnostic :: Maybe Text -> Text -> Maybe GhcDiagnostic
jsonDiagnostic pkg t
  | not ("{" `T.isPrefixOf` t) = Nothing
  | otherwise = do
      v <- either (const Nothing) Just (decodeText t)
      severity <- field "severity" v >>= asText >>= \case
        "Error" -> Just GhcError
        "Warning" -> Just GhcWarning
        _ -> Nothing
      parts <- field "message" v >>= asArray
      file <- path ["span", "file"] v >>= asText
      start <- point ["span", "start"] v
      let hints = [h | h <- fromMaybe [] (field "hints" v >>= asArray >>= mapM asText), not (T.null h)]
          message = [m | Just m <- map asText parts]
      pure GhcDiagnostic
        { ghcFile = T.unpack file
        , ghcStart = start
        , ghcEnd = point ["span", "end"] v
        , ghcOpenEnd = False
        , ghcSeverity = severity
        , ghcCode = fromInteger <$> (field "code" v >>= asInteger)
        , ghcFlags = fromMaybe [] (path ["reason", "flags"] v >>= asArray >>= mapM asText)
        , ghcRule = Nothing
        , ghcMessage = T.intercalate "\n" (message ++ map ("Suggested fix: " <>) hints)
        , ghcPackage = pkg
        }
  where
    point ks v = do
      l <- path (ks ++ ["line"]) v >>= asInteger
      c <- path (ks ++ ["column"]) v >>= asInteger
      if l >= 1 && c >= 1 then Just (fromInteger l, fromInteger c) else Nothing
