-- |
-- The formatter ("Curly.Format").
--
-- * Golden files: @test/golden/fmt/NAME.in@ is formatted and compared with
--   @test/golden/fmt/NAME.curly@.
-- * The laws ('formatLaws') on every @.curly@ file of the repository, at
--   the default width and at two narrow ones that force line breaks nearly
--   everywhere: the result is a fixed point, it has the tokens, the
--   occurrence classes, the semicolons and the comments of the source, and
--   the emitter writes the same Haskell tokens and documentation comments
--   for both.
-- * A file with syntax errors is refused with its diagnostics.
-- * The @curly@ blocks of the documentation and the files of the
--   repository are formatted already ('unformatted' lists the exceptions).
--
-- "PropertyTests" applies the same laws to generated sources.
module FormatTests
  ( formatTests
  , formatLaws
  , repositorySources
  ) where

import Control.Monad (filterM, forM)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (isPrefixOf, sort)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (dropExtension, takeExtension, takeFileName, (</>))
import Test.Tasty
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit

import Curly.Diagnostic
import Curly.Emit
import Curly.Format
import Curly.HsLex
import Curly.Parser
import GuideTests (curlyBlocks)

goldenDir :: FilePath
goldenDir = "test/golden/fmt"

-- | The @.curly@ files of the packages, the examples and the editor
-- support, with their paths from the root of the repository; build
-- directories and the directories that start with a dot are not searched.
repositorySources :: IO [(FilePath, Text)]
repositorySources = do
  tops <- filterM (doesDirectoryExist . (".." </>)) ["curly-core", "curly", "curly-lsp", "curly-tools", "examples", "editors", "docs"]
  files <- sort . concat <$> mapM go tops
  forM files $ \f -> (,) f . TE.decodeUtf8 <$> BS.readFile (".." </> f)
  where
    go rel = do
      names <- listDirectory (".." </> rel)
      fmap concat $ forM names $ \name -> do
        let path = rel </> name
        isDir <- doesDirectoryExist (".." </> path)
        if isDir
          then if "." `isPrefixOf` name || name `elem` ["dist-newstyle", "node_modules"] then pure [] else go path
          else pure [path | takeExtension name == ".curly"]

-- | Files of the repository that are kept as they are although the
-- formatter would change them, with the reason.
unformatted :: [(FilePath, String)]
unformatted =
  [ ("curly-core/test/golden/emit/extra/Layout.curly", "tabs, odd indentation and line breaks are what the program tests")
  , ("curly/test/compile/programs/Layout.curly", "the same")
  , ("curly-tools/test/samples/Layout.curly", "the same")
  , ("curly-core/test/data/ghc/src/Tabs.curly", "the tab is what the recorded GHC output is about")
  , ("curly-core/test/data/ghc/src/Synth.curly", "a function head over two lines with the columns of the recorded GHC output")
  ]

-- | The Haskell the emitter writes for a source: its tokens, with the
-- documentation comments and without the position pragmas.
emittedTokens :: Text -> Maybe [Text]
emittedTokens src = case emitSource (defaultEmitOptions "p.curly") src of
  (_, Just r) -> Just [T.stripEnd (hsText t) | t <- hsLex lexOptions (erText r), hsPositionPragma t == Nothing]
  (_, Nothing) -> Nothing
  where lexOptions = defaultHsLexOptions { hsQuasiQuotes = True, hsThQuotes = True }

-- | What holds for the formatted text of a source without syntax errors;
-- 'Nothing' if it does, or if the source has errors and is refused.
formatLaws :: FormatOptions -> Text -> Maybe String
formatLaws opts src = case formatSource opts src of
  Left (FormatSyntaxErrors ds)
    | any isError (parseDiagnostics (parseModule src)) && not (null ds) -> Nothing
    | otherwise -> Just "refused although the source has no error"
  Left (FormatInternal why) -> Just ("the check of the formatter failed: " ++ T.unpack why)
  Right out
    | formatSource opts out /= Right out -> Just ("not a fixed point:\n" ++ T.unpack out ++ "\n-- formatted again:\n" ++ either show T.unpack (formatSource opts out))
    | Just why <- formatCheck src out -> Just ("the tokens changed: " ++ T.unpack why)
    | (a, b) <- (emittedTokens src, emittedTokens out), a /= b ->
        Just ("the emitted Haskell changed: " ++ firstDifference a b ++ "\n" ++ T.unpack out)
    | otherwise -> Nothing

firstDifference :: Maybe [Text] -> Maybe [Text] -> String
firstDifference (Just a) (Just b) =
  case dropWhile (uncurry (==)) (zip (map Just a ++ repeat Nothing) (map Just b ++ [Nothing])) of
    ((x, y) : _) -> "token " ++ show (length (takeWhile id (zipWith (==) a b))) ++ ": " ++ show x ++ " became " ++ show y
    [] -> "tokens were dropped at the end"
firstDifference a b = "emitted before: " ++ show (a /= Nothing) ++ ", after: " ++ show (b /= Nothing)

formatTests :: [(FilePath, Text)] -> [(FilePath, Text)] -> IO TestTree
formatTests sources guides = do
  inputs <- sort . filter ((== ".in") . takeExtension) <$> listDirectory goldenDir
  pure $ testGroup "formatter"
    [ testGroup "golden"
        [ goldenVsString name (goldenDir </> dropExtension name ++ ".curly") $ do
            src <- TE.decodeUtf8 <$> BS.readFile (goldenDir </> name)
            pure (BL.fromStrict (TE.encodeUtf8 (either (T.pack . show) id (formatSource defaultFormatOptions src))))
        | name <- inputs ]
    , testGroup "laws on the inputs of the golden files"
        [ testCase (name ++ ", width " ++ show w) $ do
            src <- TE.decodeUtf8 <$> BS.readFile (goldenDir </> name)
            maybe (pure ()) assertFailure (formatLaws defaultFormatOptions { fmtWidth = w } src)
        | name <- inputs, w <- [100, 60, 30] ]
    , testGroup "laws on the files of the repository"
        [ testCase (f ++ ", width " ++ show w) $
            maybe (pure ()) assertFailure (formatLaws defaultFormatOptions { fmtWidth = w } src)
        | (f, src) <- sources, w <- [100, 60, 30] ]
    , testGroup "laws on the code blocks of the documentation"
        [ testCase (file ++ ":" ++ show line ++ ", width " ++ show w) $
            maybe (pure ()) assertFailure (formatLaws defaultFormatOptions { fmtWidth = w } src)
        | (file, text) <- guides, (line, src) <- curlyBlocks text, w <- [100, 40] ]
    , testCase "a file with syntax errors is refused with its diagnostics" $ do
        let src = "fn f(x) = (x +\nlet y = f x\n"
        case formatSource defaultFormatOptions src of
          Left (FormatSyntaxErrors ds) -> do
            assertBool (show ds) (not (null ds) && all isError ds)
            let text = renderFormatError "bad.curly" src (FormatSyntaxErrors ds)
            assertBool (T.unpack text) ("bad.curly:" `T.isPrefixOf` text)
          other -> assertFailure (show other)
    , testCase "the refused files of the repository are the ones with syntax errors" $
        [f | (f, src) <- sources, Left _ <- [formatSource defaultFormatOptions src]]
          @?= [f | (f, src) <- sources, any isError (parseDiagnostics (parseModule src))]
    , testCase "an empty file and a file of comments" $ do
        formatSource defaultFormatOptions "" @?= Right ""
        formatSource defaultFormatOptions "\n\n  \n" @?= Right ""
        formatSource defaultFormatOptions "\n  // only\n\n\n   /* this */  \n" @?= Right "// only\n\n/* this */\n"
    , testCase "the ends of the lines are those of the first line" $ do
        let fmt = formatSource defaultFormatOptions
            crlf = T.replace "\n" "\r\n"
            mixed = "fn f(x) {\n  let y   = x\r\n  /* a\r\n     b */\n  y // c  \r\n}\r\n"
            unix = "fn f(x) {\n  let y = x\n  /* a\n     b */\n  y // c\n}\n"
        fmt mixed @?= Right unix
        fmt ("fn f(x) {\r\n" <> T.drop 10 mixed) @?= Right (crlf unix)
        fmt (crlf unix) @?= Right (crlf unix)
        -- one line without an end, and a first line that is empty
        fmt "let a   = 1" @?= Right "let a = 1\n"
        fmt "\r\nlet a   = 1\nlet b = 2\n" @?= Right "let a = 1\r\nlet b = 2\r\n"
        -- a string is left as it is, with the line ends it has
        let gap = "let s = \"a\\\r\n  \\b\"\n"
        fmt ("let a = 1\n" <> gap) @?= Right ("let a = 1\n" <> gap)
        mapM_ (\src -> maybe (pure ()) assertFailure (formatLaws defaultFormatOptions src))
          [mixed, crlf unix, crlf mixed, "let a = 1\r\n" <> gap]
    , testCase "a semicolon behind another one is dropped" $ do
        let fmt = formatSource defaultFormatOptions
        fmt "fn f() { a();; b() }\n" @?= Right "fn f() { a(); b() }\n"
        fmt "fn f() {\n  a();;\n  b(); ; ;\n  ;\n  c()\n}\n" @?= Right "fn f() {\n  a()\n  b()\n  c()\n}\n"
        fmt "let a = 1;;\n;;let b = 2\n" @?= Right "let a = 1\nlet b = 2\n"
        -- the parser takes the empty statement, and it means nothing
        [d | d <- parseDiagnostics (parseModule "fn f() { a();; b() }\n")] @?= []
        emittedTokens "fn f() { a();; b();;; c() }\n" @?= emittedTokens "fn f() { a(); b(); c() }\n"
    , testGroup "`deriving` stands in a `newtype` as in a `data`"
        [ testCase ("width " ++ show w) $ do
            let fmt = either (T.pack . show) id . formatSource defaultFormatOptions { fmtWidth = w }
                -- the two heads are of one length, so the lines break alike
                asNewtype = T.replace "data Txxx" "newtype T"
            [(d, fmt (asNewtype d)) | d <- derivingForms, asNewtype (fmt d) /= fmt (asNewtype d)] @?= []
        | w <- [100, 40, 20] ]
    , testGroup "the files of the repository are formatted"
        [ testCase f $ case formatSource defaultFormatOptions src of
            Right out | f `elem` map fst unformatted -> assertBool "listed as unformatted, but it is formatted" (out /= src)
                      | otherwise -> assertBool ("curly fmt would change it; run `curly fmt -w " ++ f ++ "`") (out == src)
            Left _ -> pure ()
        | (f, src) <- sources, takeFileName f `notElem` ["line-breaks.curly"] ]
    , testGroup "the code blocks of the documentation are formatted"
        [ testCase (file ++ ":" ++ show line) $ case formatSource defaultFormatOptions src of
            Right out -> assertEqual "curly fmt would change the block" src out
            Left err -> assertFailure (show err)
        | (file, text) <- guides, (line, src) <- curlyBlocks text ]
    ]

-- Type declarations with `deriving` clauses, written as a `data`: with one
-- field in parentheses and with a body in braces, on one line and with the
-- clauses on lines of their own.
derivingForms :: [Text]
derivingForms =
  [ modifier <> "data Txxx" <> params <> rest
  | modifier <- ["", "export "]
  , params <- ["", "<a>", "<a, b>"]
  , clauses <- [ ["deriving Show, Eq"], ["deriving Show, Eq", "deriving newtype Num"]
               , ["deriving Show", "deriving (Semigroup, Monoid) via Sum<Int>"]
               , ["deriving Show", "deriving anyclass NFData", "deriving newtype Num, Ord"] ]
  , sep <- [" ", "\n", "\n      "]
  , let derivings = T.concat (map (sep <>) clauses)
  , rest <- "(Int)" <> derivings <> "\n"
            : [derivings <> " " <> body <> "\n" | body <- ["{ run: Int }", "{ Mk(Int) }", "{\nrun: Int\n}", "{\n  Mk(Int)\n}"]]
  ]
