-- |
-- The example files of @test/data@ as tests.
--
-- * Every file of @test/data/examples@ is listed in 'examples' with the
--   diagnostics it is expected to produce: none for most.  A file that is
--   added or removed makes 'examples' stale and fails the "inventory" test.
-- * The clean examples have golden files with the text form of their syntax
--   tree (@test/golden/*.cst@).
-- * The cells of @test/data/cells.txt@ must parse as a declaration,
--   expression, statement, type or pattern, except for the ones listed in
--   'cellExceptions'.
module ExampleTests
  ( exampleTests
  , emittedExamples
  , cellExceptions
  , cellWrappings
  ) where

import qualified Data.ByteString.Lazy as BL
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit

import Curly.Cst
import Curly.Diagnostic
import Curly.Parser
import Examples
import TestUtil

data Mode
  = Decls   -- ^ the file is a sequence of declarations
  | Tokens  -- ^ only lexed: the file illustrates the line break rules with fragments

-- (example, mode, expected rule identifiers in source order)
examples :: [(String, Mode, [Text])]
examples =
  [ ("line-breaks", Tokens, [])
  , ("declarations", Decls, [])
  , ("expressions", Decls, [])
  , ("modules", Decls, [])
  , ("program", Decls, [])
  ]

-- Cells that are not parseable on their own, with the reason.
cellExceptions :: [(Text, String)]
cellExceptions =
  [ ("P { x: !Int }", "a fragment: one constructor")
  ]

cellParses :: Text -> Bool
cellParses code = any (null . parseDiagnostics . parseModule) (cellWrappings code)

-- | The ways a cell is completed to a file: as a declaration, an
-- expression, a statement, a type and a pattern.
cellWrappings :: Text -> [Text]
cellWrappings code =
  [ code <> "\n"
  , "let v = " <> code <> "\n"
  , "let main = do {\n  " <> code <> "\n  pure(Unit)\n}\n"
  , "let v: " <> code <> " = v\n"
    -- a definition at the top level has no `!`
  , if "!" `T.isPrefixOf` code then "let main = do {\n  let " <> code <> " = v\n  pure(Unit)\n}\n" else "let " <> code <> " = v\n"
  ]

isParsed :: Mode -> Bool
isParsed mode = case mode of Tokens -> False; _ -> True

-- | The examples the emitter is tested on: those that parse without a
-- diagnostic, by name, with their source.
emittedExamples :: [(String, Text)] -> [(String, Text)]
emittedExamples found =
  [ (name, src) | (name, mode, []) <- examples, isParsed mode, Just src <- [lookup name found] ]

exampleTests :: [(String, Text)] -> [Cell] -> TestTree
exampleTests found cells = testGroup "examples (test/data)"
  [ testCase "inventory: every file of test/data/examples is classified" $
      sort (map fst found) @?= sort [name | (name, _, _) <- examples]
  , testGroup "example files"
      [ testCase name $ do
          assertLossless src
          case mode of
            Tokens -> lexRules src @?= expected
            _ -> do
              let result = parseModule src
                  shown = T.unpack (renderDiagnostics name src (parseDiagnostics result))
              assertEqual shown expected (map diagRule (parseDiagnostics result))
      | (name, mode, expected) <- examples, Just src <- [lookup name found] ]
  , testGroup "syntax trees (golden)"
      [ goldenVsString name ("test/golden/" ++ name ++ ".cst") $
          pure (BL.fromStrict (TE.encodeUtf8 (dumpNode defaultDumpOptions (parseTree (parseModule src)))))
      | (name, mode, []) <- examples, isParsed mode, Just src <- [lookup name found] ]
  , testGroup "cells"
      [ testCase (T.unpack (cellTopic c) ++ ": " ++ T.unpack (cellCode c)) $ do
          assertLossless (cellCode c)
          case lookup (cellCode c) cellExceptions of
            Nothing -> assertBool "does not parse as a declaration, expression, statement, type or pattern"
                         (cellParses (cellCode c))
            Just why -> assertBool ("listed as an exception (" ++ why ++ ") but parses") (not (cellParses (cellCode c)))
      | c <- cells ]
  , testCase "cells: every listed exception occurs in test/data/cells.txt" $
      [code | (code, _) <- cellExceptions, code `notElem` map cellCode cells] @?= []
  ]
