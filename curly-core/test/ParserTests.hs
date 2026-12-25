-- |
-- Grammar tests: the cases of @test/data/grammar-cases.txt@, one line of
-- source each, with whether it has to parse.  The shape of the trees is
-- covered by the golden files of "ExampleTests".
module ParserTests (grammarCaseTests) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Diagnostic
import TestUtil

-- | One test per line of the grammar case file.
grammarCaseTests :: Text -> TestTree
grammarCaseTests file = testGroup "grammar cases"
  [ testCase (show n ++ ": " ++ T.unpack (T.unwords [expectation, cat, body])) (check expectation cat body)
  | (n, l) <- zip [1 :: Int ..] (T.lines file)
  , let (code, _) = T.breakOn " // " l
  , (expectation : cat : rest) <- [T.words code]
  , expectation `elem` ["ok", "no"]
  , let body = T.strip (T.drop (T.length expectation + 1 + T.length cat + 1) (T.stripEnd code))
  , not (null rest)
  ]
  where
    wrap cat body = case cat of
      "E" -> "let v = " <> body <> "\n"
      "T" -> "let v: " <> body <> " = v\n"
      "P" | "!" `T.isPrefixOf` body -> "fn f(v) {\n  let " <> body <> " = v\n  v\n}\n"
      "P" -> "let " <> body <> " = v\n"
      _ -> body <> "\n"
    check expect cat body = do
      let src = wrap cat body
          errs = parseErrors src
          shown = T.unpack (renderDiagnostics "case" src errs)
      assertLossless src
      case expect of
        "ok" -> assertBool ("unexpected errors:\n" ++ shown) (null errs)
        _ -> assertBool "expected a syntax error, got none" (not (null errs))
