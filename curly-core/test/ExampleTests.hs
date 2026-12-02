-- |
-- The example files of @test/data@ as tests.
--
-- * Every file of @test/data/examples@ is listed in 'examples' with the
--   diagnostics it is expected to produce: none for most, the
--   @unsupported/...@ rules for the files that show constructs curly
--   recognises but does not translate.  A file that is added or removed
--   makes 'examples' stale and fails the "inventory" test.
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
  [ ("blocks", Decls, [])
  , ("local-definitions", Decls, [])
  , ("line-breaks", Tokens, [])
  , ("modules", Decls, [])
  , ("bindings-1", Decls, [])
    -- the last line is `fn main(): IO<()> { ... }`, an elision, not code
  , ("bindings-2", Decls, ["syntax/body-spread"])
  , ("functions-1", Decls, [])
  , ("functions-2", Decls, [])
  , ("patterns", Decls, [])
  , ("monads", Decls, [])
  , ("data", Decls, [])
  , ("records", Decls, [])
  , ("newtypes", Decls, [])
    -- recognised but not translated: one diagnostic per declaration
  , ("gadts", Decls, ["unsupported/gadt", "unsupported/standalone-deriving", "unsupported/kind-signature"])
  , ("classes", Decls, [ "unsupported/functional-dependencies", "unsupported/associated-types"
                       , "unsupported/associated-types", "unsupported/default-signatures"
                       , "unsupported/associated-types", "unsupported/associated-types" ])
  , ("deriving", Decls, replicate 4 "unsupported/standalone-deriving")
  , ("type-families", Decls, [ "unsupported/type-family", "unsupported/type-instance", "unsupported/type-family"
                             , "unsupported/type-family", "unsupported/data-family", "unsupported/data-instance"
                             , "unsupported/data-instance" ])
  , ("pattern-synonyms", Decls, replicate 5 "unsupported/pattern-synonym")
  , ("other-declarations", Decls, "unsupported/default-declaration" : replicate 4 "unsupported/foreign")
  , ("raw-blocks", Decls, [])
  , ("program", Decls, [])
  ]

-- Cells that are not parseable on their own, with the reason.
cellExceptions :: [(Text, String)]
cellExceptions =
  [ ("?x", "implicit parameters: not supported")
  , ("(?x : Int) => T", "implicit parameters: not supported")
  , ("$(p)", "Template Haskell: not supported")
  , ("[re|...|]", "quasi-quotes: not supported")
  , ("$(mkLenses(''Person))", "Template Haskell: not supported")
  , ("$x", "Template Haskell: not supported")
  , ("$$(typed)", "Template Haskell: not supported")
  , ("[| f(x) + 1 |]", "Template Haskell: not supported")
  , ("[e| ... |]", "Template Haskell: not supported")
  , ("[|| e ||]", "Template Haskell: not supported")
  , ("[d| fn id'(x) = x |]", "Template Haskell: not supported")
  , ("[t| Maybe<Int> |]", "Template Haskell: not supported")
  , ("[p| Just(x) |]", "Template Haskell: not supported")
  , ("'map", "Template Haskell: not supported")
  , ("''Maybe", "Template Haskell: not supported")
  , ("type T : Type -> Type", "standalone kind signatures: not supported")
  , ("type role T nominal representational", "role annotations: not supported")
  , ("fn sum'(!acc, x :: xs) = ...", "the right-hand side is an elision")
  , ("{ x: !Int }", "a fragment: the field list of a constructor")
  , ("{-# UNPACK #-} !Int", "a fragment: one constructor field")
  ]

cellParses :: Text -> Bool
cellParses code = any (null . parseDiagnostics . parseModule) (cellWrappings code)

-- | The ways a cell is completed to a file: as a declaration, an
-- expression, a statement, a type and a pattern.
cellWrappings :: Text -> [Text]
cellWrappings code =
  [ code <> "\n"
  , "let v = " <> code <> "\n"
  , "fn main() {\n  " <> code <> "\n  pure(())\n}\n"
  , "v : " <> code <> "\n"
  , "let " <> code <> " = v\n"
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
