-- |
-- Tests of the invariant checker: the output of the
-- emitter has no violation, and for every invariant the checker implements a
-- violation planted in that output is caught.
--
-- A planted violation is a textual edit of the emitted file.  Each case
-- first asserts that the text it replaces is there, so a change of the
-- emitter cannot turn a case into a test of nothing.
module CheckTests (checkTests) where

import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Check
import Curly.Emit

-- One file with everything the injections need: a module header, a Haddock
-- comment, synthesized signatures (one of them over several lines),
-- both kinds of record update, a lambda parameter named
-- `cases`, guards, a `match` and a `let` qualifier.
source :: Text
source = T.unlines
  [ "module M"
  , ""
  , "/// A documented function."
  , "export fn f(x: Int): Int = g(1, x) - -x + g(x, 2)"
  , "fn g(a: Int, b: Int): Int = a + b"
  , "data P { n: Int }"
  , "export fn h(p: P, q: P): (P, P) = ({ ...k(p), n = 1 }, { ...q, n = 2 })"
  , "fn k(p: P): P = p"
  , "export fn c(): Int -> Int = (cases => cases)"
  , "export fn m(x: Int): Int {"
  , "  let y = x"
  , "  match (y) { 0 -> 1; _ | y > 0 -> 2 | otherwise -> 3 }"
  , "}"
  , "export fn w<a>("
  , "  x: a,"
  , "): a = x"
  , "export let u = [a | let a <- [(1 : Int)], let b = a, b > 0]"
  ]

path :: Text
path = "M.curly"

emitted :: Positions -> Text
emitted positions = case emitSource (defaultEmitOptions path) { eoPositions = positions } source of
  (_, Just r) -> erText r
  (diags, Nothing) -> error ("the checker test source is not emitted: " ++ show diags)

rules :: Positions -> Text -> [Text]
rules positions out = map vRule (checkOutput (CheckOptions path positions) source out)

-- (rule that must fire, what is planted, text to replace, replacement)
injections :: [(Text, String, Text, Text)]
injections =
  [ ("E1/header", "the file does not start with LINE 1",
     "{-# LINE 1 \"M.curly\" #-}\n{-# LANGUAGE", "{-# LINE 2 \"M.curly\" #-}\n{-# LANGUAGE")
  , ("E1/header", "the header names another file",
     "{-# LINE 1 \"M.curly\" #-}\n{-# LANGUAGE", "{-# LINE 1 \"N.curly\" #-}\n{-# LANGUAGE")
  , ("E1/line-own-line", "code after a LINE pragma on its physical line",
     "{-# LINE 14 \"M.curly\" #-}\n          w", "{-# LINE 14 \"M.curly\" #-}          w")
  , ("E1/line-path", "a LINE pragma with another path",
     "{-# LINE 14 \"M.curly\" #-}", "{-# LINE 14 \"N.curly\" #-}")
  , ("E1/line-path", "a LINE pragma without a file name",
     "{-# LINE 14 \"M.curly\" #-}", "{-# LINE 14 #-}")
  , ("E1/token-line", "an extra line break",
     "\ndata P =", "\n\ndata P =")
  , ("E2/column-number", "COLUMN 0",
     "{-# COLUMN 1 #-}module", "{-# COLUMN 0 #-}module")
  , ("E2/layout-brace", "a pragma between a layout keyword and its brace",
     "of {{-# COLUMN 15 #-}0", "of {-# COLUMN 14 #-}{0")
  , ("E2/layout-brace", "a layout keyword without a brace",
     "let {b = a }", "let b = a  ")
  , ("E3/comment", "two minus signs glued into a line comment",
     "- -x", " --x")
  , ("E3/comment", "a minus glued to a closing brace",
     "{n = 2 })", "{n = 2 -})")
  , ("E9/record-update", "an update of a call result without parentheses",
     "(k p) {n = 1 }", " k p  {n = 1 }")
  , ("E9/record-update", "an update that became a construction",
     " q {n = 2 }", " Q {n = 2 }")
  , ("E11/cases", "a lambda parameter `cases` directly after the backslash",
     "(\\({-# COLUMN 30 #-}cases) ->", "(\\cases ->")
  ]

headerInjections :: [(Text, String, Text, Text)]
headerInjections =
  [ ("E2/layout-brace", "a layout keyword without a brace", "let {b = a }", "let b = a  ")
  , ("E3/comment", "two minus signs glued into a line comment", "- -x", " --x")
  , ("E11/cases", "a lambda parameter `cases` directly after the backslash", "(\\(cases)", "(\\cases ")
  ]

checkTests :: TestTree
checkTests = testGroup "invariant checker"
  [ testCase "the emitted file has no violation" $ rules PositionsFull (emitted PositionsFull) @?= []
  , testCase "the emitted file has no violation (--positions=header)" $
      rules PositionsHeader (emitted PositionsHeader) @?= []
  , testCase "the source hash line of `curly build` is accepted" $
      rules PositionsFull (emitted PositionsFull <> sourceHashPrefix <> "0123456789abcdef\n") @?= []
  , testCase "a comment after the last token that is not the hash line is a violation" $
      assertBool "not caught" ("E3/comment" `elem` rules PositionsFull (emitted PositionsFull <> "-- something else\n"))
  , testGroup "planted violations" (map (planted PositionsFull) injections)
  , testGroup "planted violations (--positions=header)" (map (planted PositionsHeader) headerInjections)
  , testCase "every rule of the checker has a planted violation" $
      [r | r <- allRules, r `notElem` [rule | (rule, _, _, _) <- injections]] @?= []
  ]
  where
    planted positions (rule, what, old, new) = testCase (T.unpack rule ++ ": " ++ what) $ do
      let out = emitted positions
      assertBool ("the text to replace is not in the output:\n" ++ T.unpack out) (old `T.isInfixOf` out)
      let found = rules positions (T.replace old new out)
      assertBool ("not caught; violations: " ++ show found) (rule `elem` found)
    allRules =
      [ "E1/header", "E1/line-own-line", "E1/line-path", "E1/token-line"
      , "E2/column-number", "E2/layout-brace", "E3/comment"
      , "E9/record-update", "E11/cases" ]
