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
-- placeholders, both kinds of record update, a lambda parameter named
-- `cases`, guards, a `match` and a `let` qualifier.
source :: Text
source = T.unlines
  [ "module M (f, h, c, m, u, w)"
  , ""
  , "/// A documented function."
  , "fn f(x: Int): Int = g(_, 1)(x) - -x + g(_, _)(1, 2)"
  , "fn g(a: Int, b: Int): Int = a + b"
  , "data P { n: Int }"
  , "fn h(p: P, q: P): (P, P) = ({ ...k(p), n = 1 }, { ...q, n = 2 })"
  , "fn k(p: P): P = p"
  , "fn c(): Int -> Int = (cases => cases)"
  , "fn m(x: Int): Int"
  , "  | x > 0 = 1"
  , "  | otherwise = match (x) { 0 -> 1; _ -> 2 }"
  , "fn w<a>("
  , "  x: a,"
  , "): a = x"
  , "let u = [a | let a <- [(1 : Int)], let b = a, b > 0]"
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
     "{-# LINE 13 \"M.curly\" #-}\n   w", "{-# LINE 13 \"M.curly\" #-}   w")
  , ("E1/line-path", "a LINE pragma with another path",
     "{-# LINE 13 \"M.curly\" #-}", "{-# LINE 13 \"N.curly\" #-}")
  , ("E1/line-path", "a LINE pragma without a file name",
     "{-# LINE 13 \"M.curly\" #-}", "{-# LINE 13 #-}")
  , ("E1/line-section", "a LINE pragma outside a synthesized signature",
     "\ndata P =", "\n{-# LINE 6 \"M.curly\" #-}\ndata P =")
  , ("E1/token-line", "an extra line break",
     "\ndata P =", "\n\ndata P =")
  , ("E1/order", "a declaration mapped in front of its predecessor",
     "\n   k :: P", "\n{-# LINE 5 \"M.curly\" #-}\n   k :: P")
  , ("E2/token-column", "an extra blank in front of an identifier",
     "P { n::Int }", "P {  n::Int}")
  , ("E2/column-number", "COLUMN 0",
     "{-# COLUMN 1 #-}module", "{-# COLUMN 0 #-}module")
  , ("E2/layout-brace", "a pragma between a layout keyword and its brace",
     "of {{-# COLUMN 29 #-}0", "of {-# COLUMN 28 #-}{0")
  , ("E2/layout-brace", "a layout keyword without a brace",
     "let{b = a }", "let b = a  ")
  , ("E3/comment", "two minus signs glued into a line comment",
     "- -x", " --x")
  , ("E3/comment", "a minus glued to a closing brace",
     "{ n = 2 })", "{ n = 2 -})")
  , ("E3/operator", "two operators glued into one",
     "= a + b;", "= a +| b;")
  , ("E4/occurrence", "a prefix minus that became loose",
     "- -x +", "- - x+")
  , ("E4/occurrence", "a loose minus that became tight",
     "x  - -x", "x-1 -x")
  , ("E7/placeholder", "a placeholder name bound twice",
     "__arg3", "__arg2")
  , ("E9/record-update", "an update of a call result without parentheses",
     "((    k p){ n = 1 }", "(     k p { n = 1 }")
  , ("E9/record-update", "an update that became a construction",
     "      q{ n = 2 }", "      Q{ n = 2 }")
  , ("E10/semicolon-guard", "a semicolon in front of a guard",
     "\n  | otherwise", ";\n  | otherwise")
  , ("E11/cases", "a lambda parameter `cases` directly after the backslash",
     "(\\({-# COLUMN 23 #-}cases)->", "(\\cases ->")
  ]

headerInjections :: [(Text, String, Text, Text)]
headerInjections =
  [ ("E1/line-section", "a LINE pragma after the header", "\ndata P =", "\n{-# LINE 6 \"M.curly\" #-}\ndata P =")
  , ("E1/token-line", "an extra line break", "\ndata P =", "\n\ndata P =")
  , ("E2/layout-brace", "a layout keyword without a brace", "let{b = a }", "let b = a  ")
  , ("E3/comment", "two minus signs glued into a line comment", "- -x", " --x")
  , ("E4/occurrence", "a prefix minus that became loose", "- -x +", "- - x+")
  , ("E7/placeholder", "a placeholder name bound twice", "__arg3", "__arg2")
  , ("E10/semicolon-guard", "a semicolon in front of a guard", "\n  | otherwise", ";\n  | otherwise")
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
      [ "E1/header", "E1/line-own-line", "E1/line-path", "E1/line-section", "E1/token-line", "E1/order"
      , "E2/token-column", "E2/column-number", "E2/layout-brace", "E3/comment", "E3/operator"
      , "E4/occurrence", "E7/placeholder", "E9/record-update", "E10/semicolon-guard", "E11/cases" ]
