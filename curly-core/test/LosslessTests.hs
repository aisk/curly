-- |
-- Losslessness and robustness: concatenating the tokens
-- (with their trivia) and concatenating the leaves of the tree both give
-- back the source, for every input, and the parser terminates without
-- raising an exception.
module LosslessTests (losslessTests) where

import Control.Exception (evaluate)
import Data.Array (elems)
import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import System.Timeout (timeout)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Curly.Cst
import Curly.Diagnostic
import Curly.Lexer
import Curly.Parser
import Curly.Position
import Curly.Token
import TestUtil

fixed :: [(String, Text)]
fixed =
  [ ("empty file", "")
  , ("only whitespace", "  \n\t\n")
  , ("only a comment, no final newline", "// c")
  , ("CRLF line ends", "let x = 1\r\nlet y = 2\r\n")
  , ("comments of every kind", "/// doc\nlet x = 1 //^ after\n/** block */ let y = /* a /* nested */ b */ 2 // end\n")
  , ("unterminated block comment", "let x = 1 /* never closed\nlet y = 2\n")
  , ("unterminated string", "let s = \"abc\nlet t = 1\n")
  , ("unterminated quasi-quote", "let s = [sql| abc\nlet t = 1\n")
  , ("stray closers", "let x = 1 ) ] }\nlet y = 2\n")
  , ("unclosed openers", "let x = f(g[h{ 1\n")
  , ("mismatched brackets", "let x = (a]\nlet y = [b)\nlet z = {c)\n")
  , ("dash comment", "let x = 1 -- haskell comment\nlet y = 2\n")
  , ("invalid characters", "let x = \SOH 1 \DEL\n")
  , ("non-ASCII text", "let 名字 = \"值\" // 注释\nlet π = 3.14\n")
  , ("tabs", "let x =\t1\n\tlet y = 2\n")
  , ("angle mismatch recovery", "let v = a<b\nfoo >>= bar\nlet x: Map<k,\nfn f() = 1\n")
  , ("everything wrong", "module\nimport { = \ndata = | deriving\nfn fn fn\nclass { instance }\nexport export @inline\n")
  ]

-- Fragments chosen to hit every lexer mode and every parser entry point.
fragments :: [Text]
fragments =
  [ "let", "fn", "if", "else", "match", "where", "data", "newtype", "type", "class", "instance", "import"
  , "module", "deriving", "forall", "infixl", "pattern", "default", "foreign", "family", "via", "export", "opaque", "hiding", "as"
  , "x", "y", "f", "Con", "M.x", "M.Con", "M.do", "_", "`let`", "0", "42", "1.5e3", "0xFF", "'a'", "\"s\"", "'", "''"
  , "(", ")", "[", "]", "{", "}", "<", ">", ",", ";", "...", "..", ".", "=", "==", "=>", "->", "<-", ":", "::", "|"
  , "@", "\\", "-", "+", "*", "!", "~", "?", "$", "#", "%", ">>", ">>=", "<*>", "<>", "--", "//", "/*", "*/", "/**"
  , "///", "//^", "//~", "{-#", "#-}", "{-# OPTIONS_GHC -Wall #-}", "@inline", "@role(", "[sql|", "|]", "[q| x |]", "[|", "$("
  , " ", "  ", "\n", "\n  ", "\t", "\r\n", "\"", "`", "\SOH", "名", "é"
  ]

newtype Soup = Soup Text
  deriving Show

instance Arbitrary Soup where
  arbitrary = Soup . T.concat <$> listOf (elements fragments)
  shrink (Soup t) = [Soup (T.take n t <> T.drop (n + 1) t) | n <- [0 .. min 40 (T.length t) - 1]]

newtype Bytes = Bytes BS.ByteString
  deriving Show

instance Arbitrary Bytes where
  arbitrary = Bytes . BS.pack <$> listOf (frequency [(6, choose (32, 126)), (1, elements [9, 10, 13]), (2, arbitrary)])
  shrink (Bytes b) = [Bytes (BS.take n b <> BS.drop (n + 1) b) | n <- [0 .. min 40 (BS.length b) - 1]]

-- Everything a consumer can observe: tokens, diagnostics, tree.
-- Returns a description of the first problem.
wellBehaved :: Text -> Maybe String
wellBehaved src
  | Just why <- losslessProblem src = Just why
  | not (monotonic (elems toks)) = Just "token spans are not in source order"
  | any (badSpan . diagSpan) diags = Just "a diagnostic lies outside the source"
  | length (T.unpack (renderDiagnostics "f" src diags)) < 0 = Just "unreachable"
  | T.length (dumpNode defaultDumpOptions tree) < 0 = Just "unreachable"
  | otherwise = Nothing
  where
    result = parseModule src
    toks = lexTokens (lexSource src)
    tree = parseTree result
    diags = parseDiagnostics result
    end = T.length src
    badSpan sp = posOffset (spanStart sp) < 0 || posOffset (spanEnd sp) > end
                 || posOffset (spanStart sp) > posOffset (spanEnd sp)
    monotonic ts = and (zipWith (\a b -> posOffset (spanEnd (tokSpan a)) <= posOffset (spanStart (tokSpan b))) ts (drop 1 ts))

-- Terminates within the time limit, raises no exception, and is well behaved.
robust :: Text -> Property
robust src = ioProperty $ do
  r <- timeout 5000000 (evaluate (wellBehaved src))
  pure $ case r of
    Nothing -> counterexample "did not terminate within 5 seconds" False
    Just (Just why) -> counterexample why False
    Just Nothing -> property True

losslessTests :: TestTree
losslessTests = testGroup "lossless and robust"
  [ testGroup "fixed inputs"
      [ testCase name (maybe (pure ()) (\why -> assertFailure (why ++ ": " ++ show src)) (wellBehaved src))
      | (name, src) <- fixed ]
  , testProperty "random token soup" $ withNumTests 1500 $ \(Soup s) -> robust s
  , testProperty "random bytes (decoded leniently)" $ withNumTests 1000 $ \(Bytes b) ->
      robust (TE.decodeUtf8With TE.lenientDecode b)
  , testProperty "random text" $ withNumTests 500 $ \s -> robust (T.pack s)
  , testProperty "truncations of a valid program" $ \(NonNegative n) ->
      robust (T.take (n `mod` (T.length sampleProgram + 1)) sampleProgram)
  ]

sampleProgram :: Text
sampleProgram = T.unlines
  [ "module Main"
  , "import Data.Map as M"
  , "export data Shape deriving Show, Eq { Circle(Double), Rect { w: Double, h: Double } }"
  , "@inline"
  , "export fn area(s: Shape): Double = match (s) {"
  , "  Circle(r) -> pi * r * r"
  , "  Rect { w, h } | w > 0 -> w * h"
  , "                | otherwise -> 0"
  , "}"
  , "class C<a> where Show<a> { fn m(x: a): Int = 1; type F<a> }"
  , "fn main(): IO<Unit> {"
  , "  let xs <- pure([1, 2 .. 10])"
  , "  forM_(xs) { x =>"
  , "    when(x > -1) { print({ ...cfg, n = read<Int>(x) }.n) }"
  , "  }"
  , "  pure(Unit)"
  , "}"
  ]
