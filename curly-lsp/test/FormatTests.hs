-- | @textDocument/formatting@: the edits of the answer, applied to the
-- document, give the text of the formatter.
module FormatTests (tests) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Test.Tasty
import Test.Tasty.HUnit

import Curly.Format
import Curly.Lsp.Json
import Curly.Lsp.Position
import Curly.Lsp.Server (formattingEdits)
import TestUtil

uri :: Text
uri = "file:///work/src/A.curly"

format :: Integer -> Text -> Value
format n u = request n "textDocument/formatting" $ JObject
  [ ("textDocument", JObject [("uri", JString u)])
  , ("options", JObject [("tabSize", JInt 8), ("insertSpaces", JBool False)]) ]

-- | The results of the request with the given id.
results :: Integer -> [Value] -> [Value]
results n out = [r | m <- out, field "id" m == Just (JInt n), Just r <- [field "result" m]]

-- | Apply text edits that do not overlap, as a client does.
apply :: Encoding -> Text -> Value -> Text
apply enc text edits = foldr one text (fromMaybe [] (asArray edits))
  where
    index = lineIndex text
    offset key e = positionToOffset enc index
      ( fromInteger (fromMaybe 0 (path ["range", key, "line"] e >>= asInteger))
      , fromInteger (fromMaybe 0 (path ["range", key, "character"] e >>= asInteger)) )
    -- the edits are applied from the last one back, so the offsets stay valid
    one e t = T.take (offset "start" e) t <> fromMaybe "" (field "newText" e >>= asText) <> T.drop (offset "end" e) t

range :: Value -> Maybe (Integer, Integer, Integer, Integer)
range e = (,,,) <$> n ["range", "start", "line"] <*> n ["range", "start", "character"]
                <*> n ["range", "end", "line"] <*> n ["range", "end", "character"]
  where n ks = path ks e >>= asInteger

samples :: [(String, Text)]
samples =
  [ ("spacing", "module A(a)\n\nfn a(x:Int):Int {\n      let y=x+1;\n  y*2\n}\n")
  , ("only the last line", "fn f(x) = x\nfn g(x)=x")
  , ("only the first line", "fn  f(x) = x\nfn g(x) = x\n")
  , ("characters outside the BMP before the change", "let s = \"😀😀\"; let t=s\nlet u = \"😀\"   ++   s\n")
  , ("blank lines and the end of the file", "\n\nfn f(x) = x\n\n\n\nfn g(x) = x\n\n\n")
  , ("carriage returns", "fn f(x) {\r\n    x\r\n}\r\n")
  , ("a long line", "let v = call(" <> T.intercalate ", " (replicate 30 "argument") <> ")\n")
  , ("comments", "// one\nfn f( x ) = x   // two\n   /* three */\n")
  ]

tests :: TestTree
tests = testGroup "formatting"
  [ testGroup "the edits give the formatted text"
      [ testCase (name ++ ", " ++ show enc) $ do
          let expected = either (error . show) id (formatSource defaultFormatOptions src)
          assertBool "the sample is formatted already" (expected /= src)
          apply enc src (formattingEdits enc [] src) @?= expected
      | (name, src) <- samples, enc <- [Utf16, Utf32] ]
  , testCase "one edit, from the first changed line to the last" $ do
      let src = "fn f(x) = x\nfn g(x) = x\nfn  h(x)=x\nfn  i(x)=x\nfn j(x) = x\n"
          out = run [initialize [], didOpen uri "curly" 1 src, format 2 uri]
      case results 2 out of
        [JArray [e]] -> do
          range e @?= Just (2, 0, 4, 0)
          field "newText" e @?= Just (JString "fn h(x) = x\nfn i(x) = x\n")
        other -> assertFailure (show other)
  , testCase "the positions are in the encoding of the session" $ do
      let src = "let s = \"😀\"\nlet t = \"😀\";let u=s\n"
          character offered = case results 2 (run [initialize offered, didOpen uri "curly" 1 src, format 2 uri]) of
            [edits] -> (apply (if null offered then Utf16 else Utf32) src edits, edits)
            other -> error (show other)
      fst (character []) @?= "let s = \"😀\"\nlet t = \"😀\"; let u = s\n"
      fst (character ["utf-32"]) @?= "let s = \"😀\"\nlet t = \"😀\"; let u = s\n"
  , testCase "no edit for a document that is formatted" $ do
      let out = run [initialize [], didOpen uri "curly" 1 "fn f(x) = x\n", format 2 uri]
      results 2 out @?= [JArray []]
  , testCase "the text is the one of the last change" $ do
      let out = run [initialize [], didOpen uri "curly" 1 "fn f(x) = x\n", didChange uri 2 "fn f(x)=x\n", format 2 uri]
      map (apply Utf16 "fn f(x)=x\n") (results 2 out) @?= ["fn f(x) = x\n"]
  , testCase "null for a document with syntax errors; its diagnostics are published as ever" $ do
      let out = run [initialize [], didOpen uri "curly" 1 "fn f(x) = (x +\n", format 2 uri]
      results 2 out @?= [JNull]
      assertBool "no diagnostics" (any (not . null . summaries) (published uri out))
  , testCase "null for a document that is not open or not a curly source" $ do
      let hs = "file:///work/Plain.hs"
          out = run [initialize [], didOpen hs "haskell" 1 "module  Plain  where\n", format 2 hs, format 3 uri]
      results 2 out ++ results 3 out @?= [JNull, JNull]
  , testCase "a Haskell file that names the preprocessor is formatted, its header kept" $ do
      let hs = "file:///work/Pre.hs"
          src = "{-# OPTIONS_GHC -F -pgmF curly #-}\nmodule Pre(p)\nfn p(x)=x\n"
          out = run [initialize [], didOpen hs "haskell" 1 src, format 2 hs]
      map (apply Utf16 src) (results 2 out) @?= ["{-# OPTIONS_GHC -F -pgmF curly #-}\nmodule Pre (p)\nfn p(x) = x\n"]
  , testCase "the extensions of the server's command line are used" $ do
      let src = "let q=[text|a  b|]\n"
      formattingEdits Utf16 [] src @?= JNull
      apply Utf16 src (formattingEdits Utf16 ["QuasiQuotes"] src) @?= "let q = [text|a  b|]\n"
  ]
