module PositionTests (tests) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Curly.Lsp.Header
import Curly.Lsp.Position
import Curly.Position

tests :: TestTree
tests = testGroup "positions and headers"
  [ testCase "units" $ do
      units Utf16 "a😀é\t" @?= 5
      units Utf32 "a😀é\t" @?= 4
  , testCase "offsets: tabs and characters outside the BMP" $ do
      -- curly's columns on line 2: tab 1, x 9, quote 11; none of them is the answer
      let doc = "ab\n\tx \"😀\" y\nz"
          at enc = offsetToLsp enc (lineIndex doc)
      map (at Utf16) [0, 2, 3, 4, 5, 7, 8, 9, 11, 12, 13] @?=
        [(0, 0), (0, 2), (1, 0), (1, 1), (1, 2), (1, 4), (1, 6), (1, 7), (1, 9), (2, 0), (2, 1)]
      map (at Utf32) [7, 8, 9, 11, 13] @?= [(1, 4), (1, 5), (1, 6), (1, 8), (2, 1)]
  , testCase "offsets: line terminators" $ do
      let at = offsetToLsp Utf16 (lineIndex "a\r\nb\rc\n")
      -- a \r \n b \r c \n: inside \r\n is the end of the line; a lone \r ends a line too
      map at [0, 1, 2, 3, 4, 5, 6, 7, 99] @?= [(0, 0), (0, 1), (0, 1), (1, 0), (1, 1), (2, 0), (2, 1), (3, 0), (3, 0)]
      offsetToLsp Utf16 (lineIndex "") 0 @?= (0, 0)
      offsetToLsp Utf16 (lineIndex "") 5 @?= (0, 0)
      offsetToLsp Utf16 (lineIndex "ab") 5 @?= (0, 2)
  , testCase "columns" $ do
      let line = "\tx \"😀\" y"
      map (columnToCharacter Utf16 line) [1, 5, 8, 9, 10, 11, 12, 13, 14, 15, 16, 40] @?= [0, 0, 0, 1, 2, 3, 4, 6, 7, 8, 9, 9]
      map (columnToCharacter Utf32 line) [9, 12, 13, 15] @?= [1, 4, 5, 7]
      -- a tab after two characters still stops at column 9
      map (columnToCharacter Utf16 "ab\tc") [1, 3, 4, 9, 10] @?= [0, 2, 2, 3, 4]
      columnToCharacter Utf16 "" 1 @?= 0
  , testCase "columns, the other way" $ do
      let line = "\tx \"😀\" y"
      -- a character in the middle of a surrogate pair is the one before it
      map (characterToColumn Utf16 line) [0, 1, 2, 3, 4, 5, 6, 7, 9, 11] @?= [1, 9, 10, 11, 12, 12, 13, 14, 16, 18]
      map (characterToColumn Utf32 line) [1, 4, 5, 7] @?= [9, 12, 13, 15]
      map (characterToColumn Utf16 "ab\tc") [0, 2, 3, 4] @?= [1, 3, 9, 10]
      characterToColumn Utf16 "" 0 @?= 1
  , testProperty "offset and (line, column) of every position of a document agree, in both encodings" $
      forAll document $ \doc ->
        let index = lineIndex doc
            ls = T.splitOn "\n" doc
        in conjoin
             [ counterexample (show (p, enc)) $
                 offsetToLsp enc index (posOffset p)
                   === (posLine p - 1, columnToCharacter enc (ls !! (posLine p - 1)) (posCol p))
             | p <- positions doc, enc <- [Utf16, Utf32] ]
  , testProperty "the UTF-16 character is the length of the line's prefix in UTF-16" $
      forAll document $ \doc ->
        conjoin
          [ snd (offsetToLsp Utf16 (lineIndex doc) (posOffset p)) === BS.length (TE.encodeUtf16LE prefix) `div` 2
          | (p, prefix) <- zip (positions doc) (linePrefixes doc) ]
  , testGroup "file header" (zipWith header [1 :: Int ..] headers)
  ]
  where
    header n (src, want) = testCase (show n ++ " " ++ show (T.take 50 src)) (preprocessorOptions src @?= want)

-- Documents with tabs, wide and astral characters; lines end with \n only,
-- as curly's lines do.
document :: Gen Text
document = T.pack <$> listOf (frequency
  [(5, elements "ab "), (2, pure '\t'), (2, elements "😀\x10000"), (1, elements "é中"), (2, pure '\n')])

-- The position before every character and at the end, as curly counts.
positions :: Text -> [Pos]
positions = scanl (flip advanceChar) startPos . T.unpack

-- For each of 'positions', the text between the start of its line and it.
linePrefixes :: Text -> [Text]
linePrefixes doc = [T.takeWhileEnd (/= '\n') p | p <- T.inits doc]

headers :: [(Text, Maybe [Text])]
headers =
  [ ("{-# OPTIONS_GHC -F -pgmF curly #-}\nmodule A", Just [])
  , ("{-# OPTIONS_GHC -F -pgmF=curly #-}", Just [])
  , ("{-# OPTIONS_GHC -F -pgmFcurly #-}", Just [])
  , ("{-# OPTIONS_GHC -pgmF /usr/local/bin/curly -F #-}", Just [])
  , ("{-# OPTIONS_GHC -F -pgmF \"curly\" #-}", Just [])
  , ("{-# options_ghc -F -pgmF curly #-}", Just [])
  , ("{-# OPTIONS -F -pgmF curly #-}", Just [])
  , ("{-#OPTIONS_GHC -F -pgmF curly#-}", Just [])
  , ("\n\n  {-# LANGUAGE LambdaCase #-}\n{-# OPTIONS_GHC -Wall #-}\n{-# OPTIONS_GHC -F -pgmF curly #-}\n", Just [])
  , ("-- a comment\n{- another {- nested -} one -}\n--- dashes\n{-# OPTIONS_GHC -F -pgmF curly #-}", Just [])
  , ("{-# OPTIONS_GHC -F -pgmF curly -optF --lint=off -optF--no-lint=L4 -optF=--positions=header #-}"
    , Just ["--lint=off", "--no-lint=L4", "--positions=header"])
  , ("{-# OPTIONS_GHC -F -pgmF curly #-}\n{-# OPTIONS_GHC -optF --lint=warn #-}", Just ["--lint=warn"])
  -- not curly
  , ("module A where\n", Nothing)
  , ("", Nothing)
  , ("{-# OPTIONS_GHC -Wall #-}\nmodule A where", Nothing)
  , ("{-# OPTIONS_GHC -F -pgmF hspec-discover #-}", Nothing)
  , ("{-# OPTIONS_GHC -F -pgmF curly-tools #-}", Nothing)
  , ("{-# OPTIONS_GHC -F -pgmF curly -pgmF other #-}", Nothing)
  , ("{-# LANGUAGE CPP #-}\n{-# OPTIONS_GHC -F -pgmF #-}", Nothing)
  , ("{-# OPTIONS_GHC -optF curly #-}", Nothing)
  -- GHC stops reading options at the first token, and so at a curly comment
  , ("module A where\n{-# OPTIONS_GHC -F -pgmF curly #-}", Nothing)
  , ("// a curly comment\n{-# OPTIONS_GHC -F -pgmF curly #-}", Nothing)
  , ("/* a curly comment */\n{-# OPTIONS_GHC -F -pgmF curly #-}", Nothing)
  , ("--> not a comment\n{-# OPTIONS_GHC -F -pgmF curly #-}", Nothing)
  , ("{- unterminated\n{-# OPTIONS_GHC -F -pgmF curly #-}", Nothing)
  , ("-- {-# OPTIONS_GHC -F -pgmF curly #-}", Nothing)
  , ("{-# OPTIONS_GHC -F -pgmF curly", Nothing)
  ]
