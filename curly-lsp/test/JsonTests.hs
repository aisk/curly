{-# OPTIONS_GHC -Wno-orphans #-}
module JsonTests (tests) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (ord)
import Data.Either (isLeft)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Numeric (showHex)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import Curly.Lsp.Json

tests :: TestTree
tests = testGroup "json"
  [ testGroup "decode" (zipWith decodes [1 :: Int ..] accepted)
  , testGroup "reject" [testCase (show s) (assertBool (show (decodeText s)) (isLeft (decodeText s))) | s <- rejected]
  , testCase "bytes that are not UTF-8" $ decode (BS.pack [0x22, 0xC3, 0x28, 0x22]) @?= Left "invalid UTF-8"
  , testCase "UTF-8 in a string" $ decode (TE.encodeUtf8 "\"é😀\"") @?= Right (JString "é😀")
  , testCase "an error names its offset" $ decodeText "[1, x]" @?= Left "unexpected character at offset 4"
  , testCase "nesting up to the limit" $ do
      let nested n = T.replicate n "[" <> T.replicate n "]"
      assertBool "at the limit" (not (isLeft (decodeText (nested maxDepth))))
      assertBool "beyond the limit" (isLeft (decodeText (nested (maxDepth + 1))))
      assertBool "objects count too" (isLeft (decodeText (T.replicate (maxDepth + 1) "{\"a\":" <> "1" <> T.replicate (maxDepth + 1) "}")))
  , testCase "a number with a huge exponent does not hang" $ do
      decodeText "1e999999999999" @?= Right (JDouble (1 / 0))
      decodeText "1e-999999999999" @?= Right (JDouble 0)
      decodeText "0e999999999999" @?= Right (JDouble 0)
  , testGroup "encode" [testCase (BC.unpack want) (encode v @?= want) | (v, want) <- encoded]
  , testCase "access" $ do
      let v = JObject [("a", JObject [("b", JInt 1)]), ("a", JNull), ("c", JDouble 2)]
      path ["a", "b"] v @?= Just (JInt 1)
      path ["a", "x"] v @?= Nothing
      field "a" (JArray []) @?= Nothing
      (field "c" v >>= asInteger) @?= Just 2
      asInteger (JDouble 2.5) @?= Nothing
  , testProperty "decode . encode = id" $ \v -> decode (encode v) === Right (v :: Value)
  , testProperty "white space between tokens changes nothing" $ \v ->
      decode (BC.concatMap (\c -> if c `elem` (",:[]{}" :: String) then BC.pack [' ', c, '\n', '\t'] else BC.singleton c) (encode (noStrings v)))
        === Right (noStrings v)
  , testProperty "the output has no raw control characters and is valid UTF-8" $ \v ->
      let out = encode v in BS.all (>= 0x20) out .&&. either (const False) (const True) (TE.decodeUtf8' out)
  , testProperty "every Double is read back from its shortest form" $ \d ->
      not (isNaN d || isInfinite d) ==> decodeText (T.pack (show (d :: Double))) === Right (JDouble d)
  , testProperty "decimal numbers are rounded like GHC's read" $ \(NonNegative m) (NonNegative f) e ->
      let s = show (m :: Integer) ++ "." ++ show (f :: Integer) ++ "e" ++ show (e `mod` 700 - 350 :: Int)
      in counterexample s (decodeText (T.pack s) === Right (JDouble (read s)))
  , testProperty "a string written with \\u escapes only" $ \s ->
      let t = textOf s in decodeText ("\"" <> T.concatMap escapeUnits t <> "\"") === Right (JString t)
  , testProperty "integers of any size" $ \i -> decodeText (T.pack (show (i * 10 ^ (30 :: Int) + i :: Integer))) === Right (JInt (i * 10 ^ (30 :: Int) + i))
  ]
  where
    decodes n (s, v) = testCase (show n ++ " " ++ show (T.take 40 s)) (decodeText s @?= Right v)

accepted :: [(Text, Value)]
accepted =
  [ ("null", JNull), ("true", JBool True), ("false", JBool False)
  , (" \t\r\n 1 \n", JInt 1)
  , ("0", JInt 0), ("-0", JInt 0), ("-12", JInt (-12)), ("123456789012345678901234567890", JInt 123456789012345678901234567890)
  , ("1.5", JDouble 1.5), ("-0.0", JDouble 0), ("1e3", JDouble 1000), ("1E+3", JDouble 1000), ("25e-1", JDouble 2.5)
  , ("0.1", JDouble 0.1), ("1.7976931348623157e308", JDouble 1.7976931348623157e308), ("5e-324", JDouble 5e-324)
  , ("2.2250738585072011e-308", JDouble 2.2250738585072011e-308)
  , ("\"\"", JString ""), ("\"a b\"", JString "a b")
  , ("\"\\\"\\\\\\/\\b\\f\\n\\r\\t\"", JString "\"\\/\b\f\n\r\t")
  , ("\"\\u0041\\u00e9\\u4E2D\"", JString "Aé中")
  , ("\"\\ud83d\\ude00\"", JString "😀")
  , ("\"\\uD83D\\uDE00!\"", JString "😀!")
  -- halves of a surrogate pair on their own
  , ("\"\\ud83d\"", JString "\xFFFD"), ("\"\\ude00\"", JString "\xFFFD")
  , ("\"\\ud83d\\u0041\"", JString "\xFFFD\&A"), ("\"\\ud83dx\"", JString "\xFFFDx")
  , ("\"\\ud83d\\ud83d\\ude00\"", JString "\xFFFD😀")
  , ("\"\\u0000\"", JString "\0")
  , ("[]", JArray []), ("[ ]", JArray []), ("{}", JObject []), ("{ }", JObject [])
  , ("[1,\"a\",[true,[null]],{}]", JArray [JInt 1, JString "a", JArray [JBool True, JArray [JNull]], JObject []])
  , ("{\"a\":1,\"b\":{\"c\":[]}}", JObject [("a", JInt 1), ("b", JObject [("c", JArray [])])])
  , (" { \"a\" : [ 1 , 2 ] , \"\" : null } ", JObject [("a", JArray [JInt 1, JInt 2]), ("", JNull)])
  , ("{\"a\":1,\"a\":2}", JObject [("a", JInt 1), ("a", JInt 2)])
  ]

rejected :: [Text]
rejected =
  [ "", " ", "tru", "nul", "True", "NaN", "Infinity", "'a'"
  , "01", "-", "-a", "+1", ".5", "1.", "1.e3", "1e", "1e+", "0x10", "1 2", "--1"
  , "\"abc", "\"\\x\"", "\"\\u12\"", "\"\\u12g4\"", "\"\\", "\"a\nb\"", "\"\t\"", "\"\x01\""
  , "[", "[1", "[1,", "[1,]", "[,1]", "[1 2]", "]", "[1]]"
  , "{", "{\"a\"", "{\"a\":", "{\"a\":1", "{\"a\":1,}", "{,}", "{\"a\"}", "{a:1}", "{1:1}", "{\"a\":1 \"b\":2}"
  , "null null", "{} x", "// c\n1", "/* c */ 1", "\xFEFF{}"
  ]

encoded :: [(Value, BS.ByteString)]
encoded =
  [ (JNull, "null"), (JBool True, "true"), (JInt (-5), "-5"), (JDouble 0.5, "0.5"), (JDouble 1e-2, "1.0e-2")
  , (JDouble (0 / 0), "null"), (JDouble (1 / 0), "null")
  , (JString "a\"b\\c/d", "\"a\\\"b\\\\c/d\"")
  , (JString "\n\r\t\b\f\0\x1f\x7f", "\"\\n\\r\\t\\b\\f\\u0000\\u001f\x7f\"")
  , (JString "é中😀", TE.encodeUtf8 "\"é中😀\"")
  , (JArray [], "[]"), (JObject [], "{}")
  , (JObject [("k", JArray [JInt 1, JNull]), ("", JString "")], "{\"k\":[1,null],\"\":\"\"}")
  ]

-- Characters of every kind the reader and the writer treat differently.
textOf :: [Char] -> Text
textOf = T.pack

instance Arbitrary Value where
  arbitrary = sized gen
    where
      gen n
        | n <= 1 = oneof scalars
        | otherwise = oneof (scalars ++
            [ JArray <$> resize 5 (listOf (gen (n `div` 3)))
            , JObject <$> resize 5 (listOf ((,) <$> text <*> gen (n `div` 3)))
            ])
      scalars =
        [ pure JNull, JBool <$> arbitrary, JInt <$> arbitrary
        , JInt <$> ((*) <$> arbitrary <*> pure (2 ^ (70 :: Int)))
        , JDouble <$> arbitrary `suchThat` (\d -> not (isNaN d || isInfinite d))
        , JString <$> text ]
      text = T.pack <$> listOf (frequency
        [ (6, choose ('a', 'z')), (2, elements "\"\\/\n\r\t\b\f\0\x1f \x7f"), (2, elements "é中\x2028\xFFFF")
        , (2, elements "😀\x10000\x10FFFF"), (1, arbitrary) ])
  shrink = \case
    JArray vs -> vs ++ map JArray (shrinkList shrink vs)
    JObject kvs -> map snd kvs ++ map JObject (shrinkList (\(k, v) -> [(k, v') | v' <- shrink v]) kvs)
    JString s -> [JString (T.pack s') | s' <- shrink (T.unpack s)]
    _ -> []

-- Without strings, so that inserting white space around punctuation is safe.
noStrings :: Value -> Value
noStrings = \case
  JString _ -> JNull
  JArray vs -> JArray (map noStrings vs)
  JObject kvs -> JObject [(T.filter (`notElem` (",:[]{}\"\\" :: String)) (T.filter (>= ' ') k), noStrings v) | (k, v) <- kvs]
  v -> v

-- A character as one \uXXXX escape, or as two for a surrogate pair.
escapeUnits :: Char -> Text
escapeUnits c
  | n < 0x10000 = unit n
  | otherwise = unit (0xD800 + (n - 0x10000) `div` 0x400) <> unit (0xDC00 + (n - 0x10000) `mod` 0x400)
  where
    n = ord c
    unit u = "\\u" <> T.justifyRight 4 '0' (T.pack (showHex u ""))
