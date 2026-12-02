-- |
-- Module      : Curly.Json
-- Description : A small JSON reader and writer (RFC 8259)
--
-- The language server speaks JSON-RPC and newer compilers can write their
-- diagnostics as JSON, and the packages that usually provide JSON are too
-- heavy for what is needed.  This module reads and writes the whole of JSON
-- and nothing else:
--
-- * a number without fraction and exponent is an 'JInt' of any size; every
--   other number is a 'JDouble', rounded correctly;
-- * strings are 'Text', so a @\\uXXXX@ escape that is half of a surrogate
--   pair without the other half becomes U+FFFD;
-- * an object keeps its members in order, duplicates included; 'field'
--   returns the first;
-- * the reader is strict: no comments, no trailing commas, no control
--   characters in strings, nothing after the value, and at most 'maxDepth'
--   levels of nesting.
module Curly.Json
  ( Value (..)
  , decode
  , decodeText
  , encode
  , encodeBuilder
  , maxDepth
    -- * Access
  , field
  , path
  , asText
  , asInteger
  , asArray
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL
import Data.Char (chr, digitToInt, isHexDigit, ord)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

data Value
  = JNull
  | JBool !Bool
  | JInt !Integer
  | JDouble !Double
  | JString !Text
  | JArray [Value]
  | JObject [(Text, Value)]
  deriving (Eq, Show)

-- | The deepest nesting of arrays and objects the reader accepts.
maxDepth :: Int
maxDepth = 512

-- ---------------------------------------------------------------------------
-- Access

-- | A member of an object; 'Nothing' for anything that is not an object.
field :: Text -> Value -> Maybe Value
field k (JObject kvs) = lookup k kvs
field _ _ = Nothing

path :: [Text] -> Value -> Maybe Value
path ks v = foldl (\acc k -> acc >>= field k) (Just v) ks

asText :: Value -> Maybe Text
asText (JString t) = Just t
asText _ = Nothing

asInteger :: Value -> Maybe Integer
asInteger (JInt i) = Just i
asInteger (JDouble d)
  | not (isNaN d || isInfinite d), fromInteger (truncate d) == d = Just (truncate d)
asInteger _ = Nothing

asArray :: Value -> Maybe [Value]
asArray (JArray vs) = Just vs
asArray _ = Nothing

-- ---------------------------------------------------------------------------
-- Reading

-- | Read one JSON value from UTF-8 bytes.
decode :: BS.ByteString -> Either String Value
decode bytes = case TE.decodeUtf8' bytes of
  Left _ -> Left "invalid UTF-8"
  Right t -> decodeText t

decodeText :: Text -> Either String Value
decodeText input = case value 0 (skipWs input) of
  Left e -> Left (located e)
  Right (v, rest)
    | T.null (skipWs rest) -> Right v
    | otherwise -> Left (located (Err "unexpected characters after the value" (skipWs rest)))
  where
    located (Err msg rest) = msg ++ " at offset " ++ show (T.length input - T.length rest)

-- A message and the input that was left when it was found.
data Err = Err String Text

type Parser a = Text -> Either Err (a, Text)

skipWs :: Text -> Text
skipWs = T.dropWhile (\c -> c == ' ' || c == '\n' || c == '\r' || c == '\t')

isDigit :: Char -> Bool
isDigit c = c >= '0' && c <= '9'

value :: Int -> Parser Value
value depth t = case T.uncons t of
  Nothing -> Left (Err "unexpected end of input" t)
  Just (c, r) -> case c of
    '{' | depth >= maxDepth -> Left (Err "nesting too deep" t)
        | otherwise -> object (depth + 1) (skipWs r)
    '[' | depth >= maxDepth -> Left (Err "nesting too deep" t)
        | otherwise -> array (depth + 1) (skipWs r)
    '"' -> do
      (s, rest) <- string r
      Right (JString s, rest)
    't' -> literal "true" (JBool True)
    'f' -> literal "false" (JBool False)
    'n' -> literal "null" JNull
    _ | c == '-' || isDigit c -> number t
      | otherwise -> Left (Err "unexpected character" t)
  where
    literal word v = case T.stripPrefix word t of
      Just rest -> Right (v, rest)
      Nothing -> Left (Err "unexpected character" t)

array :: Int -> Parser Value
array depth t0 = case T.uncons t0 of
  Just (']', r) -> Right (JArray [], r)
  _ -> go [] t0
  where
    go acc t = do
      (v, rest) <- value depth t
      let rest' = skipWs rest
      case T.uncons rest' of
        Just (',', r) -> go (v : acc) (skipWs r)
        Just (']', r) -> Right (JArray (reverse (v : acc)), r)
        _ -> Left (Err "expected `,` or `]`" rest')

object :: Int -> Parser Value
object depth t0 = case T.uncons t0 of
  Just ('}', r) -> Right (JObject [], r)
  _ -> go [] t0
  where
    go acc t = case T.uncons t of
      Just ('"', r) -> do
        (k, afterKey) <- string r
        let afterKey' = skipWs afterKey
        case T.uncons afterKey' of
          Just (':', r') -> do
            (v, rest) <- value depth (skipWs r')
            let rest' = skipWs rest
            case T.uncons rest' of
              Just (',', r'') -> go ((k, v) : acc) (skipWs r'')
              Just ('}', r'') -> Right (JObject (reverse ((k, v) : acc)), r'')
              _ -> Left (Err "expected `,` or `}`" rest')
          _ -> Left (Err "expected `:`" afterKey')
      _ -> Left (Err "expected a string as member name" t)

-- The rest of a string, after its opening quote.
string :: Parser Text
string = go []
  where
    go acc t =
      let (plain, rest) = T.span (\c -> c /= '"' && c /= '\\' && c >= ' ') t
          acc' = if T.null plain then acc else plain : acc
      in case T.uncons rest of
           Nothing -> Left (Err "unterminated string" rest)
           Just ('"', r) -> Right (T.concat (reverse acc'), r)
           Just ('\\', r) -> escape acc' rest r
           Just _ -> Left (Err "control character in a string" rest)

    escape acc at t = case T.uncons t of
      Just (c, r) -> case c of
        '"' -> go ("\"" : acc) r
        '\\' -> go ("\\" : acc) r
        '/' -> go ("/" : acc) r
        'b' -> go ("\b" : acc) r
        'f' -> go ("\f" : acc) r
        'n' -> go ("\n" : acc) r
        'r' -> go ("\r" : acc) r
        't' -> go ("\t" : acc) r
        'u' -> case hex4 r of
          Nothing -> Left (Err "expected four hexadecimal digits after \\u" at)
          Just (u, r')
            | u >= 0xD800 && u <= 0xDBFF
            , Just ('\\', r1) <- T.uncons r'
            , Just ('u', r2) <- T.uncons r1
            , Just (lo, r3) <- hex4 r2
            , lo >= 0xDC00 && lo <= 0xDFFF ->
                go (T.singleton (chr (0x10000 + (u - 0xD800) * 0x400 + (lo - 0xDC00))) : acc) r3
            -- half a pair: there is no such character
            | u >= 0xD800 && u <= 0xDFFF -> go ("\xFFFD" : acc) r'
            | otherwise -> go (T.singleton (chr u) : acc) r'
        _ -> Left (Err "unknown escape" at)
      Nothing -> Left (Err "unterminated string" t)

    hex4 t =
      let (h, r) = T.splitAt 4 t
      in if T.length h == 4 && T.all isHexDigit h
           then Just (T.foldl' (\a c -> a * 16 + digitToInt c) 0 h, r)
           else Nothing

number :: Parser Value
number t0
  | T.null int = Left (Err "expected a digit" t1)
  | T.length int > 1 && T.head int == '0' = Left (Err "a number cannot start with 0" t1)
  | otherwise = do
      (frac, t3) <- case T.uncons t2 of
        Just ('.', r) ->
          let (ds, r') = T.span isDigit r
          in if T.null ds then Left (Err "expected a digit after the decimal point" r) else Right (Just ds, r')
        _ -> Right (Nothing, t2)
      (ex, t4) <- case T.uncons t3 of
        Just (e, r) | e == 'e' || e == 'E' ->
          let (sign, r') = case T.uncons r of
                Just ('-', x) -> (-1, x)
                Just ('+', x) -> (1, x)
                _ -> (1, r)
              (ds, r'') = T.span isDigit r'
          in if T.null ds then Left (Err "expected a digit in the exponent" r') else Right (Just (sign * digits ds), r'')
        _ -> Right (Nothing, t3)
      case (frac, ex) of
        (Nothing, Nothing) -> Right (JInt (if negative then negate (digits int) else digits int), t4)
        _ ->
          let fracDigits = maybe "" id frac
              d = toDouble (digits (int <> fracDigits)) (T.length int + T.length fracDigits)
                           (maybe 0 id ex - toInteger (T.length fracDigits))
          in Right (JDouble (if negative then negate d else d), t4)
  where
    (negative, t1) = case T.uncons t0 of
      Just ('-', r) -> (True, r)
      _ -> (False, t0)
    (int, t2) = T.span isDigit t1
    digits = T.foldl' (\a c -> a * 10 + toInteger (digitToInt c)) 0

-- | @mantissa * 10 ^ e@ as a Double, correctly rounded; the mantissa was
-- written with @n@ digits.  Exponents far outside the range of a Double are
-- answered without building the power of ten.
toDouble :: Integer -> Int -> Integer -> Double
toDouble mantissa n e
  | mantissa == 0 = 0
  | e + toInteger n > 400 = 1 / 0
  | e + toInteger n < -400 = 0
  | e >= 0 = fromRational (toRational (mantissa * 10 ^ e))
  | otherwise = fromRational (toRational mantissa / toRational (10 ^ negate e :: Integer))

-- ---------------------------------------------------------------------------
-- Writing

-- | UTF-8, without any white space.  A NaN or an infinity, which JSON cannot
-- express, is written as @null@.
encode :: Value -> BS.ByteString
encode = BL.toStrict . B.toLazyByteString . encodeBuilder

encodeBuilder :: Value -> B.Builder
encodeBuilder = \case
  JNull -> "null"
  JBool True -> "true"
  JBool False -> "false"
  JInt i -> B.integerDec i
  JDouble d
    | isNaN d || isInfinite d -> "null"
    | otherwise -> B.string7 (show d)   -- 0.1, 1.0e-2, -0.0: all valid JSON
  JString s -> encodeString s
  JArray vs -> B.char7 '[' <> commaSeparated (map encodeBuilder vs) <> B.char7 ']'
  JObject kvs ->
    B.char7 '{'
      <> commaSeparated [encodeString k <> B.char7 ':' <> encodeBuilder v | (k, v) <- kvs]
      <> B.char7 '}'
  where
    commaSeparated [] = mempty
    commaSeparated (x : xs) = x <> mconcat [B.char7 ',' <> y | y <- xs]

encodeString :: Text -> B.Builder
encodeString s = B.char7 '"' <> go s <> B.char7 '"'
  where
    go t =
      let (plain, rest) = T.span (\c -> c /= '"' && c /= '\\' && c >= ' ') t
      in TE.encodeUtf8Builder plain <> case T.uncons rest of
           Nothing -> mempty
           Just (c, r) -> escaped c <> go r
    escaped = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\r' -> "\\r"
      '\t' -> "\\t"
      '\b' -> "\\b"
      '\f' -> "\\f"
      c -> "\\u00" <> B.word8HexFixed (fromIntegral (ord c))
