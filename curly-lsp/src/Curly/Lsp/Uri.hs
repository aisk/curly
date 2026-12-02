-- |
-- Module      : Curly.Lsp.Uri
-- Description : @file:@ URIs and file paths
--
-- The editor names documents by URI and the build names files by path.
-- Different clients spell the URI of one file differently (which characters
-- they escape, the case of the hex digits), so URIs are never compared:
-- both sides are turned into paths.
module Curly.Lsp.Uri
  ( uriToPath
  , pathToUri
  ) where

import qualified Data.ByteString as BS
import Data.Char (chr, digitToInt, intToDigit, isAlpha, isAlphaNum, isAscii, isHexDigit, toUpper)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.FilePath (pathSeparator)

-- | The path of a @file:@ URI; 'Nothing' for any other scheme and for
-- escapes that are not UTF-8.
uriToPath :: Text -> Maybe FilePath
uriToPath uri = do
  rest <- T.stripPrefix "file://" uri
  -- file://host/path: the host is dropped
  let afterHost = T.dropWhile (/= '/') (T.takeWhile (\c -> c /= '?' && c /= '#') rest)
  decoded <- either (const Nothing) (Just . T.unpack) (TE.decodeUtf8' (BS.pack (unescape (T.unpack afterHost))))
  pure (native decoded)
  where
    unescape ('%' : a : b : cs) | isHexDigit a, isHexDigit b = fromIntegral (digitToInt a * 16 + digitToInt b) : unescape cs
    unescape (c : cs) = BS.unpack (TE.encodeUtf8 (T.singleton c)) ++ unescape cs
    unescape [] = []
    -- /C:/dir on Windows
    native p = case p of
      ('/' : d : ':' : more) | pathSeparator == '\\', isAlpha d -> d : ':' : map backslash more
      _ -> p
    backslash c = if c == '/' then '\\' else c

-- | The URI of an absolute path.
pathToUri :: FilePath -> Text
pathToUri p = "file://" <> T.pack (concatMap escape (BS.unpack (TE.encodeUtf8 (T.pack slashed))))
  where
    slashed
      | pathSeparator == '\\' = '/' : map (\c -> if c == '\\' then '/' else c) p
      | otherwise = p
    escape b
      | isAscii c && (isAlphaNum c || c `elem` ("-._~/" :: String)) = [c]
      | c == ':' && pathSeparator == '\\' = [c]
      | otherwise = ['%', hex (fromIntegral b `div` 16), hex (fromIntegral b `mod` 16)]
      where c = chr (fromIntegral b)
    hex = toUpper . intToDigit

