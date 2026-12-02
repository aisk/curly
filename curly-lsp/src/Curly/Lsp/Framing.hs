-- |
-- Module      : Curly.Lsp.Framing
-- Description : The base protocol of LSP: messages framed by @Content-Length@
--
-- > Content-Length: 52\r\n
-- > \r\n
-- > {"jsonrpc":"2.0","method":"initialized","params":{}}
--
-- The decoder is incremental and takes the input in pieces of any size.
module Curly.Lsp.Framing
  ( Decoder
  , newDecoder
  , feed
  , pendingBytes
  , frame
  , maxHeaderSize
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit, isSpace, toLower)

-- | The input that does not make a complete message yet: the pieces in
-- reverse order, their total length, and the length below which there is no
-- point in looking at them again.
data Decoder = Decoder [BS.ByteString] !Int !Int

newDecoder :: Decoder
newDecoder = Decoder [] 0 0

-- | Bytes received that belong to a message not yet complete.
pendingBytes :: Decoder -> Int
pendingBytes (Decoder _ n _) = n

-- | A header section longer than this is an error: the peer is not speaking
-- the protocol.
maxHeaderSize :: Int
maxHeaderSize = 16 * 1024

-- | Add input; returns the bodies of the messages it completes.  After an
-- error (@Left@) the stream cannot be resynchronised; the messages completed
-- before the error are still returned.
feed :: BS.ByteString -> Decoder -> ([BS.ByteString], Either String Decoder)
feed chunk (Decoder pieces len need)
  | len' < need = ([], Right (Decoder pieces' len' need))
  | otherwise = go (BS.concat (reverse pieces'))
  where
    pieces' = chunk : pieces
    len' = len + BS.length chunk
    go buf
      | BS.null buf = ([], Right newDecoder)
      | otherwise = case BS.breakSubstring "\r\n\r\n" buf of
          (headers, rest)
            | BS.null rest ->
                if BS.length buf > maxHeaderSize
                  then ([], Left "no end of the header section (expected Content-Length: N, then an empty line)")
                  else ([], Right (Decoder [buf] (BS.length buf) (BS.length buf + 1)))
            | otherwise -> case contentLength headers of
                Left e -> ([], Left e)
                Right n ->
                  let body = BS.drop 4 rest
                  in if BS.length body >= n
                       then let (more, end) = go (BS.drop n body) in (BS.take n body : more, end)
                       else ([], Right (Decoder [buf] (BS.length buf) (BS.length headers + 4 + n)))

-- The value of the Content-Length field of a header section.
contentLength :: BS.ByteString -> Either String Int
contentLength headers =
  case [v | l <- headerLines, let (k, v) = BC.break (== ':') l, map toLower (BC.unpack (strip k)) == "content-length"] of
    (v : _) | Just n <- number (strip (BS.drop 1 v)) -> Right n
            | otherwise -> Left "malformed Content-Length"
    [] -> Left "header section without Content-Length"
  where
    headerLines = filter (not . BS.null) (map (BC.filter (/= '\r')) (BC.split '\n' headers))
    strip = BC.dropWhile isSpace . BC.dropWhileEnd isSpace
    number v
      | not (BS.null v), BC.all isDigit v, BS.length v <= 10 = Just (BC.foldl' (\a c -> a * 10 + (fromEnum c - 48)) 0 v)
      | otherwise = Nothing

-- | A message with its header.
frame :: BS.ByteString -> B.Builder
frame body = "Content-Length: " <> B.intDec (BS.length body) <> "\r\n\r\n" <> B.byteString body
