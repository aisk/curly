-- |
-- The example inputs shared by several test modules:
--
-- * @test/data/examples/*.curly@: one file per example, each a sequence of
--   declarations (or, for @line-breaks@, a list of fragments that is only
--   lexed).  "ExampleTests" says what every one of them is expected to
--   produce.
-- * @test/data/cells.txt@: short fragments, one per line, grouped by topic.
module Examples
  ( Cell (..)
  , loadExamples
  , loadCells
  , parseCells
  ) where

import qualified Data.ByteString as BS
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (listDirectory)
import System.FilePath (dropExtension, takeExtension, (</>))

data Cell = Cell
  { cellTopic :: Text   -- ^ the group the cell is in, e.g. @"patterns"@
  , cellCode  :: Text
  } deriving (Eq, Show)

-- | The examples by name (the file name without its extension), sorted.
loadExamples :: FilePath -> IO [(String, Text)]
loadExamples dir = do
  names <- sort . filter ((== ".curly") . takeExtension) <$> listDirectory dir
  mapM (\n -> (,) (dropExtension n) . TE.decodeUtf8 <$> BS.readFile (dir </> n)) names

loadCells :: FilePath -> IO [Cell]
loadCells file = parseCells . TE.decodeUtf8 <$> BS.readFile file

-- | A line starting with @\@\@ @ opens a topic, a line starting with @# @
-- is a comment, every other non-empty line is one cell.
parseCells :: Text -> [Cell]
parseCells = go "" . T.lines
  where
    go _ [] = []
    go topic (l : rest)
      | Just t <- T.stripPrefix "@@ " l = go (T.strip t) rest
      | T.null (T.strip l) || "# " `T.isPrefixOf` l = go topic rest
      | otherwise = Cell topic l : go topic rest
