-- |
-- Module      : Curly.Config
-- Description : The project file curly.toml
--
-- A project can have a file @curly.toml@.  It has one setting:
--
-- > overloaded-strings = true
--
-- which gives string literals the type @IsString a => a@ (the extension
-- @OverloadedStrings@) in every curly file of the project.  The file is
-- looked for in the directory of a source file and in the directories
-- above it; the first one found counts.  Without a file the setting is off.
--
-- The syntax is the part of TOML that this needs: lines of the form
-- @key = value@, blank lines and comments with @#@.
module Curly.Config
  ( Config (..)
  , defaultConfig
  , parseConfig
  , findConfig
  , configFor
  ) where

import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import System.Directory (doesFileExist, makeAbsolute)
import System.FilePath (takeDirectory, (</>))

newtype Config = Config
  { cfgOverloadedStrings :: Bool
  } deriving (Eq, Show)

defaultConfig :: Config
defaultConfig = Config False

-- | Read the text of a @curly.toml@; @Left@ with the line number and what is
-- wrong with it.
parseConfig :: Text -> Either (Int, Text) Config
parseConfig = go defaultConfig . zip [1 ..] . T.lines
  where
    go cfg [] = Right cfg
    go cfg ((n, l) : rest)
      | T.null line = go cfg rest
      | key == "overloaded-strings" = case value of
          "true" -> go cfg { cfgOverloadedStrings = True } rest
          "false" -> go cfg { cfgOverloadedStrings = False } rest
          _ -> Left (n, "`overloaded-strings` is `true` or `false`")
      | otherwise = Left (n, "unknown setting `" <> key <> "`; the only one is `overloaded-strings = true|false`")
      where
        line = T.strip (T.takeWhile (/= '#') l)
        (before, after) = T.breakOn "=" line
        key = T.strip before
        value = T.strip (T.drop 1 after)

-- | The @curly.toml@ that applies to a file.
findConfig :: FilePath -> IO (Maybe FilePath)
findConfig file = makeAbsolute file >>= go . takeDirectory
  where
    go dir = do
      let candidate = dir </> "curly.toml"
      exists <- doesFileExist candidate
      case () of
        _ | exists -> pure (Just candidate)
          | takeDirectory dir == dir -> pure Nothing
          | otherwise -> go (takeDirectory dir)

-- | The settings that apply to a file; @Left@ with a message that names the
-- @curly.toml@ if that cannot be read.
configFor :: FilePath -> IO (Either String Config)
configFor file = findConfig file >>= \found -> case found of
  Nothing -> pure (Right defaultConfig)
  Just path -> do
    text <- TE.decodeUtf8With TE.lenientDecode <$> BS.readFile path
    pure $ case parseConfig text of
      Right cfg -> Right cfg
      Left (n, msg) -> Left (path ++ ":" ++ show n ++ ":1: error: [config]\n    " ++ T.unpack msg)
