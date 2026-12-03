{-# LANGUAGE ScopedTypeVariables #-}
-- |
-- Module      : Curly.FromHs.Corpus
-- Description : Run from-hs and the round trip over many files and count
module Curly.FromHs.Corpus
  ( Outcome (..)
  , FileReport (..)
  , runFile
  , outcomeCategory
  , isPass
  , Summary (..)
  , summarize
  , renderSummary
  , haskellFiles
  ) where

import Control.Exception (SomeException, evaluate, try)
import qualified Data.ByteString as BS
import Data.Char (isSpace)
import Data.List (isSuffixOf, sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))

import Curly.FromHs

data Outcome
  = NotConverted Skip           -- ^ from-hs left the module alone
  | CurlyRejects [(Text, Text)] -- ^ converted, but curly-core does not accept the result
  | GhcRejects String           -- ^ converted and emitted, but GHC does not parse the emitted Haskell
  | Differs String              -- ^ the round trip changed the syntax tree
  | Crashed String              -- ^ an exception in from-hs or the comparer
  | Unverified String
    -- ^ a module with CPP: converted and accepted by curly, but the
    --   preprocessor does not give an original to compare with
  | Pass
  deriving (Eq, Show)

data FileReport = FileReport
  { frPath    :: FilePath
  , frOutcome :: Outcome
  , frDecls   :: Int            -- ^ top-level declarations (0 if not converted)
  , frRaw     :: [(Int, Text)]  -- ^ declarations kept as raw blocks
  , frCurly   :: Maybe Text
  , frComments :: (Int, Int)   -- ^ comments of the source, and how many of them are found in the result
  } deriving (Eq, Show)

isPass :: Outcome -> Bool
isPass o = o == Pass

-- | A short name for the failure tables.
outcomeCategory :: Outcome -> Text
outcomeCategory o = case o of
  NotConverted s -> "not converted: " <> generic (skipCategory s)
  CurlyRejects ds -> "curly rejects: " <> maybe "?" fst (safeHead ds)
  GhcRejects _ -> "ghc rejects the emitted Haskell"
  Differs _ -> "round trip differs"
  Crashed _ -> "crash"
  Unverified _ -> "cpp: converted, not compared (the preprocessor fails on the original)"
  Pass -> "pass"
  where
    safeHead xs = case xs of { (x : _) -> Just x; [] -> Nothing }
    generic c = if "other:" `T.isPrefixOf` c then T.drop 6 c else c

runFile :: (FilePath -> IO Options) -> FilePath -> IO FileReport
runFile optionsFor path = do
  opts0 <- optionsFor path
  src <- TE.decodeUtf8With TE.lenientDecode <$> BS.readFile path
  includes <- resolveIncludes (optIncludeDirs opts0) path src
  let opts = opts0 { optIncludes = includes }
  r <- try $ case fromHs opts path src of
    Left skip -> pure (FileReport path (NotConverted skip) 0 [] Nothing (0, 0))
    Right res -> do
      let cv = rsConverted res
      _ <- evaluate (T.length (cvText cv))
      rt <- roundTripIO opts path res
      outcome <- evaluate $ case rt of
        RoundTripOk -> Pass
        CurlyRejected ds -> CurlyRejects ds
        GeneratedRejected msg -> GhcRejects msg
        AstDiffers d -> Differs d
        NotPreprocessed msg -> Unverified msg
      _ <- evaluate (length (show outcome))
      pure (FileReport path outcome (cvDecls cv) (cvRaw cv) (Just (cvText cv)) (commentsKept (pdComments (rsParsed res)) (cvText cv)))
  case r of
    Right fr -> pure fr
    Left (e :: SomeException) -> pure (FileReport path (Crashed (takeWhile (/= '\n') (show e))) 0 [] Nothing (0, 0))

-- | How many comments of the source have their text in the result.  This
-- says that a comment was not lost; it does not say where it ended up.
commentsKept :: [Comment] -> Text -> (Int, Int)
commentsKept cs out = (length bodies, length (filter (`T.isInfixOf` flat) bodies))
  where
    squash = T.filter (not . isSpace)
    flat = squash out
    bodies = filter (not . T.null) (map (squash . strip) cs)
    strip c = case cmKind c of
      LineComment -> dropMark (T.dropWhile (== '-') (cmText c))
      BlockComment -> T.replace "*/" "* /" (T.replace "/*" "/ *" (dropMark (T.dropEnd 2 (T.drop 2 (cmText c)))))
    dropMark t = case T.uncons (T.stripStart t) of
      Just (ch, rest) | ch == '|' || ch == '^' -> rest
      _ -> t

data Summary = Summary
  { smFiles      :: Int
  , smConverted  :: Int   -- ^ from-hs produced curly
  , smAccepted   :: Int   -- ^ … that curly-core's parser and emitter accept
  , smEquivalent :: Int   -- ^ … and whose round trip has the same syntax tree
  , smDecls      :: Int   -- ^ top-level declarations in converted files
  , smRawDecls   :: Int
  , smComments   :: (Int, Int)
  , smFailures   :: [(Text, Int)]
  , smRawReasons :: [(Text, Int)]
  } deriving (Eq, Show)

summarize :: [FileReport] -> Summary
summarize frs = Summary
  { smFiles = length frs
  , smConverted = count converted
  , smAccepted = count accepted
  , smEquivalent = count (isPass . frOutcome)
  , smDecls = sum (map frDecls frs)
  , smRawDecls = sum (map (length . frRaw) frs)
  , smComments = (sum (map (fst . frComments) frs), sum (map (snd . frComments) frs))
  , smFailures = tally [outcomeCategory (frOutcome f) | f <- frs, not (isPass (frOutcome f))]
  , smRawReasons = tally [why | f <- frs, (_, why) <- frRaw f]
  }
  where
    count p = length (filter p frs)
    converted f = case frOutcome f of
      NotConverted _ -> False
      Crashed _ -> False
      _ -> True
    accepted f = case frOutcome f of
      Pass -> True
      Differs _ -> True
      GhcRejects _ -> True
      Unverified _ -> True
      _ -> False
    tally xs = sortOn (Down . snd) (M.toList (M.fromListWith (+) [(x, 1 :: Int) | x <- xs]))

renderSummary :: String -> Summary -> String
renderSummary name s = unlines $
  [ name ++ ": " ++ show (smFiles s) ++ " files, " ++ show (smConverted s) ++ " converted by from-hs, "
      ++ show (smAccepted s) ++ " accepted by curly, " ++ show (smEquivalent s) ++ " round trip equivalent; "
      ++ show (smRawDecls s) ++ " of " ++ show (smDecls s) ++ " declarations raw; "
      ++ show (snd (smComments s)) ++ " of " ++ show (fst (smComments s)) ++ " comments kept" ]
  ++ ["    " ++ pad (show n) ++ " " ++ T.unpack c | (c, n) <- smFailures s]
  ++ ["    raw: " ++ pad (show n) ++ " " ++ T.unpack c | (c, n) <- smRawReasons s]
  where pad x = replicate (5 - length x) ' ' ++ x

-- | The @.hs@ files under a path, sorted.
haskellFiles :: FilePath -> IO [FilePath]
haskellFiles path = do
  isDir <- doesDirectoryExist path
  isFile <- doesFileExist path
  if isFile then pure [path | ".hs" `isSuffixOf` path]
    else if not isDir then pure []
    else do
      names <- sort <$> listDirectory path
      concat <$> mapM (\n -> if n `elem` ["dist-newstyle", ".git"] then pure [] else haskellFiles (path </> n)) names
