-- |
-- Module      : Curly.Ghc.Locate
-- Description : Which file a diagnostic in build output is about
--
-- The path in a diagnostic is the one in the @LINE@ pragma of the generated
-- file, and GHC prints it as it stands.  By default it is relative to the
-- package root, because that is where cabal runs GHC; so in a project with
-- several packages, built from the project root, @src\/Foo.curly@ can be a
-- file of any of them.  (stack prints absolute paths, as does a build whose
-- generated files were written with @--line-path=absolute@.)
--
-- A relative path is tried in this order:
--
-- 1. in the directory of the package that the build tool named last before
--    the diagnostic (@Building library for pkg-0.1...@);
-- 2. in the directory the build ran in;
-- 3. in the directories of the other packages below it, in alphabetical
--    order of their paths.
--
-- The first one in which the file exists wins.  With several packages built
-- in parallel the output of the build tool interleaves and the package of
-- step 1 can be the wrong one; that matters only when two packages have a
-- file of the same relative path.
module Curly.Ghc.Locate
  ( Package
  , findPackages
  , candidates
  , locate
  , collapse
  ) where

import Control.Exception (IOException, try)
import Control.Monad (filterM)
import Data.List (sort)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath

import Curly.Ghc.Output

-- | The name of a package and its directory.
type Package = (Text, FilePath)

-- | The packages below a directory: every directory, at most three levels
-- down, that holds a @.cabal@ file, with the name of that file.  Build
-- directories and directories whose name starts with a dot are skipped.
findPackages :: FilePath -> IO [Package]
findPackages root = go (3 :: Int) root
  where
    go depth dir = do
      entries <- either (\e -> const [] (e :: IOException)) sort <$> try (listDirectory dir)
      let here = [(T.pack (dropExtension e), dir) | e <- entries, takeExtension e == ".cabal", not (null (dropExtension e))]
      below <- if depth == 0 then pure [] else do
        dirs <- filterM (doesDirectoryExist . (dir </>)) (filter enter entries)
        concat <$> mapM (go (depth - 1) . (dir </>)) dirs
      pure (here ++ below)
    enter e = take 1 e /= "." && e `notElem` ["dist-newstyle", "dist", "node_modules"]

-- | The files a diagnostic can be about, best first, for a build that ran
-- in the given directory (an absolute path).
candidates :: FilePath -> [Package] -> GhcDiagnostic -> [FilePath]
candidates base packages d
  | isAbsolute file = [collapse file]
  | otherwise = dedup (map (\dir -> collapse (dir </> file)) (named ++ [base] ++ map snd packages))
  where
    file = ghcFile d
    named = [dir | Just name <- [ghcPackage d], (n, dir) <- packages, n == name]
    dedup = foldr (\x acc -> x : filter (/= x) acc) []

-- | The first candidate that exists.
locate :: (FilePath -> Bool) -> FilePath -> [Package] -> GhcDiagnostic -> Maybe FilePath
locate exists base packages = listToMaybe . filter exists . candidates base packages

-- | 'normalise', and @dir\/..@ removed.
collapse :: FilePath -> FilePath
collapse p = joinPath (go [] (splitDirectories (normalise p)))
  where
    go acc [] = reverse acc
    go acc ("." : rest) = go acc rest
    go (a : acc) (".." : rest) | a /= "..", not (isDrive a), not (isAbsolute a) = go acc rest
    go acc (x : rest) = go (x : acc) rest
