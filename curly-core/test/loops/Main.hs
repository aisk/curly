-- | The conditions on which the language has @var@ and @while@.  All four
-- have to hold; if one cannot be kept, the two are to be removed.
--
-- 1. No package is needed for them, and no mutable cell is behind them.
-- 2. They do not change the type of a function: no constraint, no monad.
-- 3. Apart from one-line helper functions in the same file, the output is
--    the code of the user; optimised, the helper functions are gone.
-- 4. Optimised, a @while@, and a @for@ over a list or a range, is as fast as
--    a tail recursive function.
--
-- A loop whose list is used (@yield@) is held to the same four: its list is
-- an argument of the rounds like a variable, and the comparison is with a
-- recursive function that puts the values in front of a list and turns it
-- round at the end.
--
-- @CURLY_TEST_GHCS@ names the compilers (default @ghc@).
module Main (main) where

import Control.Monad (forM, forM_, unless)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.Directory (copyFile, createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitFailure)
import System.FilePath ((</>))
import System.Process (readCreateProcessWithExitCode, proc, CreateProcess (cwd))

import Curly.Emit

main :: IO ()
main = do
  ghcs <- maybe ["ghc"] words <$> lookupEnv "CURLY_TEST_GHCS"
  base <- getTemporaryDirectory
  failures <- fmap concat $ forM (zip [1 :: Int ..] ghcs) $ \(i, ghc) -> do
    let dir = base </> ("curly-loops-" ++ show i)
    createDirectoryIfMissing True dir
    outputs <- forM ["Loops", "Effects"] $ \m -> do
      src <- T.readFile ("test/loops" </> m ++ ".curly")
      case emitSource (defaultEmitOptions (T.pack m <> ".curly")) src of
        (_, Just r) -> T.writeFile (dir </> m ++ ".hs") (erText r) >> pure (erText r)
        (ds, Nothing) -> fail (m ++ ": " ++ show ds)
    forM_ ["Hand.hs", "Expected.hs", "Compare.hs"] $ \f -> copyFile ("test/loops" </> f) (dir </> f)
    let run cmd args = readCreateProcessWithExitCode (proc cmd args) { cwd = Just dir } ""
    (typed, _, typeErrors) <- run ghc ["-v0", "-fno-code", "Expected.hs"]
    (_, core, _) <- run ghc ["-v0", "-O1", "-fforce-recomp", "-c", "-ddump-simpl", "-dsuppress-all", "Loops.hs"]
    (built, _, buildErrors) <- run ghc ["-v0", "-O1", "Compare.hs", "-o", "compare"]
    (_, times, _) <- if built == ExitSuccess then run (dir </> "compare") [] else pure (built, "", "")
    removeDirectoryRecursive dir
    let rows = [(name, read a, read b, same) | [name, a, b, same] <- map words (lines times)] :: [(String, Double, Double, String)]
    putStrLn (ghc ++ ":")
    forM_ rows $ \(name, a, b, _) -> putStrLn ("  " ++ name ++ ": " ++ show (a / 1000) ++ " ms, by hand " ++ show (b / 1000) ++ " ms")
    pure $ map ((ghc ++ ": ") ++) $ concat
      [ [ "1: the output has " ++ T.unpack w
        | out <- outputs, w <- ["IORef", "STRef", "MVar", "unsafePerformIO", "Control.Monad"], w `T.isInfixOf` out ]
      , [ "1: unexpected import " ++ T.unpack m
        | out <- outputs, (_, after) <- T.breakOnAll "import qualified " out
        , let m = T.takeWhile (/= ' ') (T.drop 17 after), m `notElem` ["Data.Foldable", "Control.Applicative", "Data.List"] ]
      , [ "2: " ++ typeErrors | typed /= ExitSuccess ]
      , [ "3: a helper function is left in the optimised code: " ++ T.unpack h
        | h <- ["curly'for", "curly'join", "curly'while", "curly'set", "curly'var", "curly'yield", "curly'collect"], l <- T.lines (T.pack core)
          -- a definition of its own is there, because the name may be used from elsewhere in the module
        , (h <> " ") `T.isInfixOf` l || T.isSuffixOf h l, " " `T.isPrefixOf` l ]
      , [ "4: " ++ buildErrors | built /= ExitSuccess ]
      , [ "4: only " ++ show (length rows) ++ " measurements" | built == ExitSuccess, length rows /= 7 ]
      , [ "4: " ++ name ++ " gives another result" | (name, _, _, same) <- rows, same /= "True" ]
        -- generous, because the machine does other things as well
      , [ "4: " ++ name ++ " is slower than by hand" | (name, a, b, _) <- rows, a > 1.8 * b + 2000 ]
      ]
  unless (null failures) $ mapM_ putStrLn failures >> exitFailure
  putStrLn "all four conditions hold"
