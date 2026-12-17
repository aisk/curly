{-# LANGUAGE OverloadedStrings #-}
-- A Setup.hs that teaches cabal the suffix `.curly`: a module of the package
-- that exists as `Foo.curly` in one of the hs-source-dirs is translated to
-- `Foo.hs` in the build directory before the component is compiled.
--
-- `curly` is looked up on the PATH when the package is built.  The file
-- needs nothing but the Cabal library and can be copied as it is.
module Main (main) where

import Distribution.Simple
import Distribution.Simple.LocalBuildInfo (withPrograms)
import Distribution.Simple.PreProcess
import Distribution.Simple.Program

-- | Options for every run of curly, for example @["--lint=error"]@ or
-- @["--positions=header"]@ (what `-optF` passes to the preprocessor).
curlyOptions :: [String]
curlyOptions = []

main :: IO ()
main = defaultMainWithHooks simpleUserHooks
  -- The key is a String up to Cabal 3.10 and a Suffix after that; the
  -- string literal is both.
  { hookedPreProcessors = ("curly", ppCurly) : hookedPreProcessors simpleUserHooks
  , hookedPrograms = curlyProgram : hookedPrograms simpleUserHooks
  }
  where
    ppCurly _ lbi _ = PreProcessor
      { platformIndependent = True
      , ppOrdering = unsorted
      , runPreProcessor = mkSimplePreProcessor $ \source output verbosity -> do
          (curly, _) <- requireProgram verbosity curlyProgram (withPrograms lbi)
          -- The call GHC makes for a `-pgmF` preprocessor: the name for the
          -- LINE pragmas (relative to the package, where GHC runs), the
          -- input, the output.
          runProgram verbosity curly ([source, source, output] ++ curlyOptions)
      }

curlyProgram :: Program
curlyProgram = simpleProgram "curly"
