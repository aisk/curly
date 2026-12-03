-- The entry point is ordinary Haskell: cabal wants the file that `main-is`
-- names to exist in the source tree.  Everything else is curly.
module Main (main) where

import qualified Shapes.Report

main :: IO ()
main = Shapes.Report.run
