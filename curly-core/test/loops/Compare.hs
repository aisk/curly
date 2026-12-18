-- | Compares the loops of @Loops.curly@ with the recursive functions of
-- @Hand.hs@.  Prints a line @name curly hand same@ for each, the times in
-- microseconds.
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (replicateM)
import Data.List (sort)
import System.CPUTime (getCPUTime)

import qualified Hand as H
import qualified Loops as L

time :: (Int -> IO Int) -> Int -> IO (Integer, Int)
time f n = do
  a <- getCPUTime
  r <- f n >>= evaluate
  b <- getCPUTime
  pure ((b - a) `div` 1000000, r)
{-# NOINLINE time #-}

compareBoth :: String -> (Int -> IO Int) -> (Int -> IO Int) -> Int -> IO ()
compareBoth name f g n = do
  rs <- replicateM 5 ((,) <$> time f n <*> time g n)
  let best side = minimum (sort (map (fst . side) rs))
  putStrLn (unwords [name, show (best fst), show (best snd), show (all (\(a, b) -> snd a == snd b) rs)])

main :: IO ()
main = do
  let xs = [1 .. 3000000] :: [Int]
  _ <- evaluate (length xs)
  compareBoth "whileSum" (pure . L.whileSum) (pure . H.whileSum) 100000000
  compareBoth "forRange" (pure . L.forRange) (pure . H.forRange) 100000000
  compareBoth "whileIO" L.whileIO H.whileIO 100000000
  compareBoth "nested" (pure . L.nested) (pure . H.nested) 10000
  compareBoth "forList" (\k -> pure (L.forList xs k)) (\k -> pure (H.forList xs k)) 3
  compareBoth "firstOver" (pure . L.firstOver xs) (pure . H.firstOver xs) 2999999
  compareBoth "collected" (pure . L.collected) (pure . H.collected) 2000000
