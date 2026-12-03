{-# LANGUAGE CPP #-}
-- | Preprocessor directives in the places from-hs converts around, and in
-- some it keeps as Haskell.
module Main (main) where

import Data.List (sort)
#if __GLASGOW_HASKELL__ >= 800
import Data.Maybe (fromMaybe)
#else
import Data.Maybe (maybe)
#endif

#define LIMIT 10
#define TWICE(x) ((x) + (x))

-- | One branch a compiler version.
version :: String
#if __GLASGOW_HASKELL__ >= 800
version = "new"
#else
version = "old"
#endif

class Shape a where
  area :: a -> Int
#if MIN_VERSION_base(4,0,0)
  name :: a -> String
  name _ = "shape"
#endif

data Square = Square Int

instance Shape Square where
  area (Square n) = n * n
#if MIN_VERSION_base(4,0,0)
  name _ = "square"
#else
  name _ = "?"
#endif

classify :: Int -> String
classify n = case n of
#ifdef NEVER_DEFINED
  0 -> "nothing"
#endif
  1 -> "one"
  _ | n > LIMIT -> "many"
    | otherwise -> "some"

steps :: IO ()
steps = do
  putStrLn "first"
#if __GLASGOW_HASKELL__ >= 800
  putStrLn "second"
#else
  putStrLn "second, old"
#endif
  putStrLn "third"

local :: Int -> Int
local x = y + z
  where
    y = x
#ifdef NEVER_DEFINED
    z = 100
#else
    z = 1
#endif

-- A directive inside an expression: the declaration stays Haskell.
inside :: Int
inside = 1 +
#if __GLASGOW_HASKELL__ >= 800
  2
#else
  3
#endif

-- Two branches that are not one declaration together.
branches :: Int -> Int
branches x =
#ifdef NEVER_DEFINED
  x
#else
  let y = x * 2
  in y
#endif

-- A macro with a parameter.
twice :: Int
twice = TWICE(4)

main :: IO ()
main = do
  putStrLn version
  print (area (Square 3), name (Square 3))
  mapM_ (putStrLn . classify) [0, 1, 5, 11]
  steps
  print (sort [local 1, inside, branches 3, twice, LIMIT, fromMaybe 0 (Just 7)])
