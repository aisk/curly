{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}
{- A block comment at the top.
   It has two lines. -}
-- |
-- Module      : Main
-- Description : Comments and pragmas
--
-- The module documentation.
module Main
  ( -- * Entry
    main
    -- * Others
  , documented -- trailing in export list
  ) where

import Data.List (sort) -- for sorting

-- A plain comment before a declaration.

-- | Haddock for a function.
-- It continues here.
documented :: Int -- ^ the input
           -> Int -- ^ the output
documented x = x + 1 -- trailing comment

{-| Block Haddock. -}
blockDoc :: Int
blockDoc = 2

{- nested {- block -} comment -}
nestedComment :: Int
nestedComment = {- inline -} 3

-- | A type with documented parts.
data Color
  = Red   -- ^ like fire
  | Green -- ^ like grass
  | Blue
    -- ^ like the sky,
    -- on a good day
  deriving (Show, Eq, Enum, Bounded)

data Config = Config
  { verbose :: Bool
    -- ^ print more
  , depth :: Int -- ^ how deep
  -- | Documented before.
  , label :: String
  }
  deriving Show

-- | A class.
class Describe a where
  -- | Describe a value.
  describe :: a -> String
  -- a comment inside a class

instance Describe Color where
  -- comment in an instance
  describe Red = "red" -- first
  describe c = show c

{-# INLINE inlined #-}
inlined :: Int -> Int
inlined = (* 2)

{-# NOINLINE notInlined #-}
notInlined :: Int -> Int
notInlined x =
  -- comment before the body
  x * 3

specialized :: Num a => a -> a
specialized x = x + x
{-# SPECIALIZE specialized :: Int -> Int #-}

--------------------------------------------------------------------------------
-- A banner
--------------------------------------------------------------------------------

weird :: String
weird = "-- not a comment {- nor this -}" ++ "/* */" -- but this is: /* and */ and //

urls :: String
urls = "http://example.com" -- see http://example.com/*path*/

main :: IO ()
main = do
  -- comment in a do block
  print (documented 1) -- after a statement
  print (blockDoc, nestedComment)
  {- block in do -}
  print [minBound .. maxBound :: Color]
  print (Config { verbose = True, depth = 2, label = "l" })
  putStrLn (describe Red ++ describe Blue)
  print (inlined 2, notInlined 2, specialized (2 :: Int))
  putStrLn weird
  putStrLn urls
  print (sort [3, 1, 2 :: Int])
  -- a final comment
