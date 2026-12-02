{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums #-}
{-# LANGUAGE ImplicitParams #-}
{-# LANGUAGE LinearTypes, GADTs #-}
{-# LANGUAGE TemplateHaskell #-}
-- | Constructs of the extensions that change how a file is split into tokens.
module Main (main) where

import GHC.Exts (Double (D#), Int (I#), Int#, quotRemInt#, (*#), (+#), (+##))
import Language.Haskell.TH

-- * Unboxed values

sumProd :: Int# -> Int# -> (# Int#, Int# #)
sumProd a b = (# a +# b, a *# b #)

divMod' :: Int -> Int -> (Int, Int)
divMod' (I# x#) (I# y#) = case quotRemInt# x# y# of
  (# q#, r# #) -> (I# q#, I# r#)

pick :: Bool -> (# Int | Bool #)
pick b = if b then (# 1 | #) else (# | True #)

describe :: (# Int | Bool #) -> String
describe (# n | #) = "number " ++ show n
describe (# | t #) = "flag " ++ show t

nudge :: Double -> Double
nudge (D# d#) = D# (d# +## 0.5##)

isThree :: Int -> Bool
isThree (I# 3#) = True
isThree _ = False

-- * Implicit parameters

greet :: (?greeting :: String) => String -> String
greet who = ?greeting ++ ", " ++ who

shout :: (?greeting :: String, ?times :: Int) => String -> String
shout who = concat (replicate ?times (greet who ++ "! "))

formal :: String -> String
formal who =
  let ?greeting = "good day"
  in greet who ++ "."

-- * Linear types

swapL :: (a, b) %1 -> (b, a)
swapL (x, y) = (y, x)

compose :: (b %m -> c) -> (a %m -> b) -> a %m -> c
compose f g = \x -> f (g x)

data Box a where
  Box :: a %1 -> Box a
  Plain :: a -> Box a

unbox :: Box a %1 -> a
unbox (Box x) = x
unbox (Plain x) = x

-- * Template Haskell

data Colour = Red | Green deriving Show

$(pure [])

seven :: Integer
seven = $(litE (integerL 7))

-- a declaration splice without its dollar
pure []

$( [d|
  double :: Int -> Int
  double n = n * 2

  limit :: Int
  limit = 10
  |] )

names :: [String]
names = [nameBase 'seven, nameBase 'Red, nameBase ''Colour, nameBase '(+), nameBase 'Prelude.map]

small :: $([t| Maybe Int |])
small = Just $$([|| 40 + 2 ||])

isZero :: Int -> Bool
isZero $([p| 0 |]) = True
isZero _ = False

main :: IO ()
main = do
  case sumProd 3# 4# of
    (# s, p #) -> print (I# s, I# p)
  print (divMod' 17 5)
  putStrLn (describe (pick True))
  putStrLn (describe (pick False))
  print (nudge 1.0)
  print (I# (-3# +# 1#), isThree 3)
  let ?greeting = "hello"
  putStrLn (greet "world")
  let ?times = 2
  putStrLn (shout "you")
  putStrLn (formal "reader")
  print (swapL (1 :: Int, "one"))
  print (compose swapL swapL (2 :: Int, 'b'))
  print (unbox (Box "boxed") ++ unbox (Plain "!"))
  print (seven, double limit, small)
  print names
  print $([| map (+ 1) [1, 2, 3 :: Int] |])
  print (map isZero [0, 1])
