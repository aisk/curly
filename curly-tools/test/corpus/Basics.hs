{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE MultiWayIf #-}
-- | Functions, clauses, guards, local definitions, expressions.
module Main
  ( main
  , fact
  , Shape (..)
  , module Data.Maybe
  ) where

import Data.Char (isDigit, toUpper)
import qualified Data.List as L
import Data.List (sortBy, foldl')
import Data.Maybe
import Data.Ord (comparing)
import Prelude hiding (lookup)
import qualified Data.Map as Map hiding (foldr)

infixr 5 +++
infixl 6 |+|, `plus`

-- | Append, under another name.
(+++) :: [a] -> [a] -> [a]
xs +++ ys = foldr (:) ys xs

(|+|) :: Int -> Int -> Int
a |+| b = a + b

plus :: Int -> Int -> Int
plus = (+)

-- | Factorial with guards.
fact :: Integer -> Integer
fact n
  | n <= 1 = 1
  | otherwise = n * fact (n - 1)

fib :: Int -> Integer
fib 0 = 0
fib 1 = 1
fib n = fib (n - 1) + fib (n - 2)

data Shape = Circle Double | Rect Double Double
  deriving (Show, Eq)

area :: Shape -> Double
area (Circle r) = pi * r * r
area (Rect w h) = w * h

classify :: Int -> String
classify n = if | n < 0 -> "negative"
                | n == 0 -> "zero"
                | n < 10, even n -> "small even"
                | n < 10 -> "small odd"
                | otherwise -> "large"

lookup :: Eq k => k -> [(k, v)] -> Maybe v
lookup _ [] = Nothing
lookup k ((k', v) : rest)
  | k == k' = Just v
  | otherwise = lookup k rest

collatz :: Int -> [Int]
collatz = go
  where
    go 1 = [1]
    go n
      | even n = n : go (n `div` 2)
      | otherwise = n : go (3 * n + 1)

wordsUpper :: String -> [String]
wordsUpper s = map (map toUpper) (words s)

pairs :: [a] -> [b] -> [(a, b)]
pairs xs ys = [(x, y) | x <- xs, y <- ys]

pythag :: Int -> [(Int, Int, Int)]
pythag n = [(a, b, c) | c <- [1 .. n], b <- [1 .. c], a <- [1 .. b], a * a + b * b == c * c, let s = a + b + c, s > 0]

describe :: Maybe Int -> String
describe = \case
  Nothing -> "nothing"
  Just n | n > 100 -> "big"
         | otherwise -> "just " ++ show n

compose3 :: (c -> d) -> (b -> c) -> (a -> b) -> a -> d
compose3 f g h = f . g . h

sections :: [Int]
sections = map (+ 1) [1, 2, 3] ++ map (2 *) [4, 5] ++ map (subtract 1) [6] ++ map (`div` 2) [8, 9] ++ map (10 `div`) [3]

tupled :: [(Int, String)]
tupled = map (,"x") [1, 2] ++ map (7,) ["y"]

letExample :: Int -> Int
letExample x =
  let y = x * 2
      z = y + 1
      f a b = a * b + z
  in f y z

caseExample :: [Int] -> String
caseExample xs = case xs of
  [] -> "empty"
  [x] -> "one: " ++ show x
  [x, y] -> "two: " ++ show (x, y)
  x : _ : rest@(_ : _) | x > 0 -> "many, positive head, rest " ++ show (length rest)
  _ -> "many"

ifExample :: Int -> Int
ifExample n = if n > 0 then n else if n == 0 then 100 else negate n

ranges :: ([Int], [Int], [Char], [Int])
ranges = ([1 .. 5], [1, 3 .. 9], ['a' .. 'e'], take 3 [10 ..])

strings :: [String]
strings = ["plain", "esc \"q\" \\ \n\t", "uni \955 \1234", "gap \
           \continued", ['c', '\'', '\\', '\n'], "curly // not a comment /* nor this */"]

numbers :: (Int, Double, Integer, Int, Double)
numbers = (0x1F, 1.5e3, 123456789012345678901234567890, 0o17, 2.5)

operators :: Bool
operators = (1 + 2 * 3 == 7) && not (4 < 3 || 2 >= 5) && (2 ^ 10 == 1024) && ([1, 2] ++ [3] == 1 : 2 : [3])

apply :: (a -> b) -> a -> b
apply f x = f $ x

lambda :: [Int]
lambda = zipWith (\a b -> a * b + 1) [1, 2, 3] [4, 5, 6] ++ map (\(a, b) -> a - b) [(5, 3)] ++ foldr (\x acc -> x : acc) [] [9]

whereGuards :: Int -> Int -> String
whereGuards a b
  | s > 10 = "big " ++ label
  | d < 0 = "neg " ++ label
  | otherwise = label
  where
    s = a + b
    d = a - b
    label = show s ++ "/" ++ show d

localOp :: Int -> Int
localOp x = x <+> 3 <+> 4
  where
    infixl 6 <+>
    a <+> b = a * 10 + b

unitAndVoid :: ()
unitAndVoid = ()

typeApp :: (Int, Double)
typeApp = (read @Int "42", fromIntegral @Int @Double 3)

annotated :: Int
annotated = (fromIntegral (3 :: Integer) :: Int) + length ([] :: [Bool])

main :: IO ()
main = do
  print (fact 10, fib 15)
  print ([1, 2] +++ [3] +++ [4, 5], 1 |+| 2 |+| 3, 2 `plus` 3 `plus` 4)
  print (map area [Circle 1.0, Rect 2 3])
  mapM_ (putStrLn . classify) [-5, 0, 4, 7, 12]
  print (lookup 2 [(1, "a"), (2, "b")], lookup 'z' [('a', 1 :: Int)])
  print (collatz 6)
  print (wordsUpper "hello curly world")
  print (pairs [1 :: Int, 2] "ab")
  print (pythag 20)
  mapM_ (putStrLn . describe) [Nothing, Just 5, Just 500]
  print (compose3 (+ 1) (* 2) (subtract 3) (10 :: Int))
  print sections
  print tupled
  print (letExample 4)
  mapM_ (putStrLn . caseExample) [[], [1], [1, 2], [1, 2, 3, 4], [-1, 2, 3]]
  print (map ifExample [3, 0, -3])
  print ranges
  mapM_ putStrLn strings
  print numbers
  print operators
  print (apply (+ 1) (1 :: Int), lambda)
  putStrLn (whereGuards 7 8)
  putStrLn (whereGuards 1 5)
  print (localOp 2)
  print unitAndVoid
  print typeApp
  print annotated
  print (L.sort [3, 1, 2 :: Int], sortBy (comparing negate) [3, 1, 2 :: Int], foldl' (+) 0 [1 .. 10 :: Int])
  print (Map.toList (Map.fromList [(1 :: Int, "one"), (2, "two")]))
  print (fromMaybe 0 (listToMaybe [9 :: Int]), isDigit '7')
