{-# LANGUAGE TupleSections #-}
-- | Names and layouts that need care in curly.
module Main (main) where

import Data.Function (on, (&))
import Data.List (sortBy, groupBy)
import qualified Data.List as List

-- names that are keywords or special in curly
fn :: Int -> Int
fn match = match + 1

match :: Int -> Int
match fn' = fn' * 2

val, var, mut, loop, for, while, return', new, this, self, import', export, from, as, async, await, yield, break', continue, function, const', enum, struct, trait, impl, pub, use, mod', type', interface :: Int
val = 1; var = 2; mut = 3; loop = 4; for = 5; while = 6; return' = 7; new = 8; this = 9; self = 10
import' = 11; export = 12; from = 13; as = 14; async = 15; await = 16; yield = 17; break' = 18; continue = 19
function = 20; const' = 21; enum = 22; struct = 23; trait = 24; impl = 25; pub = 26; use = 27; mod' = 28; type' = 29; interface = 30

x', x'', _unused, camelCase, snake_case :: Int
x' = 1
x'' = 2
_unused = 3
camelCase = 4
snake_case = 5

-- operators that look like curly comments or tokens
(//), (/*/), (|>), (<|), (=>>), (.:), (<.>), (%%) :: Int -> Int -> Int
a // b = a * 10 + b
a /*/ b = a * 100 + b
a |> b = a + b
a <| b = a - b
a =>> b = a * b
a .: b = a + 2 * b
a <.> b = a * b + 1
a %% b = a `mod` b

infixl 7 //, /*/
infixl 1 |>
infixr 0 <|

(!) :: [a] -> Int -> a
xs ! n = xs !! n

(?) :: Bool -> a -> Maybe a
True ? a = Just a
False ? _ = Nothing

(~>) :: Int -> Int -> (Int, Int)
(~>) = (,)

(@@) :: Int -> Int -> Int
(@@) = (+)

data Op = Int :+ Int | Int :* Int | Int `Sub` Int
  deriving Show

infixl 6 :+
infixl 7 :*

evalOp :: Op -> Int
evalOp (a :+ b) = a + b
evalOp (a :* b) = a * b
evalOp (a `Sub` b) = a - b

backticks :: Int -> Int -> Int
x `backticks` y = x * y + 1

prefixOps :: [Int]
prefixOps = [(+) 1 2, (//) 1 2, (`div` 2) 9, (2 `div`) 9, (.:) 1 2, foldr (+) 0 [1, 2, 3], (subtract 2 . (* 3)) 4]

longChain :: Int
longChain =
  1 + 2
    + 3 * 4
    - 5
    + (6 `div` 2)
    `max` 7

pipeline :: [Int]
pipeline =
  [1 .. 10]
    & filter even
    & map (* 3)
    & reverse

grouped :: [[(Int, Char)]]
grouped = groupBy ((==) `on` fst) (sortBy (compare `on` fst) [(2, 'a'), (1, 'b'), (2, 'c')])

ifInside :: Int -> String
ifInside n = "v=" ++ (if n > 0 then "pos" else "nonpos") ++ "; " ++ (case n of { 0 -> "zero"; _ -> "nz" }) ++ "; " ++ (let m = n * 2 in show m)

dollar :: Int
dollar = succ $ pred $ negate $ abs $ 5

composed :: Int -> Int
composed = (+ 1) . (* 2) . subtract 3

tuples :: ((), (Int, Int), (Int, (Bool, Char)), [(Int, Int)])
tuples = ((), (1, 2), (3, (True, 'x')), zip [1, 2] [3, 4])

recordish :: (Int, Int)
recordish = (fst p, snd p) where p = (1, 2)

oneLineWhere :: Int
oneLineWhere = a + b where { a = 1; b = 2 }

explicitBraces :: IO ()
explicitBraces = do { putStr "a"; putStr "b"; putStrLn "c" }

guardsInCase :: Int -> Int -> String
guardsInCase a b = case (a, b) of
  (0, _) -> "a zero"
  (_, 0) -> "b zero"
  (x, y)
    | x == y -> "same"
    | x > y, let d = x - y, d > 5 -> "much bigger " ++ show d
    | otherwise -> "different"

typedLocal :: Int -> Int
typedLocal n = go n 0
  where
    go :: Int -> Int -> Int
    go 0 acc = acc
    go k acc = go (k - 1) (acc + k)

    unusedHelper :: Int
    unusedHelper = 0

charLits :: String
charLits = ['a', '\'', '"', '\\', '\n', '\t', '\65', '\x41', ' ']

main :: IO ()
main = do
  print (fn 1, match 2, val + var + mut + loop + for + while + return' + new + this + self)
  print (import' + export + from + as + async + await + yield + break' + continue + function)
  print (const' + enum + struct + trait + impl + pub + use + mod' + type' + interface)
  print (x' + x'' + _unused + camelCase + snake_case)
  print (1 // 2, 1 /*/ 2, 1 |> 2, 5 <| 3, 2 =>> 3, 1 .: 2, 2 <.> 3, 7 %% 4)
  print (1 // 2 /*/ 3 |> 4, [1, 2, 3] ! 1, True ? 'x', False ? 'y', 1 ~> 2, 3 @@ 4)
  print (map evalOp [1 :+ 2, 3 :* 4, 9 `Sub` 4], 1 :+ 2)
  print (3 `backticks` 4, prefixOps)
  print (longChain, pipeline, grouped)
  putStrLn (ifInside 3)
  print (dollar, composed 10, tuples, recordish, oneLineWhere)
  explicitBraces
  mapM_ (putStrLn . uncurry guardsInCase) [(0, 1), (1, 0), (2, 2), (9, 1), (3, 1)]
  print (typedLocal 4)
  print charLits
  print (List.nub [1, 1, 2 :: Int])
