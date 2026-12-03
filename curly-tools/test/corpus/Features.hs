{-# LANGUAGE GADTs, LambdaCase, MultiWayIf, NamedFieldPuns, RecordWildCards, RecursiveDo #-}
{-# LANGUAGE PartialTypeSignatures, RankNTypes, ScopedTypeVariables, TypeApplications #-}
{-# LANGUAGE TypeFamilies, TypeOperators, ViewPatterns, TupleSections, BangPatterns #-}
{-# LANGUAGE DerivingVia, DeriveAnyClass, StandaloneDeriving, OverloadedStrings #-}
{-# LANGUAGE NumericUnderscores, BinaryLiterals, HexFloatLiterals, PackageImports, StrictData #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures -fdefer-typed-holes -Wno-typed-holes #-}
-- | Constructs of the common extensions, each in the form from-hs has a
-- notation for.
module Main (main) where

import "base" Data.List (sortOn)
import Data.Kind (Type)
import Data.Monoid (Sum (..))
import qualified Data.Ord as O
import Data.String (IsString (..))

-- * Signatures

inc :: _ -> Int
inc x = x + 1

same :: _ => a -> a -> Bool
same x y = x == y

holeOperand :: Int -> Int
holeOperand x = x + _

holeArgument :: [Int] -> [Int]
holeArgument xs = map _ xs

applyAll :: (forall a. [a] -> Int) -> [Int] -> String -> Int
applyAll f xs ys = f xs + f ys

sameType :: (a ~ b, Eq a) => a -> b -> Bool
sameType x y = x == y

conv :: a ~ b => a -> b
conv x = x

applied :: (Int, String)
applied = (read @Int "42" + maybe @_ @Int 0 (+ 1) (Just 2), show @(Maybe Int) Nothing)

data Some where
  Some :: forall a. Show a => a -> Some

showSome :: Some -> String
showSome (Some @t x) = show (x :: t)

-- | A function with documented arguments.
clamp :: Int -- ^ the lower bound
      -> Int -- ^ the upper bound
      -> Int -- ^ the value
      -> Int
clamp lo hi = max lo . min hi

-- * Expressions

sign :: Int -> String
sign n = if | n < 0 -> "neg"
            | Just k <- lookup n [(1, "one")], let l = length k, l > 0 -> k
            | otherwise -> "other"

orZero :: Maybe Int -> Int
orZero = \case { Just x -> x; Nothing -> 0 }

view :: [Int] -> Int
view (length -> 0) = 0
view (sum -> s) | s > 10 = s
view _ = -1

data P = P { px :: Int, py :: Int }
  deriving (Show)

pun :: P -> Int
pun P { px, py = q } = px + q

wild :: P -> Int
wild P { .. } = px * py

mk :: Int -> P
mk px = let py = px + 1 in P { .. }

sections :: [Int]
sections = [(+ 1) 1, (2 *) 3, (`div` 2) 9, (9 `div`) 2, subtract 1 5, (-1)]

tuples :: [(Int, Char, Bool)]
tuples = [(, 'a', True) 1, (1, , False) 'b', (1, 'c',) True]

ranges :: [[Int]]
ranges = [[1 .. 3], [1, 3 .. 7], take 2 [5 ..], take 2 [5, 7 ..], [-3 .. -1]]

cost :: Int -> Int
cost x = {-# SCC "cost" #-} x + ({-# SCC inner #-} x * 2)

literals :: ([Integer], [Double], String)
literals = ([0x1F, 0o17, 0b101, 1_000_000, -1], [1.5e-3, 0x1.8p1, 1e3], "a\n\t\\\"\x41\o101\65\&5\SOH\^A gap \
  \continues")

-- * Blocks

knot :: IO [Int]
knot = mdo
  xs <- pure (1 : map (* 2) (take 3 xs))
  pure xs

knot2 :: IO [Int]
knot2 = do
  rec ys <- pure (1 : zs)
      zs <- pure (take 2 ys)
  pure ys

knot3 :: IO Int
knot3 = do
  rec let a = b + 1
      b <- pure 1
  pure a

-- * Operators

calc :: Int -> Int -> Int
calc a b = a |+| b |*| 2
  where
    infixl 6 |+|
    infixl 7 |*|
    (|+|) :: Int -> Int -> Int
    x |+| y = x + y
    x |*| y = x * y

infixl 6 <+>
(<+>) :: Int -> Int -> Int
a <+> b = a + b
{-# DEPRECATED (<+>) "an example" #-}

plus :: Int -> Int -> Int
a `plus` b = a + b

double :: Num a => a -> a
double x = x + x
{-# SPECIALIZE double :: Int -> Int, Double -> Double #-}

-- * Types

data S = S !Int ~Int {-# UNPACK #-} !Double

strict :: Int -> Int
strict !x = let !y = x + 1 in y

class Named a where
  named :: a -> String
  named _ = "anon"

instance Named a => Named [a] where
  {-# SPECIALIZE instance Named [N] #-}
  named = concatMap named

newtype N = N Int
  deriving stock (Show)
  deriving newtype (Eq, Num)
  deriving (Semigroup) via (Sum Int)
  deriving anyclass (Named)

data V

deriving instance Show V

type a +++ b = Either a b

infixr 5 :+:
data a :+: b = a :+: b
  deriving (Show)

data (:*:) (a :: Type) b = a :*: b
  deriving (Show)

class a <: b where
  up :: a -> b

instance Int <: Integer where
  up = toInteger

type family Elem c :: Type where
  Elem [a] = a

newtype Name = Name String
  deriving (Show)

instance IsString Name where
  fromString = Name

data T = T
  { one :: Int -- ^ field one
  , two :: Bool -- ^ field two
  }

firstElem :: Elem [Int] -> Int +++ V -> Int
firstElem n = either (+ n) (const 0)

main :: IO ()
main = do
  print (inc 1, same 'a' 'b', length [holeOperand] + length [holeArgument], applyAll length [1, 2] "abc")
  print (sameType 'a' 'a', conv 'c' :: Char, applied, showSome (Some 'x'), clamp 0 10 11)
  print (map sign [-1, 1, 5], orZero (Just 2), map view [[], [20], [1]], pun (P 1 2), wild (P 3 4), mk 1)
  print (sections, tuples, ranges, cost 1, literals)
  knot >>= print
  knot2 >>= print
  knot3 >>= print
  print (calc 1 2, 1 <+> 2, 1 `plus` 2, double (2 :: Int), strict 1, case S 1 undefined 2 of S a _ b -> (a, b))
  print (N 1 + N 2, N 1 <> N 2, named [N 1], (1 :: Int) :+: 'c', 'a' :*: True, up (3 :: Int) :: Integer)
  print ("lit" :: Name, one (T 1 True), two (T 1 True), firstElem 1 (Left 2), sortOn O.Down [1 :: Int, 3, 2])
