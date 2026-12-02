{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeFamilyDependencies #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | GADTs, families, class and instance bodies, standalone deriving, pattern
-- synonyms, role annotations, foreign and default declarations.
module Main (main, pattern Pair, Shape (.., Square)) where

import Data.Kind (Type)
import Data.Monoid (Sum (..))
import Data.Proxy (Proxy (..))
import Foreign.C.Types (CDouble (..), CInt (..))
import GHC.TypeLits (Nat, natVal, type (+))

default (Integer, Double)

-- | A typed term.
data Term a where
  IntT :: Int -> Term Int
  BoolT :: Bool -> Term Bool   -- a comment behind a constructor
  If :: Term Bool -> Term a -> Term a -> Term a
  -- | A record constructor.
  Pair2 :: { left :: Term a, right :: Term b } -> Term (a, b)
  Lit :: !Int -> Term Int
  (:+:) :: Term Int -> Term Int -> Term Int
  Neg :: Term Int -> Term Int

infixl 6 :+:

evalT :: Term a -> a
evalT (IntT n) = n
evalT (BoolT b) = b
evalT (If c t e) = if evalT c then evalT t else evalT e
evalT (Pair2 l r) = (evalT l, evalT r)
evalT (Lit n) = n
evalT (a :+: b) = evalT a + evalT b
evalT (Neg a) = negate (evalT a)

data Peano = Z | S Peano

data Vec :: Peano -> Type -> Type where
  VNil :: Vec 'Z a
  VCons :: a -> Vec n a -> Vec ('S n) a

vtoList :: Vec n a -> [a]
vtoList VNil = []
vtoList (VCons x xs) = x : vtoList xs

data Showable where
  MkShowable :: forall a. Show a => a -> Showable
  Quiet, Loud :: String -> Showable
  Mapped :: (Int -> String) -> Int -> Showable

describe :: Showable -> String
describe (MkShowable x) = show x
describe (Quiet s) = s
describe (Loud s) = s ++ "!"
describe (Mapped f n) = f n

newtype Age where
  MkAge :: Int -> Age
  deriving (Show, Eq)

data Phantom (a :: Type) :: Type

type Tagged :: Type -> Type -> Type
newtype Tagged t a = Tagged a
  deriving (Show)

type role Tagged nominal representational

type role Both representational phantom _
data Both a b c = Both a c

-- Families

type family Elem c :: Type
type instance Elem [a] = a
type instance forall a. Elem (Maybe a) = a

type family If (c :: Bool) (t :: k) (e :: k) :: k where
  If 'True t _ = t
  If 'False _ e = e

type family Count (xs :: [Type]) :: Nat where
  Count '[] = 0
  forall x rest. Count (x ': rest) = 1 + Count rest

type family a <> b where
  '[] <> b = b
  (x ': a) <> b = x ': (a <> b)

type family Wrapped a = r | r -> a
type instance Wrapped Int = Maybe Int

type family Named a = (r :: Type) | r -> a where
  Named Int = String

data family Box a
data instance Box Bool = BoxBool Integer Int
  deriving (Show)
newtype instance Box () = BoxUnit Int
  deriving (Show, Eq)
data instance Box Int where
  BoxInt :: [Int] -> Box Int
  BoxNone :: Box Int
  deriving (Show)
data instance Box Char = BoxChar { boxChar :: Char, boxCount :: !Int }

data family Table k :: Type -> Type
newtype instance Table Int v = IntTable [(Int, v)]

-- Classes

class Container f where
  -- | The element type.
  type Item f :: Type
  type Item f = Int
  data Cursor f
  type Index f
  empty :: f
  insert :: Item f -> f -> f
  toL :: f -> [Item f]
  start :: f -> Cursor f

instance Container [a] where
  type Item [a] = a
  data Cursor [a] = ListCursor Int
    deriving (Show)
  type Index [a] = Int
  empty = []
  insert = (:)
  toL xs = xs
  start _ = ListCursor 0

newtype IntBag = IntBag [Int]

instance Container IntBag where
  newtype Cursor IntBag = BagCursor Bool
    deriving (Show)
  type Index IntBag = ()
  empty = IntBag []
  insert x (IntBag xs) = IntBag (x : xs)
  toL (IntBag xs) = xs
  start _ = BagCursor True

class Convert a b | a -> b where
  conv :: a -> b

instance Convert Bool Int where
  conv :: Bool -> Int
  conv = fromEnum

class (Monad m) => MonadTick s m | m -> s, s -> m where
  tick :: m s

class Describe a where
  describeIt :: a -> String
  default describeIt :: Show a => a -> String
  describeIt x = "<" ++ show x ++ ">"

instance Describe Int
instance Describe Bool where
  describeIt b = if b then "yes" else "no"

-- Standalone deriving

data Color = Red | Green
newtype Score = Score Int
newtype Count2 = Count2 Int
data Wrap a = Wrap a

deriving instance Show Color
deriving instance Eq a => Eq (Wrap a)
deriving stock instance Show a => Show (Wrap a)
deriving stock instance Eq Color
deriving newtype instance Num Count2
deriving newtype instance Show Count2
deriving via (Sum Int) instance Semigroup Score
deriving via Sum Int instance Monoid Score
deriving stock instance Show Score
deriving anyclass instance Describe Color
deriving instance {-# OVERLAPPABLE #-} Show (Term a)

-- Pattern synonyms

pattern Pair :: a -> b -> (a, b)
pattern Pair x y = (x, y)
{-# COMPLETE Pair #-}

pattern Head :: a -> [a]
pattern Head x <- x : _

positive :: Int -> Maybe Int
positive n = if n > 0 then Just n else Nothing

pattern Pos :: Int -> Int
pattern Pos n <- (positive -> Just n) where
  Pos n = abs n

pattern Clamp :: Int -> Int
pattern Clamp n <- n where
  Clamp 0 = 0
  Clamp n
    | n > 100 = 100
    | otherwise = n

pattern Point :: Int -> Int -> (Int, Int)
pattern Point {px, py} = (px, py)
{-# COMPLETE Point #-}

pattern Zero :: Int
pattern Zero = 0

pattern Origin :: (Int, Int)
pattern Origin <- (0, 0) where
  Origin = (0, 0)

pattern (:>) :: a -> b -> (a, b)
pattern x :> y = (x, y)
{-# COMPLETE (:>) #-}

infixr 5 :>

data Showy where
  MkShowy :: Show a => a -> Showy

pattern Shown :: () => Show a => a -> Showy
pattern Shown x = MkShowy x
{-# COMPLETE Shown #-}

pattern One, Two :: Int
pattern One = 1
pattern Two = 2

data Shape = Rect Int Int
  deriving (Show)

pattern Square :: Int -> Shape
pattern Square n <- Rect n ((== n) -> True) where
  Square n = Rect n n

classify :: Int -> String
classify Zero = "zero"
classify One = "one"
classify Two = "two"
classify (Pos n) = "positive " ++ show n
classify _ = "negative"

-- Foreign declarations

foreign import ccall unsafe "math.h sin" c_sin :: CDouble -> CDouble
foreign import ccall "math.h pow" pow' :: Double -> Double -> Double
foreign import ccall "stdlib.h abs" c_abs :: CInt -> CInt
-- (no foreign export here: the test links this program twice into one executable)

main :: IO ()
main = do
  print (evalT (If (BoolT True) (IntT 1 :+: Lit 2) (IntT 0)))
  print (evalT (Pair2 { left = Neg (IntT 7), right = BoolT False }))
  print (vtoList (VCons 'a' (VCons 'b' VNil)))
  putStrLn (unwords (map describe [MkShowable (1 :: Int), Quiet "q", Loud "l", Mapped show 5]))
  print (MkAge 3, MkAge 3 == MkAge 4, Tagged 'x' :: Tagged Bool Char)
  print (case Both 'a' () :: Both Char Int () of Both c _ -> c)
  print (head "abc" :: Elem String, 3 :: If 'True Int Bool)
  print (natVal (Proxy :: Proxy (Count ('[Int] <> '[Bool, Char]))))
  print (Just 4 :: Wrapped Int, "n" :: Named Int)
  print (BoxBool 1 2, BoxUnit 3, BoxUnit 3 == BoxUnit 3, BoxInt [1], BoxNone)
  print (boxChar (BoxChar 'c' 1), boxCount (BoxChar 'c' 1))
  print (case IntTable [(1, 'x')] of IntTable kvs -> kvs)
  print (toL (insert 'a' (empty :: String)), start "s")
  print (toL (insert 1 (empty :: IntBag)), start (IntBag []))
  print (conv True + 1)
  putStrLn (describeIt (7 :: Int) ++ describeIt True ++ describeIt Green)
  print (Wrap 'b', Wrap 1 == Wrap (1 :: Int), Red, Red == Green)
  print (Count2 1 + 2, Score 3 <> Score 4 <> mempty)
  print (Lit 1 :+: IntT 2)
  print (case (1 :: Int, 'c') of Pair a b -> Pair b a)
  print (case "abc" of { Head c -> c; _ -> '?' })
  putStrLn (unwords (map classify [0, 1, 2, 5, -5]))
  print (Pos (-3), Clamp 0, Clamp 500, Clamp 7)
  let p = Point { px = 1, py = 2 }
  print (p, px p, py p, p { px = 10 }, Origin)
  print (case (1 :: Int) :> "s" of n :> s -> (s, n))
  putStrLn (case Shown (3 :: Int) of Shown x -> show x)
  print (Square 4, case Rect 2 2 of { Square n -> n; _ -> 0 })
  print (c_sin 0, pow' 2 10, c_abs (-3))
  print (2 ^ 70)
