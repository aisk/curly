{-# LANGUAGE GADTs #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE StandaloneKindSignatures #-}
{-# LANGUAGE ForeignFunctionInterface #-}
-- | Declarations outside the supported subset; from-hs keeps them as raw blocks.
module Main (main) where

import Data.Kind (Type)
import Foreign.C.Types (CDouble (..))

data Term a where
  IntT :: Int -> Term Int
  BoolT :: Bool -> Term Bool
  If :: Term Bool -> Term a -> Term a -> Term a
  Plus :: Term Int -> Term Int -> Term Int

evalT :: Term a -> a
evalT (IntT n) = n
evalT (BoolT b) = b
evalT (If c t e) = if evalT c then evalT t else evalT e
evalT (Plus a b) = evalT a + evalT b

type family Elem c where
  Elem [a] = a
  Elem (Maybe a) = a

class Collection c where
  type Item c :: Type
  cinsert :: Item c -> c -> c

instance Collection [a] where
  type Item [a] = a
  cinsert = (:)

pattern Pair :: a -> b -> (a, b)
pattern Pair x y = (x, y)

pattern Zero :: Int
pattern Zero = 0

data Wrapped = Wrapped Int

deriving instance Show Wrapped
deriving instance Eq Wrapped

class Monoid' a where
  mempty' :: a
  default mempty' :: Monoid a => a
  mempty' = mempty

instance Monoid' [b]

class Convert a b | a -> b where
  conv :: a -> b

instance Convert Bool Int where
  conv = fromEnum

type T :: Type -> Type
newtype T a = T a

foreign import ccall unsafe "math.h sin" c_sin :: CDouble -> CDouble

default (Integer, Double)

first :: Elem [Int] -> Int
first = (+ 1)

isZero :: Int -> Bool
isZero Zero = True
isZero _ = False

main :: IO ()
main = do
  print (evalT (If (BoolT True) (Plus (IntT 1) (IntT 2)) (IntT 0)))
  print (cinsert (1 :: Int) [2, 3])
  print (case Pair 'a' True of Pair x y -> (y, x))
  print (Wrapped 3 == Wrapped 3, Wrapped 4)
  print (mempty' :: String)
  print (conv True + 1)
  print (first 1, isZero 0, isZero 5)
  print (c_sin 0)
  print (2 ^ 70)
