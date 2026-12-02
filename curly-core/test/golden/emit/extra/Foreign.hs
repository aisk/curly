{-# LINE 1 "Foreign.curly" #-}
{-# LANGUAGE ExplicitForAll, GADTSyntax, KindSignatures, LexicalNegation, TypeApplications, TypeOperators #-}{-# COLUMN 1 #-}{-# OPTIONS_GHC -Wno-type-defaults #-}
{-# LANGUAGE CApiFFI, DataKinds, PolyKinds, QuantifiedConstraints, RankNTypes, StandaloneKindSignatures, TypeFamilies #-}
{-| Foreign declarations, a default declaration, and type-level syntax. -}
module Main (main) where {

import Data.Kind (Type);
import Data.Proxy (Proxy(..));
import Foreign.C.Types (CDouble(..), CInt(..));
import Foreign.Ptr (FunPtr, freeHaskellFunPtr);
import GHC.TypeLits (KnownNat, natVal, symbolVal);

default (Int, Double);

foreign import ccall unsafe "math.h sin" c_sin ::CDouble -> CDouble;

foreign import capi "stdlib.h abs" c_abs ::CInt -> CInt;

foreign import ccall "math.h pow" pow'   ::Double -> Double -> Double;

foreign import ccall "wrapper" mkCallback ::(CInt -> IO CInt ) -> IO(FunPtr(CInt -> IO CInt));

foreign import ccall "dynamic" callCallback ::FunPtr(CInt -> IO CInt)  -> CInt -> IO CInt;

foreign export ccall hsAdd ::CInt -> CInt -> CInt;

hsAdd ::CInt -> CInt -> CInt;
   hsAdd a  b  = a + b;

-- | Promoted lists and tuples, type-level literals.
data HList(ts::[Type]) where {
  HNil ::HList '[];
  HCons ::t -> HList ts  -> HList(t ':  ts)
};

hlen ::HList ts  -> Int;
   hlen HNil  = 0;
   hlen(HCons _  r)  = 1 + hlen r;

type family Fst(p::(a, b)) ::a where {
  Fst '(x, _)  = x
};

   nat :: forall{-# COLUMN 8 #-}n.                             KnownNat n =>{-# COLUMN 14 #-}Proxy n -> Integer;{-# COLUMN 4 #-}nat    p                                       = natVal p;

-- | A visible kind application and a quantified constraint.
newtype Ap(f::k -> Type)(a::k) = Ap(f a);

showAp ::(forall x. Show x  => Show(f x) ) => Ap f  Int  -> String;
   showAp(Ap x)  = show x;

type Tag ::forall k. k -> Type;
data Tag a  = Tag deriving (Show);

kinded ::Tag{-# COLUMN 13 #-}@Type Int  -> Tag{-# COLUMN 30 #-}@(Type -> Type) Maybe;
   kinded _  = Tag;

-- | Visible dependent quantification in a kind.
type VTag ::forall k -> k -> Type;
data VTag k  a  = VTag deriving (Show);

visible ::VTag Type  Int  -> VTag(Type -> Type) Maybe;
   visible _  = VTag;

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print(c_sin 0);
  print(c_abs(-3));
  print(pow' 2  10);
      cb <- mkCallback(\n  -> pure(n * 2));
  callCallback cb  21  >>= print;
  freeHaskellFunPtr cb;
  print(hsAdd 1  2);
  print(2 ^ 10);
  print(hlen(HCons 'a' (HCons True  HNil)));
  print(nat (Proxy ::Proxy(Fst '(42, "s")) ));
  putStrLn(symbolVal (Proxy ::Proxy "sym" ));
  putStrLn(showAp(Ap(Just 1)));
  print(kinded Tag);
  print(visible VTag)
}
}
