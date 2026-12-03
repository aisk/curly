{-# LINE 1 "Records.curly" #-}
{-# LANGUAGE BangPatterns, DerivingStrategies, DerivingVia, EmptyDataDecls, GADTSyntax, KindSignatures, LexicalNegation, OverloadedRecordDot, StandaloneDeriving #-}{-# LANGUAGE DuplicateRecordFields, NoFieldSelectors, OverloadedRecordDot, StrictData #-}
{-# LANGUAGE DeriveAnyClass, DeriveGeneric, DerivingVia, DeriveTraversable, StandaloneDeriving #-}


module Main (main) where {

import qualified Data.Kind as K;
import Data.Monoid (Sum(..));
import GHC.Generics (Generic);

data A = A { name::String, inner::B } deriving (Show);
data B = B { name::String, n::Int } deriving (Show); f :: A -> String;

   f a             = a.name ++ a.inner.name ++ show a.inner.n; g :: [A] -> [String];
   g as                 = map (.name)  as  ++ map (.inner.name)  as; u :: A -> A;
   u a        =      a{ inner = B { name = "x", n = 0 } }; u2 :: A -> A;
   u2 a        =      a{ inner =      a.inner{ n = a.inner.n + 1 } }; h :: A -> Int;
   h a          = (a.inner).n + ((a
 ).inner
 ).n; k :: A -> Int;
   k a          = length a.name  + negate a.inner.n  + -a.inner.n; name :: Int -> Int;
   name x            = x;



data S = S !Int  ~Int  {-# UNPACK #-} !Double  {-# NOUNPACK #-} !Int;
data R = R { a:: !Int,b:: ~[Int],c::{-# UNPACK #-} !Int };
data I = !Int :+ ~Int;
data G where { G :: !Int-> ~Int -> {-# UNPACK #-} !Int -> G }; s1 :: Int -> Int -> Int;

   s1 !x       ~_            = x; s2 :: (Int, Int) -> (Int, Int) -> Int;
   s2 ~(p, q)              !(r, _)                   = p + q + r; s3 :: [Int] -> Int;
   s3 xs             =(
  let{!len = length xs;
      ~(p, q) = (len, (undefined ::Int));
      !(r, _) = (p, q) } in
  len + r
); s4 :: Maybe Int -> Int;
   s4 m                   = case  (m) of { Just !v -> v; ~_ -> 0 }; s5 :: Int;
   s5        = (\ !x -> x + 1) 1  + (\ ~_ !z  -> z) (undefined ::Int)  2; s6 :: Int -> Int;
   s6 x            = x `seq` y where {     !y = x + 1 };



class Named t where { named :: t -> String; named _ = "anon" };

data D1 = D1 | D2 deriving Show;
data C t  = C t  deriving (Show, Eq, Ord, Functor, Foldable, Traversable);
data D = D Int
  deriving stock (Show, Eq)
  deriving anyclass (Named)
  deriving stock Generic;
newtype N = N Int
  deriving newtype (Show, Num)
  deriving (Semigroup, Monoid) via(Sum Int)
  deriving stock Eq
  deriving anyclass Named;
newtype M = M Int  deriving (Semigroup) via (Sum Int ) deriving newtype Show;
data E = E deriving ();
data Gd t  where { Gd ::t -> Gd t  } deriving (Show);
data Rd = Rd { rf :: Int } deriving stock (Show) deriving anyclass (Named);
data V;
data V2 deriving (Show);
data V3 ::K.Type;
deriving instance Show V;
deriving          stock instance Eq D1;
deriving          anyclass instance Named D1;
deriving          newtype instance Eq M;
deriving          via(Sum Int) instance Monoid M; empties :: Maybe V -> Maybe V2 -> Maybe V3 -> E -> String;

   empties v            w             x             e             =
  show v  ++ show w  ++ case  (x) of { Nothing -> case (e) of { E -> "" }; Just _ -> "?" }; main :: IO ();

   main       = do{
  let{x = A { name = "a", inner = B { name = "b", n = 1 } } };
  putStrLn(f x);
  print(g [x]);
  print (u x , u2 x );
  print(h x  + k x  + name 1);
  let{S p1  _  p3  p4  = S 1  undefined  2.0  3;
      r = R { a = 1, b = undefined, c = 2 };
      i :+ _ = 1 :+ undefined;
      G g1  _  g3  = G 1  undefined  3 };
  print (p1, p3, p4, r.a + r.c, i, g1 + g3);
  print(s1 1  undefined  + s2 (1, 2)  (3, 4)  + s3 [1, 2]  + s4(Just 1)  + s5   + s6 1);
  print (
    D1,
    C (1 ::Int) ,
    D 1 ,
    N 1  + N 2 ,
    N 1  <> mempty,
    M 1  <> M 2 ,
    Gd 'x' ,
    Rd 1 ,
    fmap (+ 1) (C (1 ::Int))
  );
  putStrLn
   (named(D 1)  ++ named(N 1)  ++ named D1  ++ named(Rd 2)  ++ empties Nothing  Nothing  Nothing  E);

  print(D1 == D2 && M 1  == mempty)
}
}
