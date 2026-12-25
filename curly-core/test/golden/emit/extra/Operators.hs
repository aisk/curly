{-# LINE 1 "Operators.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}

module Main (Main.main) where {

import Data.Proxy ( Proxy(..));
import GHC.TypeLits ( KnownNat, Nat, natVal, type (+), type (<=));



   calc :: Int ->  Int ->Int;{-# COLUMN 4 #-}calc a       b =
(let {{-# COLUMN 3 #-}infixl 6 |+|;
  infixl 7 |*|;
     (|+|) :: Int ->  Int ->Int;{-# COLUMN 6 #-}(|+|) x       y            = x + y;
     (|*|) :: Int ->  Int ->Int;{-# COLUMN 6 #-}(|*|) x       y            = x * y } in
  a |+| b |*| 2
);

class Sg a where {
  infixr 6 <<>>;
     (<<>>) :: a ->  a ->a
};
instance Sg Int where {{-# COLUMN 23 #-}(<<>>) a  b  = a + b };

infix 4 :::;
data W =               Int ::: Int deriving stock ({-# COLUMN 17 #-}Show);

    functions ::{-# COLUMN 16 #-}[Int];{-# COLUMN 5 #-}functions        = [
  foldr (+)  0  [1, 2, 3] ,
  (*) 2  3 ,
  (subtract 1 ) 5 ,
  foldr(\a  b ->  a - b) 0  [1, 2]
];
   negated :: Int ->[Int];{-# COLUMN 4 #-}negated x              = [-x, 1 - -x, -({-# COLUMN 43 #-}abs x), -(x + 1), x - 1, x{-# COLUMN 69 #-}-{-# COLUMN 70 #-}1, -x * 2, (-x) ^ (2 ::Int)];



    ranges ::{-# COLUMN 13 #-}[[Int]];{-# COLUMN 5 #-}ranges          = [
  [1 .. 3],
  [1, 3 .. 7],
  take 2  [5 ..] ,
  take 2  [5, 7 ..] ,
  [3, 2 .. 1],
  [-3 .. -1],
  [-1, -2 .. -4]
];
    chars ::{-# COLUMN 12 #-}String;{-# COLUMN 5 #-}chars         = ['a' .. 'e'] ++ ['a', 'c' .. 'g'];



infixr 5 :+:;
data (:+:) a  b =                L a | R b deriving stock ({-# COLUMN 27 #-}Show);
infixr 6 :*:;
data (:*:) a  b =                a :*: b deriving stock ({-# COLUMN 27 #-}Show);
type (~>) a  b  = a -> Maybe b;
type family (++)(a::[k])(b::[k])::[k] where {
  (++) '[]  ys  = ys;
  (++)  (x ':  xs)  ys  =  (x ': (xs ++ ys))
};

   f1 :: Int :+: Bool ->Int ~> String;{-# COLUMN 4 #-}f1 x                               = \{-# COLUMN 41 #-}_ -> case  (x) of {{-# COLUMN 58 #-}L n  -> Just(show n);  R _  -> Nothing };
   apply :: Int ~> String ->Maybe String;{-# COLUMN 4 #-}apply f                                = f 2;
   f2 :: forall{-# COLUMN 7 #-}n. (                           KnownNat n,  1 <= n) =>{-# COLUMN 13 #-}Proxy n -> Integer;{-# COLUMN 4 #-}f2    p                                               = natVal p;
   f3 :: Proxy('[Int] ++ '[Bool]) ->Proxy '[Int, Bool];{-# COLUMN 4 #-}f3 p                                                 = p;
   f4 :: forall ({-# COLUMN 7 #-}a::Nat).   Proxy a -> Proxy a;{-# COLUMN 4 #-}f4         p                      = p;



data Δ =               Δ Int | Ünïcode deriving stock ({-# COLUMN 17 #-}Show);
   λx :: Int ->   Int ->Int;{-# COLUMN 4 #-}λx α       β'            = α + β';
    naïve ::{-# COLUMN 12 #-}Int;{-# COLUMN 5 #-}naïve      = 1;
    数 ::{-# COLUMN 8 #-}Int;{-# COLUMN 5 #-}数      = 2;
infixr 5 ∘;
   (∘) :: forall{-# COLUMN 8 #-}a  b  c.   (b -> c) ->(a -> b) ->{-# COLUMN 40 #-}a -> c;{-# COLUMN 4 #-}(∘)          f          g                  = \{-# COLUMN 49 #-}x -> f(g x);
   (≤) :: Int ->  Int ->Bool;{-# COLUMN 4 #-}(≤) a       b             = a <= b;
   (⊕) :: Int ->  Int ->Int;{-# COLUMN 4 #-}(⊕) a       b            = a + b;
   (⇸) :: Bool ->  Bool ->Bool;{-# COLUMN 4 #-}(⇸) a        b              = not a  || b;
type Ω = Int;
    x₁ ::{-# COLUMN 9 #-}Ω;{-# COLUMN 5 #-}x₁    = 3;

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
  print (calc 1  2 , (1 ::Int) <<>> 2, 3 ::: 4);
  print (functions, negated 3 );
  print (ranges, chars);
  print (apply(f1(L 1)) , apply(f1(R True)) , f2 (Proxy ::Proxy(2 + 3)) , (1 ::Int) :*: 'c');
  print (f3 Proxy , f4 (Proxy ::Proxy 3 ) );
  print (
    λx naïve  数  ⊕ x₁,
    ((\{-# COLUMN 7 #-}x -> x + 1) ∘ (\{-# COLUMN 22 #-}x -> x * 2)) (5 ::Int) ,
    1 ≤ 2,
    Δ 1 ,
    Ünïcode,
    True ⇸ False
  );
  print((1 ::Int) /= 2 && 'a' /= 'b');
  putStrLn "→ ∀ λ 😀"
}
}
