{-# LINE 1 "Operators.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}

module Main (Main.main) where {

import Data.Proxy ( Proxy(..));
import GHC.TypeLits ( KnownNat, Nat, natVal, type (+), type (<=)); calc :: Int -> Int -> Int;



   calc a       b =
(let { infixl 6 |+|;
  infixl 7 |*|; (|+|) :: Int -> Int -> Int;
     (|+|) x       y            = x + y; (|*|) :: Int -> Int -> Int;
     (|*|) x       y            = x * y } in
  a |+| b |*| 2
);

class Sg a where {
  infixr 6 <<>>; (<<>>) :: a -> a -> a

};
instance Sg Int where { (<<>>) a b = a + b };

infix 4 :::;
data W =               Int ::: Int deriving stock (Show); functions :: [Int];

    functions        = [
  foldr (+)  0  [1, 2, 3] ,
  (*) 2  3 ,
  (subtract 1 ) 5 ,
  foldr(\a  b ->  a - b) 0  [1, 2]
]; negated :: Int -> [Int];
   negated x              = [-x, 1 - -x, -(abs x),-(x + 1), x - 1, x - 1, -x * 2, (-x) ^ (2 :: Int)]; ranges :: [[Int]];



    ranges          = [
  [1 .. 3],
  [1, 3 .. 7],
  take 2  [5 ..] ,
  take 2  [5, 7 ..] ,
  [3, 2 .. 1],
  [-3 .. -1],
  [-1, -2 .. -4]
]; chars :: String;
    chars         = ['a' .. 'e'] ++ ['a', 'c' .. 'g'];



infixr 5 :+:;
data (:+:) a  b =                L a | R b deriving stock (Show);
infixr 6 :*:;
data (:*:) a  b =                a :*: b deriving stock (Show);
type (~>) a  b  = a -> Maybe b;
type family (++)(a::[k])(b::[k])::[k] where {
  (++) '[]  ys  = ys;
  (++)  (x ':  xs)  ys  =  (x ': (xs ++ ys))
}; f1 :: Int :+: Bool -> Int ~> String;

   f1 x                               = \_ ->case  (x) of { L n -> Just (show n); R _-> Nothing }; apply :: Int ~> String -> Maybe String;
   apply f                                = f 2; f2 :: forall n. (KnownNat n, 1 <= n) => Proxy n -> Integer;
   f2    p                                               = natVal p; f3 :: Proxy ('[Int] ++ '[Bool]) -> Proxy '[Int, Bool];
   f3 p                                                 = p; f4 :: forall (a :: Nat). Proxy a -> Proxy a;
   f4         p                      = p;



data Δ =               Δ Int | Ünïcode deriving stock (Show); λx :: Int -> Int -> Int;
   λx α       β'            = α + β'; naïve :: Int;
    naïve      = 1; 数 :: Int;
    数      = 2;
infixr 5 ∘; (∘) :: forall a b c. (b -> c) -> (a -> b) -> a -> c;
   (∘)          f          g                  = \x ->f(g x); (≤) :: Int -> Int -> Bool;
   (≤) a       b             = a <= b; (⊕) :: Int -> Int -> Int;
   (⊕) a       b            = a + b; (⇸) :: Bool -> Bool -> Bool;
   (⇸) a        b              = not a  || b;
type Ω = Int; x₁ :: Ω;
    x₁    = 3; main :: IO ();

    main           = do {
  print (calc 1  2 , (1 ::Int) <<>> 2, 3 ::: 4);
  print (functions, negated 3 );
  print (ranges, chars);
  print (apply(f1(L 1)) , apply(f1(R True)) , f2 (Proxy ::Proxy(2 + 3)) , (1 ::Int) :*: 'c');
  print (f3 Proxy , f4 (Proxy ::Proxy 3 ) );
  print (
    λx naïve  数  ⊕ x₁,
    ((\x ->x + 1) ∘ (\x ->x * 2)) (5 ::Int) ,
    1 ≤ 2,
    Δ 1 ,
    Ünïcode,
    True ⇸ False
  );
  print((1 ::Int) /= 2 && 'a' /= 'b');
  putStrLn "→ ∀ λ 😀"
}
}
