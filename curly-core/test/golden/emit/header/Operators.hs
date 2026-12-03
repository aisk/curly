{-# LINE 1 "Operators.curly" #-}
{-# LANGUAGE ExplicitForAll, ExplicitNamespaces, KindSignatures, LexicalNegation, TupleSections, TypeOperators #-}{-# LANGUAGE DataKinds, TypeFamilies, UndecidableInstances, NoStarIsType, MultiParamTypeClasses, FlexibleInstances #-}


module Main (main) where {

import Data.Kind (Type);
import Data.Proxy (Proxy(..));
import GHC.TypeLits (KnownNat, Nat, natVal, type (*), type (+), type (<=)); calc :: Int -> Int -> Int;



   calc a       b            = a |+| b |*| 2 where {
  infixl 6 |+|;
  infixl 7 |*|;
  (|+|) ::Int -> Int -> Int;
     (|+|) x  y  = x + y; (|*|) :: Int -> Int -> Int;
     (|*|) x       y            = x * y
}; blk :: Int -> Int;

   blk a           =(
let { infixr 0 `ap`; ap :: (Int -> Int) -> Int -> Int;
     ap f              x            = f x; (.+.) :: Int -> Int -> Int;
     (.+.)                      = (+);
  infixl 6 .+. } in
  (+ 1) `ap` a .+. 2
);

class Sg a where {
  infixr 6 <<>>;
  (<<>>) ::a -> a -> a
};
instance Sg Int where { (<<>>) a b = a + b };

data V = V Int  Int  deriving (Show);
infixr 5 `V`;
infix 4 :::;
data W = Int ::: Int deriving (Show); sections :: [Int];



   sections          = [
  (+ 1) 1 ,
  (2 *) 3 ,
  (`div` 2) 9 ,
  (9 `div`) 2 ,
  (subtract 1 ) 5 ,
  (- 1) 5 ,
  (-1)
]; backticks :: [Int];
   backticks          = [(`subtract` 1) 5 , (5 `subtract`) 1 , (`div` 2) 7 ]; tuples :: [(Int, Char, Bool)];
   tuples                        = [
  (, 'a', True) 1 ,
  (1, , False) 'b' ,
  (1, 'c',) True ,
  (, 'd',) 1  False ,
  (,,) 1  'e'  True
]; negated :: Int -> [Int];
   negated x              = [(*(-x))2 , ((-x) *) 2,(subtract(-x)) 1 ]; ranges :: [[Int]];



   ranges            = [
  [1 .. 3],
  [1, 3 .. 7],
  take 2  [5 ..] ,
  take 2  [5, 7 ..] ,
  [3, 2 .. 1],
  [-3 .. -1],
  [-1, -2 .. -4]
]; chars :: String;
   chars           = ['a' .. 'e'] ++ ['a', 'c' .. 'g']; bounded :: Int -> Int -> [Int];
   bounded x       y              = [x .. y] ++ [x, y .. y + 2] ++ [x..y];



infixr 5 :+:;
data a :+: b = L a  | R b  deriving (Show);
infixr 6 :*:;
data (a ::Type) :*: (b ::Type) = a :*: b deriving (Show);
type a ~> b = a -> Maybe b;
type (<~) a  b  = b -> a;
data (:%) a  b  = a :% b deriving (Show);
newtype a :. b = Comp (a, b);
type family a ++ b where {
  '[] ++ ys = ys;
  (x ':  xs) ++ ys = x ':  (xs ++ ys)
};
class a <: b where { up :: a -> b };
instance Int <: Integer where { up x = toInteger x};
class (<<:) a  b where { down :: b -> a };
instance (<<:) Int  Integer where { down x= fromInteger x  };
data a `Pair` b = Pair a  b;
type Op = (:+:);
type Fn = (->) Int; f1 :: Int :+: Bool -> Int ~> String;

   f1 x                               = \_-> case  (x) of { L n -> Just (show n); R _-> Nothing }; f2 :: forall n. (KnownNat n, 1 <= n) => Proxy n -> Integer;
   f2    p                                               = natVal p; f3 :: Op Int Bool -> Fn Int;
   f3 x                          = \_-> case  (x) of { L n -> n; R _-> 0 }; f4 :: Int `Pair` Bool -> Int;
   f4 x                        = case  (x) of { Pair a _-> a }; f5 :: (<~) Int Bool -> Int;
   f5 g                        = g True; f6 :: Int :. Bool -> Int;
   f6 c                    = case  (c) of { Comp (a, _) -> a }; f7 :: Proxy ('[Int] ++ '[Bool]) -> Proxy '[Int, Bool];
   f7 p                                                 = p; f8 :: forall (a :: Nat). Proxy a -> Proxy a;
   f8         p                      = p;



data Δ = Δ Int  | Ünïcode deriving (Show); λx :: Int -> Int -> Int;
   λx α       β'            = α + β'; naïve :: Int;
    naïve      = 1; 数 :: Int;
    数      = 2;
infixr 5 ∘; (∘) :: forall a b c. (b -> c) -> (a -> b) -> a -> c;
   (∘)          f          g                  = \x-> f(g x); (≤) :: Int -> Int -> Bool;
   (≤) a       b             = a <= b; (⊕) :: Int -> Int -> Int;
   (⊕) a       b            = a + b; (→) :: Bool -> Bool -> Bool;
   (→) a        b              = not a  || b;
type Ω = Int; x₁ :: Ω;
    x₁    = 3; main :: IO ();

   main       = do{
  print (calc 1  2 , blk 3 , (1 ::Int) <<>> 2, 1 `V` 2, 3 ::: 4);
  print (sections  , backticks  , negated 3 );
  print tuples;
  print (ranges  , chars  , bounded 1  3 );
  print (
    f1(L 1)  2 ,
    f2 (Proxy ::Proxy(2 + 3 * 4)) ,
    (1 ::Int) :*: 'c',
    (up (1 ::Int)  ::Integer),
    (down (7 ::Integer)  ::Int)
  );
  print (
    f3(L 4)  0  + f4(Pair 1  True) ,
    f5 (\b -> if (b) then 1 else 0),
    f6(Comp (5, True)) ,
    (1 ::Int) :% 'x'
  );
  print (f7 Proxy , f8 (Proxy ::Proxy 3 ) );
  print (λx naïve  数  ⊕ x₁, ((+ 1) ∘ (* 2)) (5 ::Int) , 1 ≤ 2, Δ 1 , Ünïcode, True → False);
  putStrLn "→ ∀ λ 😀"
}
}
