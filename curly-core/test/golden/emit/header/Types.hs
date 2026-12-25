{-# LINE 1 "Types.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}
module Main (Main.main) where {

import Data.Kind ( Constraint, Type);
import Data.Monoid ( Sum(..));
import Data.Proxy ( Proxy(..));

data Nat = Z |S Nat;
data Vec(n::Nat) a where {
  Nil :: Vec Z a;
  Cons :: a -> Vec n a -> Vec (S n) a
}; toList' :: forall (n :: Nat) a. Vec n a -> [a];
   toList'            v                  = case  (v) of {
  Nil -> [];
  Cons x  xs  -> (x :   toList' xs)
}; headV :: forall (n :: Nat) a. Vec (S n) a -> a;
   headV            v                   = case  (v) of { Cons x _-> x };

data HList(ts::[Type]) where {
  HNil :: HList '[];
  (:&) :: t -> HList ts -> HList (t ': ts)
};
infixr 5 :&;
type family All(c::Type -> Constraint)(ts::[Type])::Constraint where {
  All c  '[]  = ();
  All c   (t ':  ts)  = (c t , All c  ts )
}; showH :: forall (ts :: [Type]). All Show ts => HList ts -> [String];
   showH             h                                           = case  (h) of {
  HNil -> [];
  x :& xs -> (show x :    showH xs)
};

data Some = forall a.         Show a => Some a; showSome :: Some -> String;
   showSome s                = case  (s) of { Some x -> show x};

newtype Age = Age Int deriving stock (Show, Eq, Ord) deriving newtype (Num);
newtype Score = Score Int deriving stock (Show) deriving (Semigroup, Monoid) via (Sum Int);
data Point = Point Int !Int deriving stock (Show, Eq, Ord);
data Opts = Opts            { level:: !Int,name::Maybe String  } deriving stock (Show, Eq);
data Wrap(f::Type -> Type) a =  Wrap(f a);
deriving stock instance                  Show(f a) => Show (Wrap f a);

class Container f where {
  type Elem f ::Type; empty :: f; insert :: Elem f -> f -> f; toL :: f -> [Elem f]



};
instance Container [a] where {
  type Elem [a]  = a;
      empty = [];
     insert x  c  = (x :   c);
     toL c  = c
};


class Described a where { {-# MINIMAL describe | name' #-}; describe :: a -> String;
     describe x             = "<" ++ name' x  ++ ">"; name' :: a -> String;
     name' x             = describe x
};
instance Described Bool where { name' b= if (b) then "yes" else "no" };
instance                      Described a => Described [a] where { describe xs = concatMap describe xs };

instance {-# OVERLAPPING #-} Described [Char] where { describe s = s };

class (                Semigroup a,  Eq a) => Monoid' a where { unit :: a };
instance Monoid' String where {unit = "" }; applyAll :: (forall a. [a] -> Int) -> [Int] -> String -> Int;

   applyAll f                        xs         s               = f xs  + f s;
type Pair a  = (a, a);
type NatTrans f  g  = forall a. f a  -> g a; listToMaybe' :: NatTrans [] Maybe;
    listToMaybe'                      = \case { (x :   _) -> Just x;  [] -> Nothing }; swap' :: forall a. Pair a -> Pair a;
   swap' p                    = (snd p , fst p ); curried :: (Int -> Int -> Int) -> (((Int, Int)) -> Int) -> (Int -> (Int -> Int)) -> Int;
   curried f                     g                       h                            =
  f 1  2  + g (3, 4)  + (h 5 ) 6; proxies :: (Proxy '(Int, Bool), Proxy "sym", Proxy 3, Proxy '[Int]);
    proxies                                                               = (
  Proxy,
  Proxy,
  Proxy,
  Proxy
); main :: IO ();

    main           = do {
  print (toList'(Cons 'a' (Cons 'b'  Nil)) , headV(Cons (1 ::Int)  Nil) );
  print(showH((1 ::Int) :& True :& "x" :& HNil));
  putStrLn(concatMap showSome  [Some (1 ::Int) , Some 'c' ]);
  print (Age 1  + 2, Score 1  <> Score 2  <> mempty, Point 1  2  < Point 1  3 );
  print (Opts { level = 1, name = Nothing }, Wrap(Just 'x') );
  print (
    toL(insert (1 ::Int)  ([] ::[Int])) ,
    null(toL (empty ::[Int])) ,
    describe [True, False] ,
    describe "s"
  );
  print (unit ::String);
  print (applyAll length  [1, 2]  "abc" , listToMaybe' "z" , swap' (1, (2 ::Int)) );
  print(curried(\a  b ->  a + b)(\(a, b) ->  a * b) (\a -> \b -> a - b));
  print proxies
}
}
