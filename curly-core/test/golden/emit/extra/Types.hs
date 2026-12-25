{-# LINE 1 "Types.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}
module Main (Main.main) where {

import Data.Kind ( Constraint, Type);
import Data.Monoid ( Sum(..));
import Data.Proxy ( Proxy(..));

data Nat = Z |S Nat;
data Vec(n::Nat) a where {
  Nil ::{-# COLUMN 8 #-}Vec Z  a;
  Cons ::{-# COLUMN 8 #-}a ->{-# COLUMN 11 #-}Vec n  a -> Vec(S n)  a
};
   toList' :: forall ({-# COLUMN 12 #-}n::Nat) a.    Vec n  a -> [a];{-# COLUMN 4 #-}toList'            v                  = case  (v) of {
  Nil -> [];
  Cons x  xs  -> (x :   toList' xs)
};
   headV :: forall ({-# COLUMN 10 #-}n::Nat) a.    Vec(S n)  a -> a;{-# COLUMN 4 #-}headV            v                   = case  (v) of {{-# COLUMN 55 #-}Cons x  _  -> x };

data HList(ts::[Type]) where {
  HNil ::{-# COLUMN 9 #-}HList '[];
  (:&) ::{-# COLUMN 8 #-}t ->{-# COLUMN 11 #-}HList ts -> HList  (t ':  ts)
};
infixr 5 :&;
type family All(c::Type -> Constraint)(ts::[Type])::Constraint where {
  All c  '[]  = (  );
  All c   (t ':  ts)  = (c t , All c  ts )
};
   showH :: forall ({-# COLUMN 10 #-}ts::[Type]).                              All Show  ts =>{-# COLUMN 25 #-}HList ts -> [String];{-# COLUMN 4 #-}showH             h                                           = case  (h) of {
  HNil -> [];
  x :& xs -> (show x :    showH xs)
};

data Some = forall{-# COLUMN 18 #-}a.           Show a =>{-# COLUMN 13 #-}Some    a;
   showSome :: Some ->String;{-# COLUMN 4 #-}showSome s                = case  (s) of {{-# COLUMN 44 #-}Some x  -> show x  };

newtype Age ={-# COLUMN 9 #-}Age Int deriving stock ({-# COLUMN 27 #-}Show, Eq, Ord) deriving newtype ({-# COLUMN 58 #-}Num);
newtype Score ={-# COLUMN 9 #-}Score Int deriving stock ({-# COLUMN 29 #-}Show) deriving ({-# COLUMN 44 #-}Semigroup, Monoid) via(Sum Int);
data Point ={-# COLUMN 6 #-}Point Int  !Int deriving stock ({-# COLUMN 32 #-}Show, Eq, Ord);
data Opts ={-# COLUMN 6 #-}Opts                   { level::{-# COLUMN 38 #-}!Int, name::Maybe String  } deriving stock ({-# COLUMN 20 #-}Show, Eq);
data Wrap(f::Type -> Type) a =  Wrap(f a);
deriving stock instance                  Show(f a) =>{-# COLUMN 19 #-}Show(Wrap f  a);

class Container f where {
  type Elem f ::Type;
      empty ::{-# COLUMN 14 #-}f;
     insert :: Elem f ->   f ->f;
     toL :: f ->[Elem f ]
};
instance Container [a] where {
  type Elem [a]  = a;
      empty = [];
     insert x  c  = (x :   c);
     toL c  = c
};


class Described a where {
{-# LINE 56 "Types.curly" #-}
{-# MINIMAL{-# COLUMN 10 #-}describe | name' #-};

     describe :: a ->String;{-# COLUMN 6 #-}describe x             = "<" ++ name' x  ++ ">";
     name' :: a ->String;{-# COLUMN 6 #-}name' x             = describe x
};
instance Described Bool where {{-# COLUMN 31 #-}name' b  = if (b) then{-# COLUMN 49 #-}"yes" else "no" };
instance                      Described a =>{-# COLUMN 10 #-}Described [a] where {                  describe xs  = concatMap describe  xs  };

instance {-# OVERLAPPING #-}{-# COLUMN 10 #-}Described [Char] where {{-# COLUMN 33 #-}describe s  = s };

class (                Semigroup a,  Eq a) =>{-# COLUMN 7 #-}Monoid' a where {                          unit ::{-# COLUMN 56 #-}a };
instance Monoid' String where {unit = "" };

   applyAll :: (forall{-# COLUMN 23 #-}a. [a] -> Int) ->  [Int] ->  String ->Int;{-# COLUMN 4 #-}applyAll f                        xs         s               = f xs  + f s;
type Pair a  = (a, a);
type NatTrans f  g  = forall a. f a  -> g a;
    listToMaybe' ::{-# COLUMN 19 #-}NatTrans []  Maybe;{-# COLUMN 5 #-}listToMaybe'                      = \case { (x :   _) -> Just x;  [] -> Nothing };
   swap' :: forall a.{-# COLUMN 13 #-}Pair a -> Pair a;{-# COLUMN 4 #-}swap' p                    = (snd p , fst p );
   curried :: (Int ->{-# COLUMN 21 #-}Int  -> Int) ->(((Int, Int)) -> Int) ->(Int -> (Int -> Int)) ->{-# COLUMN 83 #-}Int;{-# COLUMN 4 #-}curried f                     g                       h                            =
  f 1  2  + g (3, 4)  + (h 5 ) 6;
    proxies ::{-# COLUMN 14 #-}(Proxy '(Int, Bool) , Proxy "sym" , Proxy 3 , Proxy '[Int] );{-# COLUMN 5 #-}proxies                                                               = (
  Proxy,
  Proxy,
  Proxy,
  Proxy
);

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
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
  print(curried(\a  b ->  a + b)(\(a, b) ->  a * b) (\{-# COLUMN 53 #-}a -> \{-# COLUMN 58 #-}b -> a - b));
  print proxies
}
}
