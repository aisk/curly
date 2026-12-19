{-# LINE 1 "declarations.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# COLUMN 1 #-}module Declarations ({-* Data types -}Declarations.Colour(..), Declarations.Void, {-* Types -}Declarations.Name, {-* Classes -}{-* Values -}Declarations.limit, 




























































         lo, Age(..)) where {
{-# LINE 5 "declarations.curly" #-}
       data Colour =                   Red |Green |Blue deriving stock ({-# COLUMN 29 #-}Show, Eq);
data Pair a  b ={-# COLUMN 6 #-}Pair       a  b;
data Person ={-# COLUMN 6 #-}Person               { name::String, age::{-# COLUMN 48 #-}!Int } deriving stock ({-# COLUMN 22 #-}Show);
data Shape =
  Circle Double |
  Rect { width::Double, height:: {-# UNPACK #-}{-# COLUMN 41 #-}!Double } |
  (:+) Int  Int |
  Int :| [Int] deriving stock (
{-# LINE 8 "declarations.curly" #-}
                    Show, Eq);





data Expr a where {
  IntE ::{-# COLUMN 8 #-}Int ->Expr Int;
  If ::{-# COLUMN 6 #-}Expr Bool ->Expr a ->Expr a -> Expr a
};
data Some = forall a. (         Show a,  Eq a) =>{-# COLUMN 13 #-}MkSome    a;
              data Void;
newtype Age ={-# COLUMN 9 #-}Age Int deriving newtype (Num) deriving anyclass ({-# COLUMN 57 #-}ToJSON);
newtype Score ={-# COLUMN 9 #-}Score Int deriving ( Semigroup, Monoid) via(Sum Int);

data Tagged(t::Type) a ={-# COLUMN 6 #-}Tagged             a; type role Tagged nominal _;
data instance Vec Int =  VecInt Int;



       type Name = String;
type (~>) f  g  = forall a. f a  -> g a;
type family Elem c ::Type where {{-# COLUMN 29 #-}Elem [a]  = a; Elem Text  = Char };
type instance Elem2 Int  = Bool;



class Marker a;
class (                                Functor f,  Show Int) =>{-# COLUMN 7 #-}Container(f::Type -> Type) where {
  type Key f;
     get :: forall{-# COLUMN 10 #-}a.    f a ->   Key f -> Maybe a;
      none :: forall a.{-# COLUMN 13 #-}f a;

     size :: forall a.{-# COLUMN 14 #-}f a -> Int;{-# COLUMN 6 #-}size(x::f a)       = length(toList x);{-# INLINE size #-}
};
instance Container [] where {
  type Key []  = Int;
     get x  k  = lookup k (zip [0..]  x);
      none = []
};

instance {-# OVERLAPPING #-}{-# COLUMN 28 #-}Pretty a =>{-# COLUMN 10 #-}Pretty [a] where {               pretty xs  = concatMap pretty  xs  };
deriving stock instance (                Show a,  Show b) =>{-# COLUMN 19 #-}Show(Pair a  b);
deriving newtype instance Num Age;



infixl 6 <+>;
           (<+>) :: Int ->  Int ->Int;{-# COLUMN 12 #-}(<+>) a       b            = a + b;{-# INLINE (<+>) #-};
           limit ::{-# COLUMN 19 #-}Int;{-# COLUMN 12 #-}limit      = 10;
    (lo, hi) = (1, 2);


   old :: forall{-# COLUMN 8 #-}a.                Num a =>{-# COLUMN 14 #-}a ->a;{-# COLUMN 4 #-}old    x =                   (let {y = x } in{-# COLUMN 46 #-}y + 1 );{-# SPECIALIZE old ::
{-# LINE 59 "declarations.curly" #-}
            (Int) -> Int #-};{-# DEPRECATED old ["use limit"] #-}



}
