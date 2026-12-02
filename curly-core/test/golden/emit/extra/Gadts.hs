{-# LINE 1 "Gadts.curly" #-}
{-# LANGUAGE DerivingStrategies, EmptyCase, EmptyDataDecls, ExistentialQuantification, ExplicitForAll, GADTSyntax, KindSignatures, LexicalNegation, NamedFieldPuns, StandaloneDeriving #-}{-# COLUMN 1 #-}{-# LANGUAGE GADTs, DataKinds, StandaloneKindSignatures #-}
{-| GADT-style declarations, kind signatures and standalone deriving. -}
module Main (main) where {

import Data.Kind (Type);

-- | A typed expression language.
data Expr a  where {
  IntE  ::Int -> Expr Int;
  BoolE ::Bool -> Expr Bool;
  If    ::Expr Bool  -> Expr a  -> Expr a  -> Expr a;

  -- | A record constructor.
  Pair  ::{ left::Expr a , right::Expr b  } -> Expr (a, b);

  Lit   ::{-# COLUMN 11 #-}!Int -> Expr Int;
  (:+:) ::Expr Int  -> Expr Int  -> Expr Int;
  Fst   ::Expr (a, b)  -> Expr a
};
deriving instance Show(Expr a);

infixl 6 :+:;

eval ::Expr a  -> a;
   eval(IntE n)  = n;
   eval(BoolE b)  = b;
   eval(If c  t  e)  = if (eval c ) then{-# COLUMN 37 #-}eval t  else eval e;
   eval Pair { left, right }  = (eval left , eval right );
   eval(Lit n)  = n;
   eval(a :+: b) = eval a  + eval b;
   eval(Fst p)  = fst(eval p);

data Nat = Z | S Nat;

-- | A kind signature instead of parameters.
data Vec ::Nat -> Type -> Type where {
  VNil  ::Vec 'Z  a;
  VCons ::a -> Vec n  a  -> Vec('S n)  a
};

vhead ::Vec('S n)  a  -> a;
   vhead(VCons x  _)  = x;

vtoList ::Vec n  a  -> [a];
   vtoList VNil  = [];
   vtoList(VCons x  xs)  = x :  vtoList xs;

-- | Existential quantification with a context; two constructors in one signature.
data Showable where {
  MkShowable ::forall a. Show a  => a -> Showable;
  Quiet, Loud ::String -> Showable
};

describe ::Showable -> String;
   describe(MkShowable x)  = show x;
   describe(Quiet s)  = s;
   describe(Loud s)  = s ++ "!";

-- | A newtype in GADT form, with a deriving clause.
newtype Age where {
  MkAge ::Int -> Age
} deriving (Show, Eq);

newtype Wrap a  ::Type where { MkWrap ::{ unWrap ::a } -> Wrap a  }
  deriving stock (Show);

-- | A standalone kind signature.
type Tagged ::Type -> Type -> Type;
data Tagged t  a  = Tagged a  deriving (Show);

-- | A data type without constructors, with a kind.
data Void1 ::Type -> Type;

absurd1 ::Void1 a  -> b;
   absurd1 v  = case  (v) of {{-# COLUMN 28 #-}};

data Unpacked where {
  MkUnpacked ::{-# UNPACK #-} !Int -> !Int -> Unpacked
} deriving (Show);

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print(eval(If(BoolE True) (IntE 1  :+: Lit 2) (IntE 0)));
  print(eval(Fst Pair { left = IntE 7 , right = BoolE False  }));
  print(Pair(Lit 1) (BoolE True));
  print(right(Pair(Lit 1) (BoolE True)));
  let{v = VCons 'a' (VCons 'b'  VNil) };
  print (vhead v , vtoList v );
  putStrLn(unwords(map describe  [MkShowable (1 ::Int) , MkShowable "s" , Quiet "q" , Loud "l" ]));
  print (MkAge 3 , MkAge 3  == MkAge 4 , MkWrap 'w' , unWrap(MkWrap True) );
  print (Tagged 1  ::Tagged Bool  Int );
  print(either absurd1  id  (Right 5  ::Either(Void1 ())  Int ));
  print(MkUnpacked 1  2)
}
}
