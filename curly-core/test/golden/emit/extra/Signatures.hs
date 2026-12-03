{-# LINE 1 "Signatures.curly" #-}
{-# LANGUAGE ExistentialQuantification, ExplicitForAll, ExplicitNamespaces, GADTSyntax, KindSignatures, LexicalNegation, TypeApplications, TypeOperators #-}{-# COLUMN 1 #-}{-# LANGUAGE RankNTypes, ImpredicativeTypes, ScopedTypeVariables, TypeFamilies, GADTs, DataKinds #-}
{-# LANGUAGE AllowAmbiguousTypes, PartialTypeSignatures #-}
{-# OPTIONS_GHC -Wno-partial-type-signatures -fdefer-typed-holes -Wno-typed-holes #-}


module Main (main) where {

import Data.Kind (Type);
import Data.Proxy (Proxy(..));
import Data.Type.Equality ((:~:)(Refl), type (~~));
import GHC.TypeLits (natVal, symbolVal);



inc ::_ -> Int;
   inc x  = x + 1;

same ::_ => a -> a -> Bool;
   same x  y  = x == y;

   pair :: Int ->  _ ->_;{-# COLUMN 4 #-}pair x       y        = (x, y);

isJust ::Maybe _  -> Bool;
   isJust(Just _)  = True;
   isJust Nothing  = False;

shown ::(Show a , _) => a -> String;
   shown x  = show(x == x);



   holeOperand :: Int ->Int;{-# COLUMN 4 #-}holeOperand x            = x + _;
   holeNamed :: Int ->Int;{-# COLUMN 4 #-}holeNamed x            = _undefinedHere x;
   holeCalled :: Int ->Int;{-# COLUMN 4 #-}holeCalled x            = (_) x;
   holeArgument ::  [Int] ->[Int];{-# COLUMN 4 #-}holeArgument xs                = map (_)  xs;



   applyAll ::(forall a. [a] -> Int) ->  [Int] ->   String ->Int;{-# COLUMN 4 #-}applyAll f                        xs         ys               = f xs  + f ys;

twice ::(forall a. a -> a) -> (Int, Bool) -> (Int, Bool);
   twice f  (a, b)  = (f a , f b );

newtype Nat f  g  = Nat(forall x. f x  -> g x);

   runNat :: forall ({-# COLUMN 11 #-}f::Type -> Type)(g::Type -> Type) a.    Nat f  g ->   f a -> g a;{-# COLUMN 4 #-}runNat                                      n             x              = case  (n) of {
  Nat h  -> h x
};

ids ::[forall a. a -> a];
    ids = [id,\x -> x];

   useIds ::  [forall a. a -> a] ->(Int, Bool);{-# COLUMN 4 #-}useIds fs                                   = case  (fs) of {
  f :  _ -> (f 1 , f True );
  [] -> (0, False)
};

   withShow ::(forall a. Show a  => a -> String) ->{-# COLUMN 51 #-}String;{-# COLUMN 4 #-}withShow k                                            = k (1 ::Int)  ++ k True;

   deep ::((forall a. a -> a) -> Int) ->{-# COLUMN 40 #-}Int;{-# COLUMN 4 #-}deep f                                  = f id;

   nested :: forall{-# COLUMN 11 #-}b.    b ->forall c. c -> b;{-# COLUMN 4 #-}nested    x                       = \{-# COLUMN 40 #-}_ -> x;



   sameType :: forall{-# COLUMN 13 #-}a  b.                        (a ~ b, Eq a) =>{-# COLUMN 22 #-}a ->  b ->Bool;{-# COLUMN 4 #-}sameType       x     y                              = x == y;

conv ::(a ~ b) => a -> b;
   conv x  = x;

conv2 ::(a ~ Int, Show a ) => a -> String;
   conv2 x  = show(x + 1);

type family F a  ::Type where { F Int  = Bool };

   fam :: forall{-# COLUMN 8 #-}a.                           (a ~ Int, F a  ~ Bool) =>{-# COLUMN 14 #-}a ->  F a -> Bool;{-# COLUMN 4 #-}fam    x     y                                         = y && x == 0;

   het :: forall{-# COLUMN 8 #-}a  b.                        (a ~~ b, Eq a) =>{-# COLUMN 17 #-}a ->  b ->Bool;{-# COLUMN 4 #-}het       x     y                               = x == y;

   cast :: forall{-# COLUMN 9 #-}a  b.    a :~: b ->  a ->b;{-# COLUMN 4 #-}cast       r           x        = case  (r) of {{-# COLUMN 50 #-}Refl -> x };

data T a  where {
  MkT ::(a ~ Int) => a -> T a
};
data U a  = (a ~ Bool) => MkU a;



   sizeOf :: forall{-# COLUMN 11 #-}a.             (Bounded a , Enum a) =>{-# COLUMN 17 #-}Int;{-# COLUMN 4 #-}sizeOf                                     = fromEnum(maxBound{-# COLUMN 66 #-}@a) - fromEnum(minBound{-# COLUMN 89 #-}@a);

data Some where { Some ::forall a. Show a  => a -> Some };

   showSome :: Some ->String;{-# COLUMN 4 #-}showSome s                = case  (s) of {{-# COLUMN 44 #-}Some{-# COLUMN 48 #-}@t x  -> show (x ::t)  };

   fromJ :: Maybe Int -> Int;{-# COLUMN 4 #-}fromJ m                   = case  (m) of {
  Just{-# COLUMN 7 #-}@Int n  -> n;
  Nothing{-# COLUMN 10 #-}@Int   -> 0
};



   locals :: (Int, Bool);{-# COLUMN 4 #-}locals               =(
let {{-# COLUMN 3 #-}ident ::a -> a;
     ident x  = x;
  dup, dup2 ::forall a. a -> (a, a);
     dup x  = (x, x);
      dup2 = dup;
     single :: forall{-# COLUMN 13 #-}b.                  Show b =>{-# COLUMN 19 #-}b ->[b];{-# COLUMN 6 #-}single    x                        = [x];
      n::Int;{-# COLUMN 7 #-}n      = 3;
     ((p, q)::(Int, Bool))= (n, True);
      k::forall c. c -> Int;{-# COLUMN 7 #-}k                     = \{-# COLUMN 31 #-}_ -> 1 } in
  (ident p  + length(single n)  + fst(dup2(k q)) , ident q  && fst(dup True) )
);

   scoped :: forall{-# COLUMN 11 #-}a.                     Show a =>{-# COLUMN 18 #-}[a] ->Int;{-# COLUMN 4 #-}scoped    xs                          = go xs  where {
  go ::[a] -> Int;
     go []  = 0;
     go(y :  ys) = length(show y)  + go ys
};

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print (inc 1 , same 'a'  'b' , pair 1  True , isJust(Just ()) , shown True );
  print(length [holeOperand, holeNamed, holeCalled]  + length [holeArgument]);
  print (
    applyAll length  [1, 2]  "abc" ,
    twice id  (1, True) ,
    runNat(Nat(take 1))  [(1 ::Int), 2]
  );
  print (useIds ids , withShow show , deep (\{-# COLUMN 44 #-}f -> f 3) , (nested 'q'  ()  ::Char));
  print (
    sameType (1 ::Int)  2 ,
    (conv 'c'  ::Char),
    conv2 41 ,
    fam 0  True ,
    het 'a'  'a' ,
    cast Refl  'z'
  );
  print (case  (MkT 3 ) of {{-# COLUMN 27 #-}MkT n  -> n + 1 }, case  (MkU True ) of {{-# COLUMN 66 #-}MkU b  -> not b  });
  print (read{-# COLUMN 14 #-}@Int "42" , show{-# COLUMN 30 #-}@(Maybe Int )(Just 1) , read{-# COLUMN 58 #-}@[Int] "[1,2]" , sizeOf{-# COLUMN 81 #-}@Bool  );
  print (
    natVal(Proxy{-# COLUMN 17 #-}@3),
    symbolVal(Proxy{-# COLUMN 20 #-}@"hi"),
    either{-# COLUMN 11 #-}@String{-# COLUMN 18 #-}@Int{-# COLUMN 22 #-}@Int length  (+ 1) (Right 2) ,
    maybe{-# COLUMN 10 #-}@_{-# COLUMN 12 #-}@Int 0  (+ 1) (Just 2)
  );
  print (
    showSome(Some 'c') ,
    fromJ(Just 3)  + fromJ Nothing ,
    map{-# COLUMN 8 #-}@Int{-# COLUMN 12 #-}@Int (* 2)  [1, 2] ,
    (+){-# COLUMN 8 #-}@Int 1  2
  );
  print (fromIntegral{-# COLUMN 22 #-}@Int{-# COLUMN 26 #-}@Double 3 , length{-# COLUMN 44 #-}@[]{-# COLUMN 47 #-}@Int [] , Left{-# COLUMN 61 #-}@Int{-# COLUMN 65 #-}@() 1 , pure{-# COLUMN 77 #-}@Maybe 'x' );
  print (locals  , scoped [(1 ::Int), 22] )
}
}
