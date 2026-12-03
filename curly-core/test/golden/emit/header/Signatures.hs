{-# LINE 1 "Signatures.curly" #-}
{-# LANGUAGE ExistentialQuantification, ExplicitForAll, ExplicitNamespaces, GADTSyntax, KindSignatures, LexicalNegation, TypeApplications, TypeOperators #-}{-# LANGUAGE RankNTypes, ImpredicativeTypes, ScopedTypeVariables, TypeFamilies, GADTs, DataKinds #-}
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
   same x  y  = x == y; pair :: Int -> _ -> _;

   pair x       y        = (x, y);

isJust ::Maybe _  -> Bool;
   isJust(Just _)  = True;
   isJust Nothing  = False;

shown ::(Show a , _) => a -> String;
   shown x  = show(x == x); holeOperand :: Int -> Int;



   holeOperand x            = x + _; holeNamed :: Int -> Int;
   holeNamed x            = _undefinedHere x; holeCalled :: Int -> Int;
   holeCalled x            = (_) x; holeArgument :: [Int] -> [Int];
   holeArgument xs                = map (_)  xs; applyAll :: (forall a . [a] -> Int) -> [Int] -> String -> Int;



   applyAll f                        xs         ys               = f xs  + f ys;

twice ::(forall a. a -> a) -> (Int, Bool) -> (Int, Bool);
   twice f  (a, b)  = (f a , f b );

newtype Nat f  g  = Nat(forall x. f x  -> g x); runNat :: forall (f :: Type -> Type) (g :: Type -> Type) a. Nat f g -> f a -> g a;

   runNat                                      n             x              = case  (n) of {
  Nat h  -> h x
};

ids ::[forall a. a -> a];
    ids = [id,\x -> x]; useIds :: [forall a . a -> a] -> (Int, Bool);

   useIds fs                                   = case  (fs) of {
  f :  _ -> (f 1 , f True );
  [] -> (0, False)
}; withShow :: (forall a . Show a => a -> String) -> String;

   withShow k                                            = k (1 ::Int)  ++ k True; deep :: ((forall a . a -> a) -> Int) -> Int;

   deep f                                  = f id; nested :: forall b. b -> forall c . c -> b;

   nested    x                       = \_-> x; sameType :: forall a b. (a ~ b, Eq a) => a -> b -> Bool;



   sameType       x     y                              = x == y;

conv ::(a ~ b) => a -> b;
   conv x  = x;

conv2 ::(a ~ Int, Show a ) => a -> String;
   conv2 x  = show(x + 1);

type family F a  ::Type where { F Int  = Bool }; fam :: forall a. (a ~ Int, F a ~ Bool) => a -> F a -> Bool;

   fam    x     y                                         = y && x == 0; het :: forall a b. (a ~~ b, Eq a) => a -> b -> Bool;

   het       x     y                               = x == y; cast :: forall a b. a :~: b -> a -> b;

   cast       r           x        = case  (r) of { Refl -> x };

data T a  where {
  MkT ::(a ~ Int) => a -> T a
};
data U a  = (a ~ Bool) => MkU a; sizeOf :: forall a. (Bounded a, Enum a) => Int;



   sizeOf                                     = fromEnum(maxBound @a)- fromEnum(minBound @a);

data Some where { Some ::forall a. Show a  => a -> Some }; showSome :: Some -> String;

   showSome s                = case  (s) of { Some @t x -> show (x :: t) }; fromJ :: Maybe Int -> Int;

   fromJ m                   = case  (m) of {
  Just @Int n -> n;
  Nothing @Int  -> 0
}; locals :: (Int, Bool);



   locals               =(
let { ident :: a -> a;
     ident x  = x;
  dup, dup2 ::forall a. a -> (a, a);
     dup x  = (x, x);
      dup2 = dup; single :: forall b. Show b => b -> [b];
     single    x                        = [x]; n :: Int;
      n      = 3;
     ((p, q)::(Int, Bool))= (n, True); k :: forall c . c -> Int;
      k                     = \_-> 1 } in
  (ident p  + length(single n)  + fst(dup2(k q)) , ident q  && fst(dup True) )
); scoped :: forall a. Show a => [a] -> Int;

   scoped    xs                          = go xs  where {
  go ::[a] -> Int;
     go []  = 0;
     go(y :  ys) = length(show y)  + go ys
}; main :: IO ();

   main       = do{
  print (inc 1 , same 'a'  'b' , pair 1  True , isJust(Just ()) , shown True );
  print(length [holeOperand, holeNamed, holeCalled]  + length [holeArgument]);
  print (
    applyAll length  [1, 2]  "abc" ,
    twice id  (1, True) ,
    runNat(Nat(take 1))  [(1 ::Int), 2]
  );
  print (useIds ids , withShow show , deep (\f -> f 3),(nested 'q'  ()  ::Char));
  print (
    sameType (1 ::Int)  2 ,
    (conv 'c'  ::Char),
    conv2 41 ,
    fam 0  True ,
    het 'a'  'a' ,
    cast Refl  'z'
  );
  print (case  (MkT 3 ) of { MkT n -> n + 1 }, case(MkU True ) of { MkU b -> not b});
  print (read @Int "42", show @(Maybe Int)(Just 1) , read @[Int]"[1,2]" , sizeOf @Bool );
  print (
    natVal(Proxy @3),
    symbolVal(Proxy @"hi"),
    either @String @Int @Int length (+ 1) (Right 2),
    maybe @_ @Int 0(+ 1) (Just 2)
  );
  print (
    showSome(Some 'c') ,
    fromJ(Just 3)  + fromJ Nothing ,
    map @Int @Int (* 2)[1, 2] ,
    (+) @Int 1 2
  );
  print (fromIntegral @Int @Double 3,length @[] @Int [],Left @Int @() 1,pure @Maybe 'x');
  print (locals  , scoped [(1 ::Int), 22] )
}
}
