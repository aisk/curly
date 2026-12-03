{-# LINE 1 "Types.curly" #-}
{-# LANGUAGE DerivingStrategies, EmptyCase, EmptyDataDecls, ExistentialQuantification, ExplicitForAll, KindSignatures, LambdaCase, LexicalNegation, NamedFieldPuns, OverloadedRecordDot, RecordWildCards, TypeOperators #-}{-# COLUMN 1 #-}{-| Data declarations, records, classes and instances.

    A block doc comment with a { - nested comment opener - } in it.
-}
module Main (main) where {

import Data.Kind (Type);
import Data.List (intercalate);

-- | A sum type.
data Shape
  = Circle Double             -- ^ radius
  | Rect Double  Double       -- ^ width, height
  | Unit
  deriving (Show, Eq);

data Pair a  b  = Pair a  b  deriving (Show);

data Person = Person {
  name::String,
  age::{-# COLUMN 8 #-}!Int,
  x, y::Double
} deriving (Show, Eq);

-- | Record shorthand: the constructor has the name of the type.
data Stats ={-# COLUMN 6 #-}Stats { steps::Int, maxDepth::Int }
  deriving (Show);

newtype Age ={-# COLUMN 9 #-}Age { unAge::Int };
newtype Wrapper a  = Wrapper a
  deriving newtype (Show, Eq, Ord);

data Strict = Strict !Int  {-# UNPACK #-} !Double  deriving (Show);
data Complex = !Double :+ !Double deriving (Show);
data Void;
data Proxy(a::k) = Proxy;
data Some = forall a. Show a  => Some a;
data Tagged(f::Type -> Type) a  = Tagged(f a);

type Name = String;
type Table v  = [(Name, v)];
type f ~> g = forall x. f x  -> g x;

class Describe a where {
  describe ::a -> String;
     describe _  = "thing";

  describeAll ::[a] -> String;
     describeAll xs  = intercalate ", " (map describe  xs)
};

instance Describe Shape where {
     describe(Circle r)  = "circle " ++ show r;
     describe(Rect w  h)  = "rect " ++ show w  ++ "x" ++ show h;
     describe Unit  = "unit"
};

instance Describe Bool;

instance Describe a  => Describe(Maybe a) where {
     describe m  = case  (m) of {
    Just v  -> "just " ++ describe v;
    Nothing -> "nothing"
  }
};

instance Show Some where {
     showsPrec d (Some v)  = showParen(d > 10)(showString "Some "  . showsPrec 11  v)
};

   area :: Shape ->Double;{-# COLUMN 4 #-}area s                 = case  (s) of {
  Circle r  -> 3 * r * r;
  Rect w  h  -> w * h;
  Unit -> 1
};

   older :: Person ->Person;{-# COLUMN 4 #-}older p                  =      p{ age = p.age + 1 };

   moved :: Person ->   Double ->Person;{-# COLUMN 4 #-}moved p          dx                  = (    older p){ x = p.x + dx, y = p.y };

   birthday ::  [Person] ->[Int];{-# COLUMN 4 #-}birthday ps                   = map (.age) (map older  ps);

   punned ::    String ->    Int ->Person;{-# COLUMN 4 #-}punned name          age               = Person { name, age, x = 0, y = 0 };

wild ::Person -> String;
   wild Person { name, .. }  = name ++ " " ++ show age  ++ " " ++ show(x + y);

   headOr :: forall{-# COLUMN 11 #-}a.      a ->   Table a -> a;{-# COLUMN 4 #-}headOr    def     xs               = case  (xs) of {
  [] -> def;
  (_, v) :  _ -> v
};

   nat :: Maybe ~> [];{-# COLUMN 4 #-}nat                = \case {
  Just v  -> [v];
  Nothing -> []
};

   chain :: Person ->Int;{-# COLUMN 4 #-}chain p               =
 (older(older p)
   ).age;

   proxyName :: forall ({-# COLUMN 14 #-}a::Type).    Proxy a -> Name;{-# COLUMN 4 #-}proxyName          _p                  = "proxy";

strictSum ::Strict -> Complex -> Double;
   strictSum(Strict a  b) (re :+ im) = fromIntegral a  + b + re + im;

   absurd :: forall{-# COLUMN 11 #-}a.    Void ->a;{-# COLUMN 4 #-}absurd    v           = case  (v) of {{-# COLUMN 39 #-}};

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  let{p = Person { name = "ann", age = 30, x = 1, y = 2 } };
  print(map area  [Circle 1 , Rect 2  3 , Unit]);
  putStrLn(describeAll [Circle 1 , Unit]);
  putStrLn(describe(Just True)  ++ "; " ++ describe (Nothing ::Maybe Shape ));
  print(older p);
  print(moved p  0.5);
  print(birthday [p, punned "bob"  4 ]);
  putStrLn(wild p);
  print Stats { steps = 1, maxDepth = 2 };
  print (unAge(Age 3) , Wrapper (4 ::Int) , Pair 'a'  "b" );
  print(headOr (0 ::Int)  [("a", 1)]);
  print(nat  (Just 'c'));
  print(chain p);
  putStrLn(proxyName (Proxy ::Proxy Int ));
  print(strictSum(Strict 1  2) (3 :+ 4));
  print [Some (1 ::Int) , Some "s" ];
  let{Tagged t  = Tagged(Just Unit) };
  print(fmap absurd  ([] ::[Void])  ++ [t])
}
}
