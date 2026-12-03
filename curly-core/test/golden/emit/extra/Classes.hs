{-# LINE 1 "Classes.curly" #-}
{-# LANGUAGE DefaultSignatures, DerivingStrategies, DerivingVia, ExplicitForAll, InstanceSigs, KindSignatures, LexicalNegation, StandaloneDeriving #-}{-# COLUMN 1 #-}{-# LANGUAGE MultiParamTypeClasses, FunctionalDependencies, FlexibleInstances, FlexibleContexts, DeriveAnyClass, DeriveGeneric, GeneralizedNewtypeDeriving, QuantifiedConstraints, UndecidableInstances #-}
{-| Class bodies, instance bodies and standalone deriving. -}
module Main (main) where {

import Data.Kind (Type);
import Data.Monoid (Sum(..));
import GHC.Generics (Generic);

-- | A multi-parameter class with functional dependencies.
class Convert a  b  | a -> b where {
  convert ::a -> b
};

instance Convert Int  String where {
     convert n  = show n
};

instance Convert Bool  Int where {
  convert ::Bool -> Int;
     convert b  = if (b) then{-# COLUMN 26 #-}1 else 0
};

class Monad m  => MonadCounter s  m  | m -> s, s -> m where {
  tick ::m s
};

newtype Counter a  = Counter(Int -> (a, Int));

instance Functor Counter where {
     fmap f (Counter g)  = Counter(\n  -> case  (g n ) of {{-# COLUMN 58 #-}(a, n') -> (f a , n') })
};
instance Applicative Counter where {
     pure a  = Counter(\n  -> (a, n));
     (<*>)(Counter f) (Counter g)  = Counter(\n  -> case  (f n ) of {
    (h, n') -> case  (g n' ) of {{-# COLUMN 32 #-}(a, n'') -> (h a , n'') }
  })
};
instance Monad Counter where {
     (>>=)(Counter g)  f  = Counter
   (\n  -> case  (g n ) of {{-# COLUMN 27 #-}(a, n') -> case  (f a ) of {{-# COLUMN 53 #-}Counter h  -> h n'  } })

};
instance MonadCounter Int  Counter where {
      tick = Counter(\n  -> (n, n + 1))
};

   runCounter ::          Counter a -> a;{-# COLUMN 4 #-}runCounter(Counter g)                 = fst(g 0);

   threeTicks :: Counter [Int];{-# COLUMN 4 #-}threeTicks               = do{
      a <- tick;
      b <- tick;
      c <- tick;
  pure [a, b, c]
};

-- | Default signatures and a MINIMAL pragma.
class Describe a where {
  describe ::a -> String;
  default describe ::Show a  => a -> String;
     describe x  = "<" ++ show x  ++ ">";

  name, label ::a -> String;
     name _  = "thing";
     label x  = name x  ++ ":" ++ describe x;
  {-# MINIMAL #-}
};

instance Describe Int;
instance Describe Bool where {
     describe b  = if (b) then{-# COLUMN 27 #-}"yes" else "no";
     name _  = "flag"
};

-- | A quantified constraint in a context.
data Rose f  a  = Rose a (f(Rose f  a));

instance (Show a , forall b. Show b  => Show(f b) ) => Show(Rose f  a) where {
  showsPrec ::Int -> Rose f  a  -> ShowS;
     showsPrec d (Rose a  rs)  = showParen
   (d > 10)
   (showString "Rose "  . showsPrec 11  a  . showString " "  . showsPrec 11  rs)

};

-- | Standalone deriving, with every strategy.
data Box a  = Box a;
data Color = Red | Green;
newtype Age = Age Int;
newtype Score = Score Int;
data Point = Point Int  Int  deriving (Generic);
data Phantom(t::Type -> Type) = Phantom;

deriving instance Show Color;
deriving instance Eq a  => Eq(Box a);
deriving          stock instance{-# COLUMN 25 #-}Show a  => Show(Box a);
deriving          stock instance{-# COLUMN 25 #-}Eq Color;
deriving          newtype instance{-# COLUMN 27 #-}Num Age;
deriving          newtype instance{-# COLUMN 27 #-}Show Age;
deriving          via(Sum Int) instance{-# COLUMN 32 #-}Semigroup Score;
deriving          via (Sum Int ) instance{-# COLUMN 34 #-}Monoid Score;
deriving          stock instance{-# COLUMN 25 #-}Show Score;
deriving          anyclass instance{-# COLUMN 28 #-}Describe Color;
deriving          stock instance{-# COLUMN 25 #-}Show Point;
deriving          stock instance{-# COLUMN 25 #-}{-# OVERLAPPABLE #-} forall t. Show(Phantom t);

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  putStrLn(convert (42 ::Int));
  print(convert True  + 1);
  print(runCounter threeTicks);
  putStrLn(label (7 ::Int));
  putStrLn(label True);
  print(Rose (1 ::Int)  [Rose 2  [] ]);
  print (Box 'b' , Box 1  == Box (1 ::Int) , Red, Red == Green);
  print (Age 1  + 2, Score 3  <> Score 4  <> mempty);
  putStrLn(describe Green);
  print (Point 1  2 , (Phantom ::Phantom Maybe ))
}
}
