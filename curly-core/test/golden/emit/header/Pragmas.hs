{-# LINE 1 "Pragmas.curly" #-}
{-# LANGUAGE EmptyCase, EmptyDataDecls, ExplicitForAll, LambdaCase, LexicalNegation, ParallelListComp, TypeOperators #-}

{-# LANGUAGE PatternSynonyms #-}
module Main (main) where {

import Data.Map (Map);
import qualified Data.Map as Map;

{-# NOINLINE [1] double #-};
{-# SPECIALIZE double ::Int -> Int, Double -> Double #-}; double :: forall a. Num a => a -> a;
   double    x                     = x + x;

{-# SPECIALISE INLINE [~1] lookupOr ::Map Int  a  -> Int -> a -> a #-}; lookupOr :: forall k a. Ord k => Map k a -> k -> a -> a;
   lookupOr       m             key     def                     =
  Map.findWithDefault def  key  m;

{-# NOINLINE [1] pairUp #-};
{-# SPECIALIZE
      pairUp ::Maybe Int
            -> [Maybe Int ]
            -> [(Maybe Int , Maybe Int )] #-}; pairUp :: forall a. Eq a => a -> [a] -> [(a, a)];
   pairUp    x     ys                             = [(x, y) |     y <- ys, y /= x];

{-# RULES
"double/double" [2] forall (x ::Int). double(double x)  = 4 * x;
"double/zero"
  forall.
    double (0 ::Double)  = 0
  #-};

{-# RULES "pairUp/nil" forall (x ::Bool). pairUp x  []  = []; #-};

{-# ANN double(Just "an annotation") #-};
{-# ANN module "module annotation" #-};

data Shape = Circle Int  | Square Int;
{-# ANN type Shape ((1 ::Int), "shape") #-};

    
pattern Round :: Int -> Shape
;{-# COLUMN 1 #-}pattern Round r = Circle r
;{-# COLUMN 1 #-}pattern Boxy :: Int -> Shape
;{-# COLUMN 1 #-}pattern Boxy s = Square s
;
{-# COMPLETE Round, Boxy ::Shape #-}; size :: Shape -> Int;

   size s              = case  (s) of {
  Round r  -> r;
  Boxy w  -> w
};

class Sized a where {
  measure ::a -> Int
};

instance Sized [a] where {
  {-# SPECIALIZE instance Sized [Shape]  #-};
     measure xs  = length xs
}; rec :: Int -> Int;


   rec   x            = x + 1; mdo :: Int -> Int;
   mdo   x            = (rec  ) x  * 2; proc :: Int -> Int;
   proc x            = (mdo  ) x  - 1; pick :: forall a b. a `Either` b -> (a -> Int) -> Int;

   pick       e                f                 = case  (e) of {
  Left x  -> f x;
  Right _  -> 0
}; same :: forall a b. a ~ b => a -> b -> a;

   same       x     _y                    = x;

data Empty; absurd :: forall a. Empty -> a;

   absurd    e            = (\case { }) e; zipped :: [Int] -> [Int] -> [Int];

   zipped xs         ys                = [x * y |     x <- xs |     y <- ys]; main :: IO ();

   main       = do{
  print (double (21 ::Int) , double (1.5 ::Double) );
  print(lookupOr(Map.fromList [((1 ::Int), True)])  2  False);
  print(pairUp(Just (1 ::Int))  [Nothing, Just 1 , Just 2 ]);
  print (size(Circle 3)  + size(Square 4) , measure [Circle 1 ] );
  print (proc 5 , pick (Left 2  ::Either Int  Bool )  double );
  print (same 'a'  'b' , zipped [1, 2, 3]  [10, 20] );
  let{_unused = (absurd ::Empty -> Int) };
  pure ()
}
}
