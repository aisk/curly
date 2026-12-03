{-# LINE 1 "Expressions.curly" #-}
{-# LANGUAGE LambdaCase, LexicalNegation, MultiWayIf, TupleSections, TypeApplications #-}{-# COLUMN 1 #-}-- | Expressions: calls, placeholders, lambdas, blocks, operators.
module Main (main) where {

import Data.Function ((&));
import Data.List (sortBy);
import qualified Data.Map.Strict as M;
import Data.Ord (comparing);

infixl 6 <+>;

-- | An operator defined with `fn`.
   (<+>) :: Int ->  Int ->Int;{-# COLUMN 4 #-}(<+>) a       b            = a + b;

   add3 :: Int ->  Int ->  Int ->Int;{-# COLUMN 4 #-}add3 a       b       c            = a + b + c;

-- | Curried application and partial application.
   calls :: [Int];{-# COLUMN 4 #-}calls          = [
  add3 1  2  3 ,
  add3 1  2  3 ,
  add3 1  2  3 ,
  map(add3 1  2)  [3]  !! 0,
  (add3) 1  2  3
];

-- | Placeholders: one lambda parameter per `_`, left to right.
   placeholders :: [Int];{-# COLUMN 4 #-}placeholders          =
  map (\__arg1 ->{-# COLUMN 7 #-}add3 __arg1{-# COLUMN 15 #-}10  100)  [1, 2]
    ++ zipWith (\__arg2 __arg3 ->{-# COLUMN 16 #-}add3 __arg2{-# COLUMN 24 #-}0  __arg3){-# COLUMN 31 #-}[1, 2]  [3, 4]
    ++ [(\__arg4 ->{-# COLUMN 9 #-}foldr __arg4{-# COLUMN 18 #-}0  [1, 2, 3]) (+) ];

   lambdas :: [Int];{-# COLUMN 4 #-}lambdas          = [
  (\{-# COLUMN 4 #-}x -> x + 1) 1 ,
  (\x  y  -> x * y) 2  3 ,
  (\(a, b)  -> a - b) (5, 3) ,
  (\({-# COLUMN 5 #-}x::Int) -> x) 7 ,
  (      9),
  (\({-# COLUMN 4 #-}cases)-> cases + 1) 1 ,
  foldl(\acc  x  -> acc + x) 0  [1, 2, 3]
];

-- | A pure block is `let ... in`.
   pureBlock :: Int ->Int;{-# COLUMN 4 #-}pureBlock x           =(
  let{a = g x;
     g y  = y + b;
      b = 1 } in
  a * 2
);

   negation :: Int ->[Int];{-# COLUMN 4 #-}negation x              = [-x, 1 - -x, -({-# COLUMN 44 #-}abs x), negate x  - 1, (minus 1 ) x , (x -) 1 , -(x + 1)]
  where {    minus n  = (\{-# COLUMN 26 #-}m -> m - n) };

   sections :: [Int];{-# COLUMN 4 #-}sections          = [(+ 1) 1 , (2 *) 3 , (`div` 2) 9 , (10 `div`) 3 , (-1 +) 1 , (<+> 1) 1 ];

   conses ::  [Int] ->[Int];{-# COLUMN 4 #-}conses xs                = 0 :  1 :  xs;

   match ::      Int ->Int;{-# COLUMN 4 #-}match   fn              = (fn  ) + 1;
   escaped :: Int;{-# COLUMN 4 #-}escaped        = (match  ) 1  + (match  ) 2;

   ifs :: Int ->String;{-# COLUMN 4 #-}ifs n               =
  if (n < 0) then{-# COLUMN 14 #-}"neg" else if (n == 0) then{-# COLUMN 37 #-}"zero" else "pos";

   multi :: Int ->String;{-# COLUMN 4 #-}multi n               = if {
  | n < 0 -> "neg"
  | n == 0 -> "zero"
  | let{m = n * 2 }{-# COLUMN 18 #-}, m > 10 -> "big"
  | otherwise -> "small"
};

   matches :: Maybe Int -> Int;{-# COLUMN 4 #-}matches m                   = case  (m) of {
  Just n  | n > 0 -> n
          | otherwise -> 0;
  Nothing -> def
    where {     def = -1 }
};

   lambdaCase :: Maybe Int  -> Int;{-# COLUMN 4 #-}lambdaCase                      = \case {
  Just x  -> x;
  Nothing -> 0
};

   lambdaCases :: Int -> Int -> Int;{-# COLUMN 4 #-}lambdaCases                      = \cases {
   0  _  -> 0;
   n  m  -> n + m
};

   comprehension ::  [Int] ->[Int];{-# COLUMN 4 #-}comprehension xs                = [y |     x <- xs, even x , let{y = x * x }{-# COLUMN 78 #-}];

   ranges :: [Int];{-# COLUMN 4 #-}ranges          = [1 .. 3] ++ [1, 3 .. 7] ++ take 2  [5 ..];

   tuples :: [(Int, Int)];{-# COLUMN 4 #-}tuples                 = [(1, 2), (, 2) 3 , (4,) 5 ];

   typed :: Int;{-# COLUMN 4 #-}typed        = (3 ::Int) + read{-# COLUMN 35 #-}@Int "4"  + fromIntegral(maxBound{-# COLUMN 68 #-}@Word - maxBound);

   pipeline ::  [Int] ->[Int];{-# COLUMN 4 #-}pipeline xs                =
  xs & filter even  & map (* 2)  & sortBy(comparing negate);

   composed :: Int -> Int;{-# COLUMN 4 #-}composed               = (+ 1) . (* 2) . negate;

   guards :: Int ->Int;{-# COLUMN 4 #-}guards n
  | n > 100 = 100
  | let{half = n `div` 2 }{-# COLUMN 25 #-}, half > 10 = half
  |     Just v  <- M.lookup n  table  = v
  | otherwise = n
  where {
        table = M.fromList [(1, 10), (2, 20)]
  };

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print calls;
  print placeholders;
  print lambdas;
  print(pureBlock 3);
  print(negation 5);
  print sections;
  print(conses [2]);
  print escaped;
  mapM_ (\{-# COLUMN 9 #-}n -> putStrLn(ifs n  ++ " " ++ multi n))  [-1, 0, 3, 8];
  print(map matches  [Just 3 , Just(-3), Nothing]);
  print(map lambdaCase    [Just 1 , Nothing]);
  print(lambdaCases   0  5  + lambdaCases   2  5);
  print(comprehension [1, 2, 3, 4]);
  print ranges;
  print tuples;
  print typed;
  print(pipeline [3, 1, 4, 1, 5, 9, 2, 6]);
  print(composed   5);
  print(map guards  [200, 30, 2, 5]);
  print(1 <+> 2 <+> 3)
}
}
