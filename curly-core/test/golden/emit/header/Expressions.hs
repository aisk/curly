{-# LINE 1 "Expressions.curly" #-}
{-# LANGUAGE LambdaCase, LexicalNegation, MultiWayIf, TupleSections, TypeApplications #-}-- | Expressions: calls, placeholders, lambdas, blocks, operators.
module Main (main) where {

import Data.Function ((&));
import Data.List (sortBy);
import qualified Data.Map.Strict as M;
import Data.Ord (comparing);

infixl 6 <+>;

-- | An operator defined with `fn`.
(<+>) :: Int -> Int -> Int; (<+>) a b = a + b; add3 :: Int -> Int -> Int -> Int;

   add3 a       b       c            = a + b + c;

-- | Curried application and partial application.
calls :: [Int]; calls = [
  add3 1  2  3 ,
  add3 1  2  3 ,
  add3 1  2  3 ,
  map(add3 1  2)  [3]  !! 0,
  (add3) 1  2  3
];

-- | Placeholders: one lambda parameter per `_`, left to right.
placeholders :: [Int]; placeholders =
  map (\__arg1 -> add3 __arg1 10 100) [1, 2]
    ++ zipWith (\__arg2 __arg3 -> add3 __arg2 0 __arg3) [1, 2] [3, 4]
    ++ [(\__arg4 -> foldr __arg4 0 [1, 2, 3]) (+)]; lambdas :: [Int];

   lambdas          = [
  (\x-> x + 1) 1 ,
  (\x  y  -> x * y) 2  3 ,
  (\(a, b)  -> a - b) (5, 3) ,
  (\(x :: Int) -> x) 7,
  (      9),
  (\(cases) -> cases + 1) 1,
  foldl(\acc  x  -> acc + x) 0  [1, 2, 3]
];

-- | A pure block is `let ... in`.
pureBlock :: Int -> Int; pureBlock x = (
  let{a = g x;
     g y  = y + b;
      b = 1 } in
  a * 2
); negation :: Int -> [Int];

   negation x              = [-x, 1 - -x, -(abs x),negate x  - 1, (minus 1 ) x , (x -) 1 , -(x + 1)]
  where {    minus n  = (\m-> m - n) }; sections :: [Int];

   sections          = [(+ 1) 1 , (2 *) 3 , (`div` 2) 9 , (10 `div`) 3 , (-1 +) 1 , (<+> 1) 1 ]; conses :: [Int] -> [Int];

   conses xs                = 0 :  1 :  xs; match :: Int -> Int;

   match   fn              = (fn  ) + 1; escaped :: Int;
   escaped        = (match  ) 1  + (match  ) 2; ifs :: Int -> String;

   ifs n               =
  if (n < 0) then "neg" else if (n == 0) then "zero" else "pos"; multi :: Int -> String;

   multi n               = if {
  | n < 0 -> "neg"
  | n == 0 -> "zero"
  | let{m = n * 2 }, m > 10 -> "big"
  | otherwise -> "small"
}; matches :: Maybe Int -> Int;

   matches m                   = case  (m) of {
  Just n  | n > 0 -> n
          | otherwise -> 0;
  Nothing -> def
    where {     def = -1 }
}; lambdaCase :: Maybe Int -> Int;

   lambdaCase                      = \case {
  Just x  -> x;
  Nothing -> 0
}; lambdaCases :: Int -> Int -> Int;

   lambdaCases                      = \cases {
   0  _  -> 0;
   n  m  -> n + m
}; comprehension :: [Int] -> [Int];

   comprehension xs                = [y |     x <- xs, even x , let{y = x * x }]; ranges :: [Int];

   ranges          = [1 .. 3] ++ [1, 3 .. 7] ++ take 2  [5 ..]; tuples :: [(Int, Int)];

   tuples                 = [(1, 2), (, 2) 3 , (4,) 5 ]; typed :: Int;

   typed        = (3 ::Int) + read @Int "4" + fromIntegral(maxBound @Word- maxBound); pipeline :: [Int] -> [Int];

   pipeline xs                =
  xs & filter even  & map (* 2)  & sortBy(comparing negate); composed :: Int -> Int;

   composed               = (+ 1) . (* 2) . negate; guards :: Int -> Int;

   guards n
  | n > 100 = 100
  | let{half = n `div` 2 }, half > 10 = half
  |     Just v  <- M.lookup n  table  = v
  | otherwise = n
  where {
        table = M.fromList [(1, 10), (2, 20)]
  }; main :: IO ();

   main       = do{
  print calls;
  print placeholders;
  print lambdas;
  print(pureBlock 3);
  print(negation 5);
  print sections;
  print(conses [2]);
  print escaped;
  mapM_ (\n -> putStrLn (ifs n ++ " " ++ multi n))[-1, 0, 3, 8];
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
