{-# LINE 1 "Expressions.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}-- | Expressions: calls, lambdas, blocks, matches, records.
module Main (Main.main) where {

import Data.Function ( (&));
import Data.List ( sortOn);
import qualified Data.Map.Strict as M;

infixl 6 <+>;

-- | An operator defined with `fn`.
(<+>) :: Int -> Int -> Int; (<+>) a b = a + b; add3 :: Int -> Int -> Int -> Int;

   add3 a       b       c            = a + b + c;

-- | Curried application and partial application.
calls :: [Int]; calls = [
  add3 1  2  3 ,

  add3 1  2  3 ,
  map(add3 1  2)  [3]  !! 0,
  (add3) 1  2  3
]; lambdas :: [Int];

   lambdas          = [
  (\x ->x + 1) 1 ,
  (\x  y ->  x * y) 2  3 ,
  (\(a, b) ->  a - b) (5, 3) ,
  (\(x :: Int) -> x) 7,
  (\(cases) -> cases + 1) 1,
  foldl(\acc  x ->  acc + x) 0  [1, 2, 3]
];

-- | A pure block is `let ... in`.
pureBlock :: Int -> Int; pureBlock x =
(let {a = g x;
     g y  = y + b;
      b = 1 } in
  a * 2
); match :: Int -> Int;

   match   fn              = fn   + 1; escaped :: Int;
   escaped        = match   1  + match   2; ifs :: Int -> String;

   ifs n               =
  if (n < 0) then "neg" else if (n == 0) then "zero" else "pos"; patternIf :: Maybe Int -> Int;

   patternIf m                   = case () of { _ |
          Just n <- m, n > 1 -> n; _ -> case () of { _ | Just n <- m -> n - 100; _ -> 0 } }; matches :: Maybe Int -> Int;

   matches m                   = case  (m) of {
  Just n |
      n > 10, even n ->  n |
          Just v <- M.lookup n  table ->  v |
      otherwise -> 0;
  Nothing ->
  (let {def = 1 } in
    -def
  )
}; table :: M.Map Int Int;
    table                  = M.fromList [(1, 10), (2, 20)]; several :: Int -> Maybe Int -> Int;

   several x       y                   = case  (x, y) of {
  (0, _) -> 0;
  (_, Nothing) -> 0;
  (n, whole@(Just m))-> n + m + length whole
}; lists :: [Int] -> Int;

   lists xs              = case  (xs) of {
  [] -> 0;
  [x] -> x;
  (x :y :   rest) -> x * y + lists rest
}; function :: Maybe Int -> Int;

   function                      = \case {
  Just x  -> x;
  Nothing -> 0
}; comprehension :: [Int] -> [Int];

   comprehension xs                = [y |     x <- xs, even x, let {y = x * x }];

data P = P           { x::Int, y::Int, inner::Maybe P  } deriving stock (Show); records :: [P];

   records =
(let {x = 1;
      p = P { x, y = 2, inner = Nothing } } in
  [p,      p {x = p.y + 1 },      p {y = 5, inner = Just p } ]
); sumP :: P -> Int;
   sumP p          = case  (p) of { P { x, y = 2 } -> x; P { x = a, y = b } -> a + b }; typed :: Int;

   typed        = (3 ::Int) + read @Int "4"  + fromIntegral(maxBound @Word - maxBound); pipeline :: [Int] -> [Int];

   pipeline xs                =
  xs & filter even  & map (\x -> x * 2) & sortOn negate; composed :: Int -> Int;

   composed               = (\x ->x + 1) . (\x ->x * 2) . negate; main :: IO ();

   main = do {
  print (calls  , lambdas  , pureBlock 3 , escaped  );
  print(map ifs  [-1, 0, 3]);
  print(map patternIf  [Just 5 , Just 1 , Nothing]);
  print(map matches  [Just 12 , Just 1 , Just(-3), Nothing]);
  print (several 0 (Just 1) , several 2 (Just 3) , several 2  Nothing );
  print (((0 ::Int) :   [1, 2]), lists [2, 3, 4] );
  print(map function    [Just 1 , Nothing]);
  print(comprehension [1, 2, 3, 4]);
  print (records  , map sumP  records   );
  print (typed  , pipeline [3, 1, 4, 1, 5, 9, 2, 6] );
  print(composed   5);
  print(1 <+> 2 <+> 3)
}
}
