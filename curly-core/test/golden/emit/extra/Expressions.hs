{-# LINE 1 "Expressions.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# COLUMN 1 #-}-- | Expressions: calls, lambdas, blocks, matches, records.
module Main (Main.main) where {

import Data.Function ( (&));
import Data.List ( sortOn);
import qualified{-# COLUMN 8 #-}Data.Map.Strict as M;

infixl 6 <+>;

-- | An operator defined with `fn`.
   (<+>) :: Int ->  Int ->Int;{-# COLUMN 4 #-}(<+>) a       b            = a + b;

   add3 :: Int ->  Int ->  Int ->Int;{-# COLUMN 4 #-}add3 a       b       c            = a + b + c;

-- | Curried application and partial application.
    calls ::{-# COLUMN 12 #-}[Int];{-# COLUMN 5 #-}calls        = [
  add3 1  2  3 ,

  add3 1  2  3 ,
  map(add3 1  2)  [3]  !! 0,
  (add3) 1  2  3
];

    lambdas ::{-# COLUMN 14 #-}[Int];{-# COLUMN 5 #-}lambdas        = [
  (\{-# COLUMN 4 #-}x -> x + 1) 1 ,
  (\x  y ->  x * y) 2  3 ,
  (\(a, b) ->  a - b) (5, 3) ,
  (\({-# COLUMN 5 #-}x::Int) -> x) 7 ,
  (\({-# COLUMN 4 #-}cases) ->cases + 1) 1 ,
  foldl(\acc  x ->  acc + x) 0  [1, 2, 3]
];

-- | A pure block is `let ... in`.
   pureBlock :: Int ->Int;{-# COLUMN 4 #-}pureBlock x =
(let {b = 1;
      a = g x;
     g y  = y + b } in
  a * 2
);

   match ::      Int ->Int;{-# COLUMN 4 #-}match   fn              = fn   + 1;
    escaped ::{-# COLUMN 14 #-}Int;{-# COLUMN 5 #-}escaped      = match   1  + match   2;

   ifs :: Int ->String;{-# COLUMN 4 #-}ifs n               =
  if (n < 0) then{-# COLUMN 14 #-}"neg" else if (n == 0) then{-# COLUMN 37 #-}"zero" else "pos";

   patternIf :: Maybe Int -> Int;{-# COLUMN 4 #-}patternIf m                   = case () of { _ |
          Just n <- m, n > 1 ->{-# COLUMN 31 #-}n; _ -> case () of { _ |{-# COLUMN 46 #-}Just n <- m ->{-# COLUMN 59 #-}n - 100; _ ->0 } };

   matches :: Maybe Int -> Int;{-# COLUMN 4 #-}matches m                   = case  (m) of {
  Just n |
      n > 10, even n ->  n |
          Just v <- M.lookup n  table ->  v |
      otherwise -> 0;
  Nothing ->
  (let {def = 1 } in
    -def
  )
};
    table ::{-# COLUMN 12 #-}M.Map Int  Int;{-# COLUMN 5 #-}table                  = M.fromList [(1, 10), (2, 20)];

   several :: Int ->  Maybe Int -> Int;{-# COLUMN 4 #-}several x       y                   = case  (x, y) of {
  (0, _) -> 0;
  (_, Nothing) -> 0;
  (n, whole@({-# COLUMN 13 #-}Just m)) -> n + m + length whole
};

   lists ::  [Int] ->Int;{-# COLUMN 4 #-}lists xs              = case  (xs) of {
  [] -> 0;
  [x] -> x;
  (x :y :   rest) -> x * y + lists rest
};

    function ::{-# COLUMN 15 #-}Maybe Int  -> Int;{-# COLUMN 5 #-}function                    = \case {
  Just x  -> x;
  Nothing -> 0
};

   comprehension ::  [Int] ->[Int];{-# COLUMN 4 #-}comprehension xs                = [y |     x <- xs, even x, let {y = x * x }{-# COLUMN 78 #-}];

data P ={-# COLUMN 6 #-}P               { x::Int, y::Int, inner::Maybe P  } deriving stock ({-# COLUMN 17 #-}Show);

    records ::{-# COLUMN 14 #-}[P];{-# COLUMN 5 #-}records      =
(let {x = 1;
      p = P { x, y = 2, inner = Nothing } } in
  [p,      p {x = p.y + 1 },      p {y = 5, inner = Just p } ]
);
   sumP :: P ->Int;{-# COLUMN 4 #-}sumP p          = case  (p) of {{-# COLUMN 34 #-}P { x, y = 2 } -> x; P { x = a, y = b } -> a + b };

    typed ::{-# COLUMN 12 #-}Int;{-# COLUMN 5 #-}typed      = (3 ::Int) + read{-# COLUMN 34 #-}@({-# COLUMN 35 #-}Int) "4"  + fromIntegral(maxBound{-# COLUMN 68 #-}@({-# COLUMN 69 #-}Word) - maxBound);

   pipeline ::  [Int] ->[Int];{-# COLUMN 4 #-}pipeline xs                =
  xs & filter even  & map (\{-# COLUMN 27 #-}x -> x * 2) & sortOn negate;

    composed ::{-# COLUMN 15 #-}Int -> Int;{-# COLUMN 5 #-}composed             = (\{-# COLUMN 29 #-}x -> x + 1) . (\{-# COLUMN 44 #-}x -> x * 2) . negate;

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
  print (calls, lambdas, pureBlock 3 , escaped);
  print(map ifs  [-1, 0, 3]);
  print(map patternIf  [Just 5 , Just 1 , Nothing]);
  print(map matches  [Just 12 , Just 1 , Just(-3), Nothing]);
  print (several 0 (Just 1) , several 2 (Just 3) , several 2  Nothing );
  print (((0 ::Int) :   [1, 2]), lists [2, 3, 4] );
  print(map function  [Just 1 , Nothing]);
  print(comprehension [1, 2, 3, 4]);
  print (records, map sumP  records );
  print (typed, pipeline [3, 1, 4, 1, 5, 9, 2, 6] );
  print(composed 5);
  print(1 <+> 2 <+> 3)
}
}
