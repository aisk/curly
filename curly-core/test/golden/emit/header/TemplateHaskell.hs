{-# LINE 1 "TemplateHaskell.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# LANGUAGE TemplateHaskell #-}
{-| Template Haskell: splices, quotation brackets and name quotes. -}
module Main (main) where {

import Gen (describe, mkConst, power);

data Colour = Red | Green deriving Show;

-- | A declaration splice.
$(mkConst "seven"  7 );

-- | The declarations of a quotation are curly declarations.
$([d| { double :: Int -> Int;
     double n            = n * 2; limit :: Int;
      limit      = 10 }
|]); cube :: Int -> Int;

   cube x            = $(power 3 ) x;

-- | Name quotes: a function, a constructor, a type, an operator.
names :: [String]; names = [
  $(describe 'cube ),
  $(describe 'Red ),
  $(describe ''Colour ),
  $(describe '(+) )
];

-- | A type from a quotation, and a typed splice of a typed quotation.
small :: $([t| Maybe Int |]); small = Just $$([|| 40 + 2 ||]); isZero :: Int -> Bool;

   isZero n             = case  (n) of {
  $([p| 0 |]) -> True;
  _ -> False
}; main :: IO ();

   main           = do {
  print seven;
  print(double limit);
  print(cube 3);
  print names;
  print small;
  print(map isZero  [0, 1]);
  print $([| map (\x -> x + 1) [1, 2, (3 :: Int)] |]);
  print $([e| (Green, if (cube 2  > 7) then "big" else "small") |])
}
}
