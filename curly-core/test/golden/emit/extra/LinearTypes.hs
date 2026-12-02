{-# LINE 1 "LinearTypes.curly" #-}
{-# LANGUAGE ExplicitForAll, GADTSyntax, LexicalNegation #-}{-# COLUMN 1 #-}{-# LANGUAGE LinearTypes, GADTs #-}
{-| Linear arrows in signatures, parameters and constructors. -}
module Main (main) where {

swapL ::(a, b) %1 -> (b, a);
   swapL (x, y)  = (y, x);

-- | A linear function as a parameter.
   applyL :: forall{-# COLUMN 11 #-}a  b.   (a %1 -> b) -> a ->b;{-# COLUMN 4 #-}applyL       f             x        = f x;

-- | Multiplicity polymorphism.
compose ::(b %m -> c) -> (a %m -> b) -> a %m -> c;
   compose f  g  = \{-# COLUMN 20 #-}x -> f(g x);

data Box a  where {
  Box ::a %1 -> Box a;
  Plain ::a -> Box a
};

unbox ::Box a  %1 -> a;
   unbox(Box x)  = x;
   unbox(Plain x)  = x;

-- | `%` with whitespace on both sides is an ordinary operator.
   (%) :: Int ->  Int ->Int;{-# COLUMN 4 #-}(%) a       b            = a `mod` b;

   main :: IO ();{-# COLUMN 4 #-}main           = do {
  print(swapL ((1 ::Int), "one"));
  print(applyL swapL  ('a', True));
  print(compose swapL  swapL  ((2 ::Int), 'b'));
  print(unbox(Box "boxed")  ++ unbox(Plain "!"));
  print(17 % 5)
}
}
