{-# LINE 1 "MagicHash.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums #-}
{-| Unboxed values: names and literals with a hash, unboxed tuples and sums. -}
module Main (main) where {

import GHC.Exts (Char(C#), Double(D#), Int(I#), Int#, ord#, quotRemInt#, (*#), (+#), (+##));

-- | Sum and product at once, without a pair on the heap.
sumProd :: Int# -> Int# -> (# Int#, Int# #); sumProd a b = (# a +# b, a *# b #); divMod' :: Int -> Int -> (Int, Int);

   divMod' a       b                   = case  ((a, b)) of {
  (I# x# , I# y# ) -> case  (quotRemInt# x#  y# ) of {
    (# q#, r# #) -> (I# q# , I# r# )
  }
}; code :: Char -> Int;

   code c             = case  (c) of {
  C# c#  -> I#(ord# c#)
}; nudge :: Double -> Double;

   nudge d                  = case  (d) of {
  D# d#  -> D#(d# +## 0.5##)
};

-- | One alternative of an unboxed sum.
pick :: Bool -> (# Int | Bool #); pick b = if (b) then (# 1 | #) else (# | True #); describe :: (# Int | Bool #) -> String;

   describe s                            = case  (s) of {
  (# n | #) -> "number " ++ show n;
  (# | t #) -> "flag " ++ show t
}; main :: IO ();

   main           = do {
  case  (sumProd 3#  4# ) of {
    (# s, p #) -> print (I# s , I# p )
  };
  print(divMod' 17  5);
  print(code 'a');
  print(I#(ord# 'b'#));
  print(nudge 1.0);
  let{x# = 20# };
  print(I#(x# +# 1#) - 1);
  putStrLn(describe(pick True));
  putStrLn(describe(pick False))
}
}
