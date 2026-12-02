{-# LINE 1 "MagicHash.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# COLUMN 1 #-}{-# LANGUAGE MagicHash, UnboxedTuples, UnboxedSums #-}
{-| Unboxed values: names and literals with a hash, unboxed tuples and sums. -}
module Main (main) where {

import GHC.Exts (Char(C#), Double(D#), Int(I#), Int#, ord#, quotRemInt#, (*#), (+#), (+##));

-- | Sum and product at once, without a pair on the heap.
   sumProd :: Int# ->  Int# ->(# Int#, Int# #);{-# COLUMN 4 #-}sumProd a        b                          = (# a +# b, a *# b #);

   divMod' :: Int ->  Int ->(Int, Int);{-# COLUMN 4 #-}divMod' a       b                   = case  ((a, b)) of {
  (I# x# , I# y# ) -> case  (quotRemInt# x#  y# ) of {
    (# q#, r# #) -> (I# q# , I# r# )
  }
};

   code :: Char ->Int;{-# COLUMN 4 #-}code c             = case  (c) of {
  C# c#  -> I#(ord# c#)
};

   nudge :: Double ->Double;{-# COLUMN 4 #-}nudge d                  = case  (d) of {
  D# d#  -> D#(d# +## 0.5##)
};

-- | One alternative of an unboxed sum.
   pick :: Bool ->(# Int | Bool #);{-# COLUMN 4 #-}pick b                          = if (b) then{-# COLUMN 45 #-}(# 1 | #) else (# | True #);

   describe :: (# Int | Bool #) ->String;{-# COLUMN 4 #-}describe s                            = case  (s) of {
  (# n | #) -> "number " ++ show n;
  (# | t #) -> "flag " ++ show t
};

   main :: IO ();{-# COLUMN 4 #-}main           = do {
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
