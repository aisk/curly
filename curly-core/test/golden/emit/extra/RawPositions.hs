{-# LINE 1 "RawPositions.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# COLUMN 1 #-}{-# LANGUAGE Arrows #-}
module Main (main) where {

import Control.Arrow (returnA);

   e1 :: Int ->Int;{-# COLUMN 4 #-}e1 x            =    ( x + 1 )  * 2;
   e2 :: Int ->Int;{-# COLUMN 4 #-}e2 x            = negate    ( if x > 0 then x else 0 );
   t1 ::    ( Int ) ->    ( Maybe Int );{-# COLUMN 4 #-}t1 x                                  = Just x;
   t2 :: Maybe    ( (Int, Int) ) ->  Int;{-# COLUMN 4 #-}t2 m                                  = case  (m) of {
  Just    ( (a, b) )   -> a + b;
     ( Nothing )  -> 0
};
   p1 ::              (Int, Int) ->Int;{-# COLUMN 4 #-}p1    ( (a, b) )                    = a + b;
    arr::Int -> Int;{-# COLUMN 5 #-}arr             =    ( proc x -> do
    y <- returnA -< x + 1
    returnA -< y * 2 );
   stmt :: IO Int;{-# COLUMN 4 #-}stmt        = do{
      a <- pure 1;
 let { b = a + 1 ;
         ( (c, d) )  = (b, b) };
  (   ( print c ) );
  pure d
};
class K a where { kk :: a -> Int    };
instance K Int where { kk = id    };
   w :: Int ->Int;{-# COLUMN 4 #-}w x            = y where {      y = x + 1    };

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print
   (e1 1
      + e2 2
      + maybe 0  id (t1 3)
      + t2(Just (1, 2))
      + p1 (3, 4)
      + arr 1
      + kk (1 ::Int)
      + w 1);

  stmt   >>= print
}
}
