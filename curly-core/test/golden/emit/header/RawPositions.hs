{-# LINE 1 "RawPositions.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# LANGUAGE Arrows #-}
module Main (main) where {

import Control.Arrow (returnA); e1 :: Int -> Int;

   e1 x            =    ( x + 1 )  * 2; e2 :: Int -> Int;
   e2 x            = negate    ( if x > 0 then x else 0 ); t1 :: ( Int ) -> ( Maybe Int );
   t1 x                                  = Just x; t2 :: Maybe ( (Int, Int) ) -> Int;
   t2 m                                  = case  (m) of {
  Just    ( (a, b) )   -> a + b;
     ( Nothing )  -> 0
}; p1 :: (Int, Int) -> Int;
   p1    ( (a, b) )                    = a + b; arr :: Int -> Int;
    arr             =    ( proc x -> do
    y <- returnA -< x + 1
    returnA -< y * 2 ); stmt :: IO Int;
   stmt        = do{
      a <- pure 1;
 let { b = a + 1 ;
         ( (c, d) )  = (b, b) };
  (   ( print c ) );
  pure d
};
class K a where { kk :: a -> Int    };
instance K Int where { kk = id    }; w :: Int -> Int;
   w x            = y where {      y = x + 1    }; main :: IO ();

   main       = do{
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
