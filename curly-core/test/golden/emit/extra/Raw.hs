{-# LINE 1 "Raw.curly" #-}
{-# LANGUAGE LexicalNegation #-}
{-# LANGUAGE TransformListComp #-}
module Main (main) where {

import GHC.Exts (groupWith, the);

    
collatz :: Int -> IO Int
;{-# COLUMN 1 #-}collatz start = go start 0
  where
    go n steps
      | n == 1 = do
          putStrLn "done"
          return steps
      | even n = go (n `div` 2) (steps + 1)
      | otherwise = do
          let m = 3 * n + 1
          go m (steps + 1)

;{-# COLUMN 1 #-}twice :: Int -> Int
;{-# COLUMN 1 #-}twice n = n * 2   -- a Haskell comment
;

   groups ::   [(Int, String)] ->[(Int, [String])];{-# COLUMN 4 #-}groups kvs                                      =
     ( [ (the k, v) | (k, v) <- kvs, then group by k using groupWith ] );

   weird ::    ( forall a. a -> a ) -> (Int, Bool);{-# COLUMN 4 #-}weird f                                         = (f 1 , f True );

firstOf ::[Int] -> Int;
   firstOf    ( (x : _) )   = x;
   firstOf _  = (0 ::Int);

   multi :: Int ->Int;{-# COLUMN 4 #-}multi n            =    ( case n of
                               0 -> 1
                               _ -> let m = n - 1
                                        k = m * 2
                                    in k + 1 )  + 1;

       indented :: Int
      ;indented = helper 20
         where
           helper v = v + 1
      ;other :: Int
      ;other = 2 

;    single :: Int; single = 3 ;

   main :: IO ();{-# COLUMN 4 #-}main       = do{
      c <- collatz 6;
  print c;
  print(twice 4);
  print(groups [(1, "a"), (2, "b"), (1, "c")]);
  print(weird (\{-# COLUMN 15 #-}v -> v));
  print(firstOf [7, 8]  + firstOf []);
  print(map multi  [0, 5]);
  print(indented + other + single)
}
}
