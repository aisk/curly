{-# LINE 1 "raw-blocks.curly" #-}
{-# LANGUAGE LexicalNegation #-}
   {
addA :: Arrow a => a b Int -> a b Int -> a b Int
;{-# COLUMN 1 #-}addA f g = proc x -> do
  y <- f -< x
  z <- g -< x
  returnA -< y + z
;


    groups =    ( [ (the k, v) | (k, v) <- kvs, then group by k using groupWith ] );


   weird ::    ( forall a. a -> a ) -> Int;{-# COLUMN 4 #-}weird x                                 = 0
}
