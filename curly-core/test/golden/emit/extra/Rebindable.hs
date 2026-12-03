{-# LINE 1 "Rebindable.curly" #-}
{-# LANGUAGE LexicalNegation, MultiWayIf #-}{-# COLUMN 1 #-}{-# LANGUAGE RebindableSyntax, OverloadedStrings #-}



module Main (main) where {

import Prelude hiding (fromInteger);
import Rebound (fromInteger, ifThenElse, fromString, Str(..));

   pick :: Bool ->Int;{-# COLUMN 4 #-}pick c             = if (c) then{-# COLUMN 32 #-}1 else 2;
   name :: Str;{-# COLUMN 4 #-}name        = "abc";
   negative :: Int;{-# COLUMN 4 #-}negative        = -5;
   block :: Maybe Int;{-# COLUMN 4 #-}block           = do{     x <- Just 1 ; Just x  };
   guarded :: Int ->Str;{-# COLUMN 4 #-}guarded n            = if { | n == 0 -> "hundred"  | otherwise -> "other" };

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print (pick True , pick False , name  , negative  , block  , [1, 2 .. 5]);
  print (guarded 0 , guarded 1 )
}
}
