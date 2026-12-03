{-# LINE 1 "Rebindable.curly" #-}
{-# LANGUAGE LexicalNegation, MultiWayIf #-}{-# LANGUAGE RebindableSyntax, OverloadedStrings #-}



module Main (main) where {

import Prelude hiding (fromInteger);
import Rebound (fromInteger, ifThenElse, fromString, Str(..)); pick :: Bool -> Int;

   pick c             = if (c) then 1 else 2; name :: Str;
   name        = "abc"; negative :: Int;
   negative        = -5; block :: Maybe Int;
   block           = do{     x <- Just 1 ; Just x  }; guarded :: Int -> Str;
   guarded n            = if { | n == 0 -> "hundred"  | otherwise -> "other" }; main :: IO ();

   main       = do{
  print (pick True , pick False , name  , negative  , block  , [1, 2 .. 5]);
  print (guarded 0 , guarded 1 )
}
}
