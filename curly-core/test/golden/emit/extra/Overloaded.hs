{-# LINE 1 "Overloaded.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# COLUMN 1 #-}{-# LANGUAGE OverloadedStrings, OverloadedLists #-}

module Main (main) where {
import Data.String (IsString(..));
import qualified Data.Map as M;
import qualified Data.Set as S;

newtype Name = Name String  deriving (Show);
instance IsString Name where {{-# COLUMN 30 #-}fromString s  = Name s  };

   isAbc :: Name ->Bool;{-# COLUMN 4 #-}isAbc n              = case  (n) of {{-# COLUMN 39 #-}Name "abc"  -> True; _ -> False };
   table :: M.Map Int  String;{-# COLUMN 4 #-}table                       = [(1, "a"), (2, "b")];
   set :: S.Set Int;{-# COLUMN 4 #-}set               = [3, 1 .. -3];
   pat ::  S.Set Int -> Int;{-# COLUMN 4 #-}pat xs                   = case  (xs) of {{-# COLUMN 44 #-}[] -> 0; [x] -> x; _ -> -1 };
   str :: String ->Int;{-# COLUMN 4 #-}str x               = case  (x) of {{-# COLUMN 38 #-}"lit" -> 1; 'c' :  _ -> 2; _ -> 3 };

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print ("abc" ::Name);
  print (isAbc "abc" , table  , set  , pat [] , pat [5] , pat [5, 6] , str "lit" )
}
}
