{-# LINE 1 "SourceImport.curly" #-}
{-# LANGUAGE LexicalNegation #-}


module Main (main) where {

import {-# SOURCE #-} Boot (Boxed, unbox);
import {-# SOURCE #-} qualified Boot as B;
import qualified Boot as Real;

   boot :: Boxed ->Int;{-# COLUMN 4 #-}boot t              = unbox t  + B.unbox t;

   main :: IO ();{-# COLUMN 4 #-}main           = print(boot(Real.Boxed 2))
}
