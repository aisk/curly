{-# LINE 1 "SourceImport.curly" #-}
{-# LANGUAGE LexicalNegation #-}


module Main (main) where {

import {-# SOURCE #-} Boot (Boxed, unbox);
import {-# SOURCE #-} qualified Boot as B;
import qualified Boot as Real; boot :: Boxed -> Int;

   boot t              = unbox t  + B.unbox t; main :: IO ();

   main           = print(boot(Real.Boxed 2))
}
