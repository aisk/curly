-- | The scope of the negation depends on an imported operator that is not
-- in the fixity table: from-hs must not guess.
module Main (main) where

import Data.Bits ((.^.))
import Data.Complex (Complex ((:+)))
import Unknown.Module ((<%%>))

main :: IO ()
main = print (- 2 <%%> 3)
