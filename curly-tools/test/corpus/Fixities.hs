-- | Negations whose scope depends on where an operator comes from.
module Main (main) where

import Data.Bits (shiftL, xor, (.&.), (.^.), (.|.))
import qualified Data.Bits as B
import Data.List ((\\))
import Prelude hiding ((^))

infixl 5 ^

-- | Not the power of the Prelude: it binds less than the negation.
(^) :: Int -> Int -> Int
a ^ b = a * 10 + b

main :: IO ()
main = do
  let a = 6 :: Int
      b = 3 :: Int
  print (- a .&. b, - a .^. b, - a .|. b)
  print (- a `shiftL` 1, - a `xor` b, - a B..&. b)
  print (- a ^ b, - a * b, - a + b)
  print ([1, 2, 3] \\ [- a + 8, 3])
