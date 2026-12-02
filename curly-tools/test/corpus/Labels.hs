{-# LANGUAGE OverloadedLabels, DataKinds #-}
-- | Overloaded labels, next to the operator they share a symbol with.
module Main (main) where

import Data.Proxy (Proxy (..))
import GHC.OverloadedLabels (IsLabel (..))
import GHC.TypeLits (KnownSymbol, symbolVal)

newtype Field = Field String deriving (Eq, Show)

instance KnownSymbol name => IsLabel name Field where
  fromLabel = Field (symbolVal (Proxy :: Proxy name))

(#) :: Field -> Field -> Field
Field a # Field b = Field (a ++ "#" ++ b)

nameOf :: Field -> String
nameOf (Field s) = s

main :: IO ()
main = do
  print (#width :: Field)
  print (#left # #right)
  print (map nameOf [#a, #b, #c'])
  print (foldr (#) #end [#x, #y])
  print ((# #tail) #head, (#head #) #tail)
