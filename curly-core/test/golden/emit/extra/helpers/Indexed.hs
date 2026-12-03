module Indexed where
newtype Ix a = Ix { run :: a }
(>>=) :: Ix a -> (a -> Ix b) -> Ix b
Ix a >>= f = f a
(>>) :: Ix a -> Ix b -> Ix b
_ >> b = b
ret :: a -> Ix a
ret = Ix
