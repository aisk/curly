module Rebound (fromInteger, ifThenElse, fromString, Str(..), hundred) where
import Prelude hiding (fromInteger)
import qualified Prelude as P
newtype Str = Str String deriving Show
fromInteger :: Integer -> Int
fromInteger n = P.fromInteger n P.+ hundred
hundred :: Int
hundred = 100
ifThenElse :: Bool -> a -> a -> a
ifThenElse c a b = case c of { True -> b; False -> a }
fromString :: String -> Str
fromString = Str
