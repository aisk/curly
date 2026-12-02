{-# LANGUAGE FlexibleInstances #-}
-- A symbolic Num instance: the call structure of negate / fromInteger / the operators can be read directly off the printed result.
-- Depends only on base. The standard operators ^ ** mod div are redefined here as symbolic constructions, with the fixities of the Prelude.
module Sym
  ( E(..), a, b, c, x, y, z, f, g, (^), (**), mod, div, (!!!), sub1
  ) where

import Prelude hiding ((^), (**), mod, div)
import Data.Ratio (numerator, denominator)

data E
  = V String          -- variable
  | L Integer         -- fromInteger n
  | R Rational        -- fromRational r
  | Neg E             -- negate e
  | Bin String E E    -- binary operation
  | App String E      -- function application f e
  | NegFun E          -- (negate f) e: the "function" is negated and then applied; the argument is the result of f e
  | LitFun Integer E  -- (fromInteger n) e: a literal applied as a function
  deriving (Eq, Ord)

instance Show E where
  showsPrec _ (V s) = showString s
  showsPrec _ (L n) = showString "fromInteger(" . shows n . showString ")"
  showsPrec _ (R r) = showString "fromRational(" . shows (numerator r) . showString "%" . shows (denominator r) . showString ")"
  showsPrec _ (Neg e) = showString "negate(" . shows e . showString ")"
  showsPrec _ (Bin o l r) = showString "(" . shows l . showString (" " ++ o ++ " ") . shows r . showString ")"
  showsPrec _ (App fn e) = showString (fn ++ "(") . shows e . showString ")"
  showsPrec _ (NegFun e) = showString "<negate applied to a function and then applied; the result without the negation is " . shows e . showString ">"
  showsPrec _ (LitFun n e) = showString "<literal fromInteger(" . shows n . showString ") applied as a function to " . shows e . showString ">"

instance Num E where
  fromInteger = L
  negate = Neg
  (+) = Bin "+"
  (-) = Bin "-"
  (*) = Bin "*"
  abs = App "abs"
  signum = App "signum"

instance Fractional E where
  fromRational = R
  (/) = Bin "/"

-- "Negatable functions": if GHC reads `-f x` as `(-f) x`, this instance is used and NegFun is printed.
instance Num (E -> E) where
  fromInteger n = LitFun n
  negate h = NegFun . h
  (+) = undefined; (-) = undefined; (*) = undefined; abs = undefined; signum = undefined

a, b, c, x, y, z :: E
a = V "a"; b = V "b"; c = V "c"; x = V "x"; y = V "y"; z = V "z"

f, g :: E -> E
f = App "f"
g = App "g"

infixr 8 ^, **
infixl 7 `mod`, `div`
infixl 9 !!!

(^), (**), mod, div, (!!!) :: E -> E -> E
(^) = Bin "^"
(**) = Bin "**"
mod = Bin "`mod`"
div = Bin "`div`"
(!!!) = Bin "!!!"

sub1 :: E -> E
sub1 = subtract 1
