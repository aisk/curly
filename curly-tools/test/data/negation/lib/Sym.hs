{-# LANGUAGE FlexibleInstances #-}
-- 符号化的 Num 实例：让 negate / fromInteger / 各运算符的调用结构可以从打印结果直接读出。
-- 只依赖 base。标准运算符 ^ ** mod div 在这里重定义为符号构造，fixity 与 Prelude 相同。
module Sym
  ( E(..), a, b, c, x, y, z, f, g, (^), (**), mod, div, (!!!), sub1
  ) where

import Prelude hiding ((^), (**), mod, div)
import Data.Ratio (numerator, denominator)

data E
  = V String          -- 变量
  | L Integer         -- fromInteger n
  | R Rational        -- fromRational r
  | Neg E             -- negate e
  | Bin String E E    -- 二元运算
  | App String E      -- 函数应用 f e
  | NegFun E          -- (negate f) e：对「函数」取负后再应用；参数是 f e 的结果
  | LitFun Integer E  -- (fromInteger n) e：字面量被当成函数应用
  deriving (Eq, Ord)

instance Show E where
  showsPrec _ (V s) = showString s
  showsPrec _ (L n) = showString "fromInteger(" . shows n . showString ")"
  showsPrec _ (R r) = showString "fromRational(" . shows (numerator r) . showString "%" . shows (denominator r) . showString ")"
  showsPrec _ (Neg e) = showString "negate(" . shows e . showString ")"
  showsPrec _ (Bin o l r) = showString "(" . shows l . showString (" " ++ o ++ " ") . shows r . showString ")"
  showsPrec _ (App fn e) = showString (fn ++ "(") . shows e . showString ")"
  showsPrec _ (NegFun e) = showString "<negate 作用在函数上，再应用，未取负时的结果是 " . shows e . showString ">"
  showsPrec _ (LitFun n e) = showString "<字面量 fromInteger(" . shows n . showString ") 被当作函数应用于 " . shows e . showString ">"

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

-- 「可取负的函数」：如果 GHC 把 `-f x` 读成 `(-f) x`，就会用到这个实例，打印出 NegFun。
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
