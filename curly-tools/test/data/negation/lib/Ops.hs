-- 一组 fixity 各不相同的运算符，全部是符号构造（见 Sym）。
-- 放在单独的模块里：使用处的 parser 看不到这些 fixity，只有 renamer 能看到。
module Ops where

import Sym (E(..))

infixl 7 *.
infixl 6 +.
infix  6 =.
infixr 6 +>
infixr 5 +++
infix  4 <.
infixr 8 ^.
infixr 0 $.
infixl 5 <+.
-- `op9` 与 |>| 故意不声明 fixity：默认 infixl 9

(*.), (+.), (=.), (+>), (+++), (<.), (^.), ($.), (<+.), (|>|), op9 :: E -> E -> E
(*.) = Bin "*."
(+.) = Bin "+."
(=.) = Bin "=."
(+>) = Bin "+>"
(+++) = Bin "+++"
(<.) = Bin "<."
(^.) = Bin "^."
($.) = Bin "$."
(<+.) = Bin "<+."
(|>|) = Bin "|>|"
op9 = Bin "`op9`"
