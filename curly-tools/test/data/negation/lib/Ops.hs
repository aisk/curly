-- A set of operators with different fixities, all of them symbolic constructions (see Sym).
-- In a module of its own: the parser at the use site cannot see these fixities, only the renamer can.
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
-- `op9` and |>| deliberately have no fixity declaration: default infixl 9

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
