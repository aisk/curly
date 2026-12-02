-- | An operator as a parameter is outside the subset, so the declaration
-- would stay raw Haskell; its negation reads differently under
-- LexicalNegation, so from-hs must leave the module alone.
module Main (main) where

shadowed :: (Int -> Int -> Int) -> Int
shadowed (*.) = - 2 *. 3

main :: IO ()
main = print (shadowed (+))
