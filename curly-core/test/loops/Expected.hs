{-# LANGUAGE GADTs #-}
-- | The types that the functions of @Effects.curly@ have to have, at their
-- most general: these definitions do not compile if a loop or a variable
-- adds a constraint.
module Expected where

import Effects

t1 :: (Foldable t, Ord a, Num a) => t a -> a
t1 = pureLoop

t2 :: Foldable t => (a -> Bool) -> t a -> Maybe a
t2 = search

t3 :: (Integral a, Num b) => a -> (a, b)
t3 = halve

t4 :: Shape a -> a
t4 = measure

t5 :: (Foldable t, Monad m, Num b) => (a -> m Bool) -> t a -> m b
t5 = inAnyMonad

t6 :: (Foldable t, Num n) => (a -> Bool) -> t a -> [(n, a)]
t6 = keep

t7 :: (Foldable t, Monad m) => (a -> m (Maybe b)) -> t a -> m [b]
t7 = gather
