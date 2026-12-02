{-# LANGUAGE PatternSynonyms #-}
-- | Declarations outside the supported subset; from-hs keeps them as raw blocks.
module Main (main) where

-- an operator constructor in prefix form
data Op = (:+) Int Int | Leaf Int

evalOp :: Op -> Int
evalOp (a :+ b) = a + b
evalOp (Leaf n) = n

{-# DEPRECATED old "use new instead" #-}
old :: Int
old = 1

double :: Num a => a -> a
double x = x + x
{-# SPECIALIZE double :: Int -> Int #-}

twice :: (a -> a) -> a -> a
twice f = f . f
{-# NOINLINE twice #-}

{-# RULES "twice/id" forall x. twice id x = x #-}

pattern Some :: a -> Maybe a
pattern Some x = Just x

{-# COMPLETE Some, Nothing :: Maybe #-}

unSome :: Maybe Int -> Int
unSome (Some n) = n
unSome Nothing = 0

main :: IO ()
main = do
  print (evalOp (1 :+ 2), evalOp (Leaf 4))
  print (old, double (2 :: Int), twice (+ 1) (0 :: Int))
  print (unSome (Some 3), unSome Nothing)
