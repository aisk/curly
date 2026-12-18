{-# LANGUAGE BangPatterns #-}
-- | Tail recursive functions written by hand, to compare loops with.
module Hand where
import Data.Bits
whileSum, forRange, nested :: Int -> Int
whileSum n = go 0 0 where
  go !i !s | i < n = let i' = i+1 in if i' .&. 3 == 0 then go i' s else go i' (s+i')
           | otherwise = s
forRange n = go 1 0 where
  go !i !s | i > n = s
           | i .&. 3 == 0 = go (i+1) s
           | otherwise = go (i+1) (s+i)
forList :: [Int] -> Int -> Int
forList ys m = go 0 0 ys where
  go !s !k [] = s + k
  go s k (x:xs) | x < 0 = s+k
                | otherwise = let k' = k+1 in if x .&. m == 0 then go (s+k') k' xs else go (s+x) k' xs
firstOver :: [Int] -> Int -> Int
firstOver [] _ = -1
firstOver (x:xs) l | x > l = x | otherwise = firstOver xs l
whileIO :: Int -> IO Int
whileIO n = go 0 0 where
  go !i !s | i < n = do { let {i' = i+1; s' = s+i'}; if s' < 0 then print s' else pure (); go i' s' }
           | otherwise = pure s
nested n = outer 1 0 where
  outer !i !s | i > n = s | otherwise = inner i 1 s
  inner !i !j !s | j > i = outer (i+1) s | i .&. j == 0 = inner i (j+1) (s+j) | otherwise = inner i (j+1) s
collected :: Int -> Int
collected n = sum (reverse (go 1 [])) where
  go !i !acc | i > n = acc
             | i .&. 3 == 0 = go (i+1) acc
             | otherwise = go (i+1) ((i + i) : acc)
