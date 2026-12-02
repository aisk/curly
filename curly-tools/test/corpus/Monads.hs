{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE LambdaCase #-}
-- | do blocks, let, where, patterns.
module Main (main) where

import Control.Monad (forM_, unless, when, foldM)
import Data.IORef
import Data.Char (isSpace, isUpper)
import qualified Data.Map.Strict as M

newtype State s a = State { runState :: s -> (a, s) }

instance Functor (State s) where
  fmap f (State g) = State $ \s -> let (a, s') = g s in (f a, s')

instance Applicative (State s) where
  pure a = State (\s -> (a, s))
  State f <*> State g = State $ \s ->
    let (h, s1) = f s
        (a, s2) = g s1
    in (h a, s2)

instance Monad (State s) where
  return = pure
  State g >>= f = State $ \s -> case g s of
    (a, s') -> runState (f a) s'

get :: State s s
get = State (\s -> (s, s))

put :: s -> State s ()
put s = State (const ((), s))

modify :: (s -> s) -> State s ()
modify f = do
  s <- get
  put (f s)

counter :: State Int Int
counter = do
  n <- get
  put (n + 1)
  modify (* 2)
  m <- get
  let total = n + m
      doubled = total * 2
  if doubled > 10
    then pure doubled
    else do
      put 0
      pure total

labels :: [String] -> State Int [(Int, String)]
labels [] = pure []
labels (x : xs) = do
  n <- get
  put (n + 1)
  rest <- labels xs
  pure ((n, x) : rest)

sumStrict :: [Int] -> Int
sumStrict = go 0
  where
    go !acc [] = acc
    go !acc (x : xs) = go (acc + x) xs

trim :: String -> String
trim (dropWhile isSpace -> s) = reverse (dropWhile isSpace (reverse s))

firstUpper :: String -> Maybe Char
firstUpper s
  | (c : _) <- filter isUpper s = Just c
  | otherwise = Nothing

lazyPair :: (Int, Int) -> Int
lazyPair ~(a, _) = a + 1

asPattern :: [Int] -> ([Int], Int)
asPattern all'@(x : _) = (all', x)
asPattern [] = ([], 0)

nested :: Maybe (Either String (Int, [Bool])) -> String
nested (Just (Right (n, True : _))) = "yes " ++ show n
nested (Just (Right (_, _))) = "no"
nested (Just (Left msg)) = msg
nested Nothing = "none"

safeDiv :: Int -> Int -> Either String Int
safeDiv _ 0 = Left "div by zero"
safeDiv a b = Right (a `div` b)

calc :: Int -> Int -> Int -> Either String Int
calc a b c = do
  x <- safeDiv a b
  y <- safeDiv x c
  let z = x + y
  when (z > 100) $ Left "too big"
  unless (z >= 0) (Left "negative")
  return (z * 2)

listMonad :: [(Int, Char)]
listMonad = do
  n <- [1, 2, 3]
  c <- "ab"
  if odd n then [(n, c)] else []

maybeChain :: M.Map String Int -> Maybe Int
maybeChain m = do
  a <- M.lookup "a" m
  b <- M.lookup "b" m
  Just (a + b)

operatorStyle :: IO ()
operatorStyle =
  pure 3 >>= \x ->
    print (x + 1 :: Int) >>
    mapM_ print [x, x * 2]

whereInDo :: Int -> IO Int
whereInDo n = do
  let step = helper n
  print step
  pure (step + offset)
  where
    helper k = k * factor
    factor = 3
    offset = 1

main :: IO ()
main = do
  print (runState counter 1)
  print (runState counter 10)
  print (fst (runState (labels ["a", "b", "c"]) 0))
  print (sumStrict [1 .. 100])
  putStrLn ("[" ++ trim "  padded  " ++ "]")
  print (firstUpper "abCdE", firstUpper "abc")
  print (lazyPair (1, undefined))
  print (asPattern [4, 5], asPattern [])
  mapM_ (putStrLn . nested) [Just (Right (1, [True])), Just (Right (2, [])), Just (Left "left"), Nothing]
  print (calc 100 5 2, calc 1 0 1, calc 1000 1 1, calc (-9) 1 1)
  print listMonad
  print (maybeChain (M.fromList [("a", 1), ("b", 2)]), maybeChain M.empty)
  operatorStyle
  r <- whereInDo 4
  print r
  ref <- newIORef (0 :: Int)
  forM_ [1 .. 10] $ \i -> do
    when (even i) $ modifyIORef ref (+ i)
    v <- readIORef ref
    unless (v < 20) $ do
      putStrLn ("reached " ++ show v ++ " at " ++ show i)
  total <- foldM (\acc x -> do
                     let acc' = acc + x
                     pure acc') 0 [1, 2, 3 :: Int]
  print total
  let go 0 = pure ()
      go n = do
        putStr (show n ++ " ")
        go (n - 1 :: Int)
  go 3
  putStrLn ""
  case total of
    6 -> putStrLn "six"
    _ -> putStrLn "other"
  let (q, r') = 17 `divMod` 5 :: (Int, Int)
      [h1, h2] = "hi"
  print (q, r', h1, h2)
  mapM_ (\case { 1 -> putStrLn "one"; n -> print (n :: Int) }) [1, 2]
  x <- if total > 3
    then do
      putStrLn "big"
      pure 'b'
    else pure 's'
  print x
