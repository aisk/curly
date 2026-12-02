{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE StrictData #-}
-- | Type-level declarations: data, newtype, synonyms, records, classes, instances.
module Main (main) where

import Data.Kind (Type)
import Data.List (intercalate)
import Data.Monoid (Sum (..))
import qualified Data.Map as M

-- | A person.
data Person = Person
  { name :: String      -- ^ the name
  , age :: !Int         -- ^ in years
  , tags, notes :: [String]
  }
  deriving (Show, Eq, Ord)

data Expr
  = Lit Int
  | Add Expr Expr
  | Mul Expr Expr
  | Neg Expr
  | Var { varName :: String, varIndex :: Int }
  | Expr :+: Expr
  deriving stock (Show, Eq)

infixl 6 :+:

newtype Wrapper a = Wrapper { unwrap :: a }
  deriving newtype (Show, Eq, Ord, Num)

newtype Score = Score Int
  deriving (Semigroup, Monoid) via (Sum Int)
  deriving stock Show

newtype Parser a = Parser (String -> Maybe (a, String))

type Name = String
type Pair a = (a, a)
type Table k v = M.Map k [v]
type Callback m a = a -> m ()

data Tree a = Leaf | Node (Tree a) a (Tree a)

data Showable = forall a. Show a => MkShowable a

data Strict = Strict !Int {-# UNPACK #-} !Double ~Bool

data Proxy (f :: Type -> Type) = Proxy

data Void'

class Container f where
  empty :: f a
  insert :: a -> f a -> f a
  toL :: f a -> [a]
  size :: f a -> Int
  size = length . toL

class (Show a, Eq a) => Pretty a where
  pretty :: a -> String
  pretty = show
  prettyList :: [a] -> String
  prettyList xs = "[" ++ intercalate "; " (map pretty xs) ++ "]"
  {-# MINIMAL #-}

class Convert a b where
  convert :: a -> b

instance Container [] where
  empty = []
  insert = (:)
  toL = id

instance Container Tree where
  empty = Leaf
  insert x Leaf = Node Leaf x Leaf
  insert x (Node l y r) = Node (insert x l) y r
  toL Leaf = []
  toL (Node l x r) = toL l ++ [x] ++ toL r
  size :: Tree a -> Int
  size Leaf = 0
  size (Node l _ r) = size l + 1 + size r

instance Pretty Int
instance Pretty Bool where
  pretty True = "yes"
  pretty False = "no"

instance Pretty a => Pretty (Maybe a) where
  pretty Nothing = "-"
  pretty (Just x) = pretty x

instance Convert Int String where
  convert = show

instance Convert Bool Int where
  convert b = if b then 1 else 0

instance Show a => Show (Tree a) where
  showsPrec _ Leaf = showString "."
  showsPrec d (Node l x r) = showParen (d > 10) $
    showString "Node " . showsPrec 11 l . showChar ' ' . showsPrec 11 x . showChar ' ' . showsPrec 11 r

instance Functor Tree where
  fmap _ Leaf = Leaf
  fmap f (Node l x r) = Node (fmap f l) (f x) (fmap f r)

instance Foldable Tree where
  foldr _ z Leaf = z
  foldr f z (Node l x r) = foldr f (f x (foldr f z r)) l

instance Show Showable where
  show (MkShowable a) = show a

deriving instance Show Strict

instance Functor Parser where
  fmap f (Parser p) = Parser $ \s -> case p s of
    Nothing -> Nothing
    Just (a, rest) -> Just (f a, rest)

runParser :: Parser a -> String -> Maybe (a, String)
runParser (Parser p) = p

item :: Parser Char
item = Parser $ \s -> case s of
  [] -> Nothing
  (c : cs) -> Just (c, cs)

eval :: Expr -> Int
eval (Lit n) = n
eval (Add a b) = eval a + eval b
eval (Mul a b) = eval a * eval b
eval (Neg a) = negate (eval a)
eval Var{} = 0
eval (a :+: b) = eval a + eval b

older :: Person -> Person
older p = p { age = age p + 1, tags = "older" : tags p }

greet :: Person -> String
greet Person { name = n, age = a } = n ++ " (" ++ show a ++ ")"

punned :: Person -> String
punned Person{name, age} = name ++ "/" ++ show age

wild :: Person -> String
wild Person{..} = name ++ ":" ++ show (length tags + length notes)

mkPerson :: String -> Int -> Person
mkPerson name age = Person{name, age, tags = [], notes = ["n"]}

applyAll :: (forall a. [a] -> [a]) -> ([Int], String) -> ([Int], String)
applyAll f (xs, s) = (f xs, f s)

swapPair :: Pair a -> Pair a
swapPair (a, b) = (b, a)

sizeOf :: forall f a. Container f => f a -> Int
sizeOf = size

constrained :: (Show a, Ord a, Num a) => a -> a -> String
constrained a b = show (max a b + 1)

higher :: Monad m => (a -> m b) -> [a] -> m [b]
higher = mapM

main :: IO ()
main = do
  let p = Person { name = "Ann", age = 30, tags = ["a"], notes = [] }
  print p
  print (older p)
  putStrLn (greet p)
  putStrLn (punned p)
  putStrLn (wild (mkPerson "Bob" 5))
  print (eval (Add (Lit 1) (Mul (Lit 2) (Neg (Lit 3))) :+: Lit 10 :+: Var "x" 0))
  print (Var { varName = "v", varIndex = 2 })
  print (Wrapper 3 + Wrapper (4 :: Int), unwrap (Wrapper 'c'))
  print (Score 3 <> Score 4 <> mempty)
  let t = insert 3 (insert 2 (insert (1 :: Int) empty)) :: Tree Int
  print t
  print (toL t, size t, sum t, fmap (* 2) t)
  print (size (insert 'a' (insert 'b' empty) :: [Char]))
  putStrLn (pretty (3 :: Int) ++ " " ++ pretty True ++ " " ++ prettyList [Just False, Nothing])
  putStrLn (convert (42 :: Int))
  print (convert True + (1 :: Int))
  print [MkShowable (1 :: Int), MkShowable "two", MkShowable (Just 3.5 :: Maybe Double)]
  print (Strict 1 2.5 True)
  print (fmap fst (runParser (fmap succ item) "abc"))
  print (applyAll reverse ([1, 2, 3], "abc"))
  print (swapPair (1 :: Int, 2))
  print (sizeOf [(), ()])
  putStrLn (constrained (2 :: Int) 5)
  r <- higher (\x -> do print x; pure (x + 1)) [1 :: Int, 2]
  print r
