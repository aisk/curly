{-# LANGUAGE Haskell2010 #-}
-- | Negation under Haskell 2010 rules.  The numbers are symbolic, so the
-- printed value shows how every expression was grouped.
module Main (main) where

infixl 6 +., -.
infixl 7 *., `modS`
infixr 8 ^.
infix 4 ==.
infixr 5 +++
infixl 9 !.

data E = N Integer | V String | Bin String E E | Neg E | Fn String E
  deriving (Eq)

instance Show E where
  showsPrec _ (N n) = shows n
  showsPrec _ (V v) = showString v
  showsPrec _ (Bin op a b) = showChar '(' . shows a . showChar ' ' . showString op . showChar ' ' . shows b . showChar ')'
  showsPrec _ (Neg a) = showString "neg[" . shows a . showChar ']'
  showsPrec _ (Fn f a) = showString f . showChar '[' . shows a . showChar ']'

instance Num E where
  (+) = Bin "+"
  (-) = Bin "-"
  (*) = Bin "*"
  negate = Neg
  abs = Fn "abs"
  signum = Fn "signum"
  fromInteger = N

instance Fractional E where
  (/) = Bin "/"
  fromRational r = Fn "rat" (N (truncate r))

(+.), (-.), (*.), (^.), (==.), (+++), (!.), modS, noFix :: E -> E -> E
(+.) = Bin "+."
(-.) = Bin "-."
(*.) = Bin "*."
(^.) = Bin "^."
(==.) = Bin "==."
(+++) = Bin "+++"
(!.) = Bin "!."
modS = Bin "modS"
noFix = Bin "noFix"

a, b, c :: E
a = V "a"
b = V "b"
c = V "c"

f :: E -> E
f = Fn "f"

tests :: [E]
tests =
  [ - a
  , - a + b
  , - a * b
  , - a * b + c
  , - a * b * c
  , a + (- b * c)
  , a - (- b)
  , - a ^ 2
  , - a ^. b
  , - a ^. b *. c
  , - a ^. b +. c
  , - a *. b ^. c
  , - a +. b
  , - a -. b *. c
  , - a ==. b
  , - a +++ b
  , - a !. b
  , - a !. b *. c +. a
  , - a `modS` b
  , - a `modS` b `modS` c
  , - a `noFix` b
  , - f a * b
  , - f a `noFix` f b * c
  -- a negated literal alone is not tested on this type: `- 1` is
  -- negate (fromInteger 1) in Haskell 2010 and fromInteger (-1) in curly
  -- (an accepted difference); see `ints` below
  , - 2 * 3
  , - 2 ^ 2
  , (- a) * b
  , - (a * b)
  , -(-a)
  , - (- a * b)
  , negate a * b
  , a * (- b)
  , a ==. - b
  , a +. (- b *. c)
  , f (- a)
  , f (- a * b)
  , - a / b
  , - a / b * c - a
  , - 1.5 * a
  , - abs a * signum b
  , if a == b then - a * b else - a + b
  , let x = - a * b in - x * x
  , case - a * b of e -> - e * e
  , (\x -> - x * x) a
  , (\x -> - x) a + b
  , subtract 1 a
  , (subtract a) b
  , (+ (- a)) b
  , (* (- a)) b
  , - a * b - (- c * a)
  , sum [- a, - a * b, - a + b]
  , fst (- a * b, - a + b)
  , - (if a == a then a else b) * c
  , - localMul a b
  , - a |*| b
  , - a |+| b
  , - a |?| b
  ]
  where
    infixl 7 |*|
    infixl 6 |+|
    (|*|) = Bin "|*|"
    (|+|) = Bin "|+|"
    (|?|) = Bin "|?|"
    localMul x y = - x * y

shadowed :: (E -> E -> E) -> (E -> E -> E) -> [E]
shadowed mul op = [- a *. b, - a `op` b, - a *. b +. c]
  where
    (*.) = mul

lambdaShadow :: [E]
lambdaShadow = [(\plus -> let (+.) = plus in - a +. b) (Bin "local+."), let (-.) = Bin "local-." in - a -. b]

patterns :: Integer -> String
patterns (-1) = "minus one"
patterns 0 = "zero"
patterns n = case n of
  -2 -> "minus two"
  _ | n < -10 -> "very negative"
    | otherwise -> "other"

fractional :: Double -> String
fractional (-0.5) = "minus half"
fractional _ = "other"

ints :: [Int]
ints =
  [ - 7 `div` 2
  , (- 7) `div` 2
  , - 7 `mod` 3
  , (-7) `mod` 3
  , - 2 ^ (2 :: Int)
  , (-2) ^ (2 :: Int)
  , 10 - (-3) + 0
  , abs (-3)
  , negate 3 - 1
  , - length [1, 2, 3 :: Int] * 2
  , - 3 `max` 2
  , - 3 `quot` 2 * 5
  , - maxBound `rem` 7
  ]

enum :: ([Int], [Int], [Int])
enum = ([-3 .. 3], [-1, -3 .. -9], [3, 2 .. -3])

compare' :: [Bool]
compare' = [- 1 < (0 :: Int), 3 > - 4 + (1 :: Int), - 2 * 3 == (-6 :: Int), -1 == negate (1 :: Int) && - 1 /= (1 :: Int)]

main :: IO ()
main = do
  mapM_ print tests
  mapM_ print (shadowed (Bin "param*.") (Bin "param-op"))
  mapM_ print lambdaShadow
  mapM_ (putStrLn . patterns) [-1, 0, -2, -50, 7]
  mapM_ (putStrLn . fractional) [-0.5, 0.5]
  print ints
  print enum
  print compare'
