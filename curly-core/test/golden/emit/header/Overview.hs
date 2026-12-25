{-# LINE 1 "Overview.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{-# OPTIONS_GHC -Wno-unused-top-binds #-}
module Main (Main.Shape(..), Main.area, Main.largest, Main.bucket, Main.tick, Main.report, Main.main) where {

import Control.Monad ( when, forM_);
import Control.Monad.State.Strict ( MonadState, modify', evalStateT, StateT);
import Data.Function ( (&));
import Data.List ( sortOn, intercalate);
import Data.Kind ( Type);
import Data.Map.Strict (        Map); import qualified Data.Map.Strict as Map;
import qualified Data.Char as Char;

-- | 平面图形。
       data Shape =
  Circle Double |
  Rect { width::Double, height::Double } deriving stock (Show, Eq); area :: Shape -> Double;


          area s                 = case  (s) of {
  Circle r  -> pi * r * r;
  Rect { width, height } -> width * height
}; largest :: [Shape] -> Maybe Shape;


          largest shapes                         =
  case  (shapes & sortOn (\s -> -(area s))) of {
    [] -> Nothing;
    (s :   _) -> Just s
  };{-# INLINE largest #-}; bucket :: Map String Int -> String -> String;

          bucket env                    k                  =
  case  (Map.lookup k  env) of {
    Just v |
        v > 10 -> "big" |
        v > 5 -> "mid";
    _ -> "other"
  }; tick :: forall m. MonadState Int m => m ();

           tick                                   = modify' (\n -> n + 1); report :: [Shape] -> IO ();

          report shapes = do {
 let {total = shapes & map area  & sum };
  when(total /= 0) (do {
    putStrLn("total: " ++ show total)
  });
      name <-pure "x";
  putStrLn("bye, " ++ name)
};

class                 Show a => Pretty a where { pretty :: a -> String;
     pretty x             = show x; both :: forall b. Show b => a -> b -> String;
     both   (x::a)(y::b) = (let { s :: b;
        s    = y } in
    pretty x  ++ show s
  )
};

instance Pretty Int;

instance                   Pretty a => Pretty [a] where {
     pretty xs  = "[" ++ intercalate ", " (map pretty  xs)  ++ "]"
};

data Expr a where {
  IntE :: Int -> Expr Int;
  BoolE :: Bool -> Expr Bool;
  If :: Expr Bool -> Expr a -> Expr a -> Expr a
};

data Showable = forall   a.           Show a => Showable a; eval :: forall a. Expr a -> a;

   eval    e              = case  (e) of {
  IntE n  -> n;
  BoolE b  -> b;
  If c  t  f  -> if (eval c ) then eval t else eval f
};

newtype Age = Age Int deriving stock (Show, Eq, Ord) deriving newtype (Num);
newtype Score = Score Int deriving stock (Show) deriving (Semigroup, Monoid) via SumI;
newtype SumI = SumI Int;
instance Semigroup SumI where { (<>) a b = case  (a, b) of { (SumI x, SumI y)-> SumI(x + y) } };
instance Monoid SumI where {mempty = SumI 0  };

data Config = Config      { port:: !Int,host::String, inner::Inner } deriving stock (Show);
data Inner = Inner Int Int deriving stock (Show);
data Cx = !Double :+ !Double |Other;
deriving stock instance Show Cx;
data Fix(f::Type -> Type) = Fix(f(Fix f));

data Ph a =  Ph; type role Ph nominal;

type family Elem c where { Elem [a] = a };
class Container f where {
  type Key f; get :: f -> Key f -> Maybe (Key f); none :: f


};
instance Container [Int] where {
  type Key [Int]  = Int; get :: [Int] -> Int -> Maybe Int;
     get x         k                   = lookup k (zip [0..]  x);
      none = []
}; firstElem :: forall a. [a] -> Maybe a;

   firstElem xs = (let { go :: [a] -> Maybe a;
     go ys                 = case  (ys) of { (y :_) -> Just y;  _ -> Nothing } } in
  go xs
); zipW :: forall a b c. (a -> b -> c) -> (a, b) -> c;

   zipW f               p             = f(fst p) (snd p); adder :: Int -> Int -> (Int -> Int);
   adder x                            = \y -> \z -> x + y + z; viaT :: forall a b c. (((a, b)) -> c) -> a -> b -> c;
   viaT f                 x     y        = f (x, y); (<+>) :: Int -> Int -> Int;
   (<+>) a       b            = a * 10 + b;
infixl 6 <+>; cond :: Maybe Int -> Int -> String;

   cond m              k               = case () of { _ |
          Just x <- m, x > k -> "big" ++ show x; _ -> if (k == 0) then "zero" else "no" }; main :: IO ();

    main           = do {
  report [Circle 1 , Rect { width = 2, height = 3 }];
  print(largest [Circle 1 , Circle 2 ]);
  putStrLn(bucket(Map.fromList [("a", 11)])  "a");
  evalStateT (do { tick; tick } ::StateT Int  IO  ()   )  0;
  putStrLn(both [(1 ::Int)]  'c');
  print(eval(If(BoolE True) (IntE 3) (IntE 4)));
  print(Age 1  + Age 2);
  print(Score 1  <> mempty);
 let {c = Config { port = 80, host = "h", inner = Inner 1  2  } };
  print      c {port = c.port + 1 };
  forM_ [1, (2 ::Int)]  (\x -> do {
   let {y = x * 2 };
    print y;
    print(y - 1)
  });
  print(1.5 :+ -2);
  print(firstElem "abc");
  print(zipW(\a  b ->  a + b) ((1 ::Int), 2));
  print(adder 1  2  3  <+> 4);
  print(viaT (\p -> fst p)'a'  'b');
  putStrLn(cond(Just 4)  2  ++ cond Nothing  0);
  print [a * b |     a <- [1 .. (3 ::Int)],let {b = a + 1 }, odd a];
  print(read @Int "3"  + maxBound @Int);
  print(map Char.toUpper  "abc");
  print (1 :2 :   [(3 ::Int)]);
  print(case  (length "a",  'x') of { (1, ch) -> ch; _ -> ' ' });
  print(get [5, (6 ::Int)]  1)
}
}
