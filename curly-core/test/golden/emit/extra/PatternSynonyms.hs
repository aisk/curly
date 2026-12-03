{-# LINE 1 "PatternSynonyms.curly" #-}
{-# LANGUAGE ExistentialQuantification, GADTSyntax, LexicalNegation, PatternSynonyms, ViewPatterns #-}{-# COLUMN 1 #-}{-| Pattern synonyms: the three directions, records, signatures, imports and exports. -}
module Main (main, pattern Pair, Shape(.., Square), pattern Head) where {

import Data.Sequence (Seq, pattern Empty, pattern (:<|), fromList);

-- | Implicitly bidirectional.
pattern Pair ::a -> b -> (a, b);
pattern Pair x  y  = (x, y);
{-# COMPLETE Pair #-};

-- | Unidirectional: usable only as a pattern.
pattern Head ::a -> [a];
pattern Head x  <- x :  _;

positive ::Int -> Maybe Int;
   positive n  = if (n > 0) then{-# COLUMN 29 #-}Just n  else Nothing;

-- | Explicitly bidirectional: the builder is the function of the same name.
pattern Pos ::Int -> Int;
pattern Pos n  <- (positive -> Just n ) where {
     Pos n  = abs n
};

-- | A builder with several clauses and guards.
pattern Clamp ::Int -> Int;
pattern Clamp n  <- n where {
     Clamp 0  = 0;
     Clamp n
    | n > 100 = 100
    | otherwise = n
};

-- | A record pattern synonym.
pattern Point ::Int -> Int -> (Int, Int);
pattern Point { px, py } = (px, py);
{-# COMPLETE Point #-};

-- | Without parameters.
pattern Zero ::Int;
pattern Zero = 0;

-- | An operator name.
pattern (:>) ::a -> b -> (a, b);
pattern (:>) a  b  = (a, b);
infixr 5 :>;
{-# COMPLETE (:>) #-};

-- | A signature with a required and a provided context.
data Showy where { MkShowy ::Show a  => a -> Showy };

pattern Shown ::() => Show a  => a -> Showy;
pattern Shown x  = MkShowy x;
{-# COMPLETE Shown #-};

pattern Small ::(Num a , Ord a ) => a -> a;
pattern Small n  <- (small -> Just n );

small ::(Num a , Ord a ) => a -> Maybe a;
   small n  = if (n < 10) then{-# COLUMN 27 #-}Just n  else Nothing;

-- | Two names in one signature.
pattern One, Two ::Int;
pattern One = 1;
pattern Two = 2;

data Shape = Rect Int  Int  deriving (Show);

-- | Bundled with the type in the export list.
pattern Square ::Int -> Shape;
pattern Square n  <- Rect n  ((== n) -> True)  where {
     Square n  = Rect n  n
};

   swap ::          (a, b) ->(b, a);{-# COLUMN 4 #-}swap(Pair a  b)                  = Pair b  a;

classify ::Int -> String;
   classify Zero  = "zero";
   classify One  = "one";
   classify Two  = "two";
   classify(Pos n)  = "positive " ++ show n;
   classify _  = "negative";

seqHead ::Seq a  -> Maybe a;
   seqHead Empty  = Nothing;
   seqHead(x :<| _) = Just x;

   main :: IO ();{-# COLUMN 4 #-}main       = do{
  print(swap ((1 ::Int), 'c'));
  print(case  ("abc") of {{-# COLUMN 25 #-}Head c  -> c; _ -> '?' });
  putStrLn(unwords(map classify  [0, 1, 2, 5, -5]));
  print (Pos(-3), Clamp 0 , Clamp 500 , Clamp 7 );
  let{p = Point { px = 1, py = 2 };
      Point { px = a, py = b } = p };
  print (p, px p , py p , a + b,      p{ px = 10 });
  print(case  ((1 ::Int) :> "s") of {{-# COLUMN 36 #-}n :> s -> (s, n) });
  putStrLn(case  (Shown (3 ::Int) ) of {{-# COLUMN 39 #-}Shown x  -> show x  });
  print(case  ((5 ::Int)) of {{-# COLUMN 29 #-}Small n  -> n; _ -> 0 });
  print (
    Square 4 ,
    case  (Rect 2  2 ) of {{-# COLUMN 26 #-}Square n  -> n; _ -> 0 },
    case  (Rect 2  3 ) of {{-# COLUMN 26 #-}Square n  -> n; _ -> 0 }
  );
  print (seqHead(fromList "xy") , seqHead (Empty ::Seq Int ) )
}
}
