{-# LANGUAGE ExplicitForAll, LexicalNegation #-}
#line 1 "Cpp.curly"
{-# LANGUAGE CPP #-}
{-| Preprocessor directives between declarations, members, statements and alternatives. -}
module Main (main) where {

#define ANSWER 42
#if __GLASGOW_HASKELL__ >= 900
import Data.List (sortOn);
#else
import Data.List (sortBy);
import Data.Ord (comparing);
#endif

#ifdef NOT_DEFINED_ANYWHERE
    flavour ::String;{-# COLUMN 5 #-}flavour          = "special";
#else
    flavour ::String;{-# COLUMN 5 #-}flavour          = "plain";
#endif

class Describe a where {
  describe ::a -> String;
#if ANSWER > 40
     describe _  = "big";
#else
     describe _  = "small";
#endif
};

instance Describe Int;

#if __GLASGOW_HASKELL__ >= 900
   order ::  [(Int, String)] ->[(Int, String)];{-# COLUMN 4 #-}order xs                                    = sortOn fst  xs;
#else
   order ::  [(Int, String)] ->[(Int, String)];{-# COLUMN 4 #-}order xs                                    = sortBy(comparing fst)  xs;
#endif

-- | A head over several lines: the signature is written first, and the
-- clause goes back to its lines.
   scale :: forall{-# COLUMN 10 #-}a.
          Int ->
         [(Int, a)] ->
   [(Int, a)];
#line 38 "Cpp.curly"
   scale
  factor
  items
              = [(n * factor, x) |     (n, x) <- items];

   size :: Int ->String;{-# COLUMN 4 #-}size n               = case  (n) of {
#if ANSWER == 42
  ANSWER -> "the answer";
#endif
  _ -> "something else"
};

   main :: IO ();{-# COLUMN 4 #-}main           = do {
  putStrLn flavour;
#if ANSWER == 42
  print (ANSWER ::Int);
#else
  putStrLn "no answer";
#endif
  putStrLn(describe (1 ::Int));
  print(order(scale ANSWER  [(2, "b"), (1, "a")]));
  let{total = ANSWER + (1 ::Int) };
#ifdef NOT_DEFINED_ANYWHERE
  let{shown = "never" };
#else
  let{shown = show total };
#endif
  putStrLn(shown ++ ": " ++ size 42)
}
}
