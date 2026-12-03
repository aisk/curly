{-# LINE 1 "ApplicativeDo.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# LANGUAGE ApplicativeDo #-}

module Main (main) where {

newtype V a  = V(Maybe a)  deriving (Show);
instance Functor V where { fmap f (V m)= V(fmap f  m)  };
instance Applicative V where { pure x= V(Just x) ;    (<*>)(V f) (V x)  = V(f <*> x) }; ado1 :: V Int;

   ado1       = do{
      x <- V(Just 1);
      y <- V(Just 2);
  pure(x + y)
}; ado2 :: V Int;
   ado2       = do{
      x <- V(Just 1);
  let{z = 10 };
      y <- V(Just 2);
  pure(x + y + z)
}; main :: IO ();
   main       = do{ print ado1   ; print ado2    }
}
