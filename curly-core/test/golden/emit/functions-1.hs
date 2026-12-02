{-# LINE 1 "functions-1.curly" #-}
{-# LANGUAGE LexicalNegation #-}{{-# COLUMN 4 #-}double x  = x * 2;

   greet name = do {
  putStrLn("hi " ++ name);
  putStrLn "bye"
};

   sign :: Int ->Int;{-# COLUMN 4 #-}sign n
  | n > 0 = 1
  | n < 0 = -1
  | otherwise = 0

}
