{-# LINE 1 "blocks.curly" #-}
{-# LANGUAGE LexicalNegation #-}{{-# COLUMN 4 #-}greet :: IO ();{-# COLUMN 4 #-}greet       = do{
      name <- getLine;
  let{msg = "hi, " ++ name };
  putStrLn msg
}
}
