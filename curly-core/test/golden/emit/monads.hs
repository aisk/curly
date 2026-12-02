{-# LINE 1 "monads.curly" #-}
{-# LANGUAGE LexicalNegation #-}{{-# COLUMN 4 #-}copyAll ::   Handle ->    Handle ->IO Int;{-# COLUMN 4 #-}copyAll src          dst               = do{
      ref <- newIORef 0;
let {loop = do {
        eof <- hIsEOF src;
    if (eof) then{-# COLUMN 14 #-}pure ()  else do {
          line <- hGetLine src;
      hPutStrLn dst  line;
      modifyIORef' ref  (+ 1);
      loop
    }
  } };
  loop;
  readIORef ref
}
}
