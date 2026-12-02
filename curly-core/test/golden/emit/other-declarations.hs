{-# LINE 1 "other-declarations.curly" #-}
{-# LANGUAGE LexicalNegation #-}{{-# COLUMN 1 #-}infixr 5 +++, `append`;
default (Integer, Double);

foreign import ccall unsafe "math.h sin" c_sin ::Double -> Double;

foreign import capi "stdio.h puts" c_puts ::CString -> IO CInt;

foreign import ccall "wrapper" mkCb ::(Int -> IO () ) -> IO(FunPtr(Int -> IO ()));

foreign export ccall hsAdd ::Int -> Int -> Int
}
