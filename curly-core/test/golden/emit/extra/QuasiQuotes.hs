{-# LINE 1 "QuasiQuotes.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# COLUMN 1 #-}{-# LANGUAGE QuasiQuotes #-}
{-| Quasi-quotes as an expression, a pattern, a type and a declaration. -}
module Main (main) where {

import Quoters (constant, named, text);

[constant|answer 42|];

-- | The text of a quasi-quote is not curly: it is copied as it stands.
    banner ::String;{-# COLUMN 5 #-}banner          = [text|== a banner // not a comment,
   over { two lines ==|];

   classify :: String ->[named|Int|];{-# COLUMN 4 #-}classify s                        = case  (s) of {
  [text|zero|] -> 0;
  [text|one|] -> 1;
  _ -> answer
};

[constant|
  limit
  7
|];

   main :: IO ();{-# COLUMN 4 #-}main           = do {
  putStrLn banner;
  print(map classify  ["zero", "one", "many"]);
  putStrLn([text|a | b |] ++ "]");
  let{wide = [Quoters.text|qualified|] };
  putStrLn(wide ++ show(limit + length [text||]))
}
}
