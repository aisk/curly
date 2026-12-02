{-# LINE 1 "ImplicitParams.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# COLUMN 1 #-}{-# LANGUAGE ImplicitParams #-}
{-| Implicit parameters: uses, constraints and bindings. -}
module Main (main) where {

   greet ::                         (?greeting ::String) =>{-# COLUMN 15 #-}String ->String;{-# COLUMN 4 #-}greet who                                             = ?greeting ++ ", " ++ who;

shout ::(?greeting ::String, ?times ::Int) => String -> String;
   shout who  = concat(replicate ?times (greet who  ++ "! "));

-- | A pure block: the binding scopes over the rest of it.
   formal ::   String ->String;{-# COLUMN 4 #-}formal who                  = (
  let{title = "dear " } in
  let{?greeting = "good day" } in
  let{line = greet(title ++ who) } in
  line ++ "."
);

   main :: IO ();{-# COLUMN 4 #-}main           = do {
  let{?greeting = "hello" };
  putStrLn(greet "world");
  let{?times = 2 };
  putStrLn(shout "you");
  let{n = length(greet "x") };
  let{?greeting = "bye" };
  print n;
  putStrLn(greet "all");
  putStrLn(formal "reader")
}
}
