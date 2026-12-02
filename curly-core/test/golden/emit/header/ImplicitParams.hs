{-# LINE 1 "ImplicitParams.curly" #-}
{-# LANGUAGE LexicalNegation #-}{-# LANGUAGE ImplicitParams #-}
{-| Implicit parameters: uses, constraints and bindings. -}
module Main (main) where { greet :: (?greeting :: String) => String -> String;

   greet who                                             = ?greeting ++ ", " ++ who;

shout ::(?greeting ::String, ?times ::Int) => String -> String;
   shout who  = concat(replicate ?times (greet who  ++ "! "));

-- | A pure block: the binding scopes over the rest of it.
formal :: String -> String; formal who = (
  let{title = "dear " } in
  let{?greeting = "good day" } in
  let{line = greet(title ++ who) } in
  line ++ "."
); main :: IO ();

   main           = do {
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
