{-# LINE 1 "Layout.curly" #-}
{-# LANGUAGE ExplicitForAll, LexicalNegation #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}
module Main (main) where {

import Data.Char (toUpper);

-- | Tabs before and inside the code.
tabbed :: Int -> Int; tabbed x = (
        let    {y = x + 1;
            z   =       y * 2 } in
        z       +       1
);

-- | Characters outside the BMP count as one column each, like GHC counts them.
emoji :: String; emoji = "😀" ++ shout "𝔸b" ++ "中文"; shout :: String -> String;

   shout s                  = map toUpper  s  ++ "!"; αβ :: Int -> Int;

   αβ γ            = γ + 1;

-- | A function head over several lines: the signature is synthesized from
-- tokens on different lines.
longHead :: forall a b. (Show a, Eq b) => a -> [b] -> Int -> (a, Int); longHead
  first
  second
  third


             =(
  let{n = length(filter (\b -> [b] == take 1 second) second)  + length(show first) } in
  pure (first, n + third)  !! 0
); split :: Int -> Int;


  split
    a

  = a + 1;

{-# INLINE inlined #-}; inlined :: Int -> Int;
   inlined x            = x * 3;

{-# NOINLINE plain #-};
plain ::Int -> Int;
   plain x  = x - 1; answer :: Int;

    answer      = 42; deep :: Int -> Int;
   deep x            = case  (x) of {
  0 -> 1; 1 -> 2;
  _ -> ( let{a = x;     b = a * a } in b - a)
}; main :: IO ();

   main       = do{
  print(tabbed 1) ; putStrLn emoji;
  print(αβ 1);
  print(longHead 'x'  [True, False, True]  10);
  let { ((lo, hi) :: (Int, Int)) = (1, 2) };
  print (split 1 , inlined 2 , plain 3 , answer, lo + hi);
  print(map deep  [0, 1, 5])
}
}
