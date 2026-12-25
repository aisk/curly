{-# LINE 1 "Layout.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}
module Main (Main.main) where {

import Data.Char ( toUpper);

-- | Tabs before and inside the code.
   tabbed :: Int ->Int;{-# COLUMN 4 #-}tabbed x =
          (let {y = x + 1;
            z   =       y * 2 } in
        z       +       1
);

-- | Characters outside the BMP count as one column each, like GHC counts them.
    emoji ::{-# COLUMN 12 #-}String;{-# COLUMN 5 #-}emoji         = "😀" ++ shout "𝔸b"  ++ "中文";

   shout :: String ->String;{-# COLUMN 4 #-}shout s                  = map toUpper  s  ++ "!";

   αβ :: Int ->Int;{-# COLUMN 4 #-}αβ γ            = γ + 1;

-- | A function head over several lines: the signature is synthesized from
-- tokens on different lines.
   longHead :: forall{-# COLUMN 13 #-}a  b. (




        Show a,
        Eq b) =>
{-# LINE 24 "Layout.curly" #-}
         a ->
          [b] ->
         Int ->
   (a, Int);
{-# LINE 23 "Layout.curly" #-}
   longHead
  first
  second
  third =



(let {n = length(filter (\{-# COLUMN 25 #-}b -> [b] == take 1  second)  second)  + length(show first) } in
  (first, n + third)
);


  split ::
       Int ->
     Int;
{-# LINE 35 "Layout.curly" #-}
  split
    a

  = a + 1;

           inlined :: Int ->Int;{-# COLUMN 12 #-}inlined x            = x * 3;{-# INLINE inlined #-};




   plain :: Int ->Int;{-# COLUMN 4 #-}plain x            = x - 1;{-# NOINLINE plain #-};{-# DEPRECATED plain ["old"] #-};

    answer ::{-# COLUMN 13 #-}Int;{-# COLUMN 5 #-}answer      = 42;
   deep :: Int ->Int;{-# COLUMN 4 #-}deep x            = case  (x) of {
  0 -> 1; 1 -> 2;
  _ -> (let {a = x;     b = a * a } in{-# COLUMN 36 #-}b - a )
};

data Wide =               A
  Int
  Int | B deriving stock (
{-# LINE 53 "Layout.curly" #-}
                   Show);




    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
  print(tabbed 1);  putStrLn emoji;
  print(αβ 1);
  print(longHead 'x'  [True, False, True]  10);
let { ({-# COLUMN 7 #-}(lo, hi)::(Int, Int))= (1, 2) };
  print (split 1 , inlined 2 , answer, lo + hi);
  print(map deep  [0, 1, 5]);  print [A 1
    2 , B]
}
}
