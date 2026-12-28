{-# LINE 1 "Endings.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{ import qualified Data.Foldable as Curly; import qualified Data.Monoid as Curly; import qualified Control.Applicative as Curly; import qualified Control.Exception as Curly (Exception, finally, tryJust); import qualified Control.Monad as Curly (join, (>>=)); import qualified Data.Either as Curly (Either (..), either); import qualified Data.Function as Curly (id); import qualified Data.Functor as Curly (fmap); import qualified Data.Maybe as Curly (Maybe (..)); import qualified System.IO as Curly (IO); import qualified Data.String as Curly (IsString, String, fromString); import qualified Text.Show as Curly (Show, show); import qualified Data.Char as Curly (Char); import qualified GHC.TypeLits as Curly (TypeError, ErrorMessage (Text));



import Control.Exception ( ErrorCall(ErrorCall), throwIO);

     lo ::     Int;{-# COLUMN 10 #-}hi ::      Bool; ({-# COLUMN 5 #-}(lo, hi)::(Int, Bool))= (1, True);

      first ::                        Int;{-# COLUMN 19 #-}second ::                         Bool;{-# COLUMN 28 #-}third ::                       [Char]; ({-# COLUMN 5 #-}((first, _), !second, (third))::((Int, String), Bool, [Char]))= ((2, "x"), False, "c");

     none :: forall a.{-# COLUMN 23 #-}[a];{-# COLUMN 12 #-}nothing :: forall b.{-# COLUMN 28 #-}Maybe b;{-# COLUMN 5 #-}(none, nothing)                  = ([], Nothing);

     size ::        Int;{-# COLUMN 12 #-}count :: forall c.{-# COLUMN 26 #-}[c] -> Int;{-# COLUMN 5 #-}(size, count)                    = (3, length);

data Pair
  a
  b =
                      Pair a  b deriving stock ({-# COLUMN 12 #-}Eq, Show);


data Setting =               String := Int deriving stock ({-# COLUMN 23 #-}Show);

class                    Show a =>{-# COLUMN 7 #-}Described a where {
     describe :: a ->String
};

instance (                           Show a,  Show b) =>{-# COLUMN 10 #-}Described(Pair a  b) where {
     describe x  = "<" ++ show x  ++ ">"
};

   total :: forall
  t
  n. (



  Foldable t,
  Num n) =>
{-# LINE 35 "Endings.curly" #-}
      t n ->
   n;
{-# LINE 31 "Endings.curly" #-}
   total



  xs



  = sum xs;

   value :: Setting ->Int;{-# COLUMN 4 #-}value s =
(let {_ := v = s } in
  v
);

   note :: String ->IO Int;{-# COLUMN 4 #-}note s = do {
  putStrLn s;
  pure(length s)
};

   loops ::  [String] ->IO (  );{-# COLUMN 4 #-}loops xs = (do { curly'for
                xs (\{-# COLUMN 12 #-}x curly'next1 -> do {
        _ <-note x; curly'next1 })
 (Curly.pure{-# COLUMN 3 #-}()); case
          0 of {{-# COLUMN 6 #-}!n -> curly'while (\curly'next1 -> curly'var n (\ !n -> if
        (n < 2) then case curly'set n
       (n + 1) of {{-# COLUMN 4 #-}!n -> do {
        _ <-note("turn " Curly.<>{-# COLUMN 24 #-}curly'show{-# COLUMN 26 #-}n); curly'next1 n } } else

  putStrLn "loops done")) n } }
);

   branches :: Bool ->  Int ->IO (  );{-# COLUMN 4 #-}branches c        n = (curly'join (curly'join (curly'join













 (putStrLn "branches done") (\curly'k1 ->
{-# LINE 73 "Endings.curly" #-}
  case  (n) of {
    0 -> do {  _ <-note "zero"; curly'k1 };
    _ -> do {{-# COLUMN 10 #-}putStrLn "not zero"; curly'k1 }
  })) (\curly'k1 ->
{-# LINE 67 "Endings.curly" #-}
  if (c) then do {
    putStrLn "then";
        _ <-note "and then"; curly'k1 }
    else do {
        _ <-note "else"; curly'k1 })) (\curly'k1 ->
{-# LINE 64 "Endings.curly" #-}
  if (c) then do {
        _ <-note "yes"; curly'k1 } else curly'k1)












);

   guarded :: Bool ->IO (  );{-# COLUMN 4 #-}guarded c = (curly'join








 (putStrLn "guarded done") (\curly'k1 ->
{-# LINE 81 "Endings.curly" #-}
  Curly.join ({-# COLUMN 3 #-}curly'try (Curly.fmap Curly.Right (do {
    if (c) then do {{-# COLUMN 14 #-}throwIO(ErrorCall "stop")  } else Curly.pure ();
        _ <-note "tried"; Curly.pure (curly'k1) })
    `curly'catch` (\curly'e2 -> case curly'e2 of {{-# COLUMN 12 #-}ErrorCall m | Curly.null [] -> Curly.Just (do {
       (_::Int)<-note("caught " ++ m); Curly.pure (curly'k1) }); _ -> Curly.Nothing }))
    `Curly.finally` (do {
        _ <-note "finally"; Curly.pure () })))


);

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
  print (lo, hi, first, second, third, size);
  print (count(none ++ "ab"), (nothing ::Maybe Int ), length (none ::[Int]) );
  putStrLn(describe(Pair lo  hi));
  print(total{-# COLUMN 14 #-}@[]{-# COLUMN 17 #-}@(Int) [1, 2, 3]);
 let {s = "width" := 80 };
  print s;
  print(value s);
  loops ["a", "bc"];
  branches True  0;
  branches False  1;
  guarded False;
  guarded True
}; curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}; curly'show :: (Curly'Shown a, Curly.Show a, Curly.IsString s) => a -> s; curly'show curly'x = Curly.fromString (Curly.show (curly'shown curly'x)); {-# INLINE curly'show #-}; class Curly'Shown a where { curly'shown :: a -> a; curly'shown curly'x = curly'x }; instance {-# OVERLAPPABLE #-} Curly'Shown a; instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text "`#{…}` shows a value, and a string would be shown with its quotes: insert a string with `${…}`; if the quotes are wanted, `${show(…)}`") => Curly'Shown Curly.String; instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text "`#{…}` shows a value, and a character would be shown with its quotes: insert it as a string, `${[c]}`; if the quotes are wanted, `${show(…)}`") => Curly'Shown Curly.Char; curly'try :: Curly.IO (Curly.Either (Curly.IO k) k) -> Curly.IO k; curly'try curly'a = curly'a Curly.>>= Curly.either Curly.id Curly.pure; {-# INLINE curly'try #-}; curly'catch :: Curly.Exception e => Curly.IO (Curly.Either h k) -> (e -> Curly.Maybe h) -> Curly.IO (Curly.Either h k); curly'catch curly'a curly'f = Curly.tryJust curly'f curly'a Curly.>>= Curly.either (\curly'h -> Curly.pure (Curly.Left curly'h)) Curly.pure; {-# INLINE curly'catch #-}
}
