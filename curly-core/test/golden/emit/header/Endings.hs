{-# LINE 1 "Endings.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{ import qualified Data.Foldable as Curly; import qualified Data.Monoid as Curly; import qualified Control.Applicative as Curly; import qualified Control.Exception as Curly (Exception, finally, tryJust); import qualified Control.Monad as Curly (join, (>>=)); import qualified Data.Either as Curly (Either (..), either); import qualified Data.Function as Curly (id); import qualified Data.Functor as Curly (fmap); import qualified Data.Maybe as Curly (Maybe (..)); import qualified System.IO as Curly (IO); import qualified Data.String as Curly (IsString, String, fromString); import qualified Text.Show as Curly (Show, show); import qualified Data.Char as Curly (Char); import qualified GHC.TypeLits as Curly (TypeError, ErrorMessage (Text));



import Control.Exception ( ErrorCall(ErrorCall), throwIO); lo :: Int; hi :: Bool;

   ((lo, hi)::(Int, Bool))= (1, True); first :: Int; second :: Bool; third :: [Char];

   (((first, _), !second, (third))::((Int, String), Bool, [Char]))= ((2, "x"), False, "c"); none :: forall a. [a]; nothing :: forall b. Maybe b;

    (none, nothing)                  = ([], Nothing); size :: Int; count :: forall c. [c] -> Int;

    (size, count)                    = (3, length);

data Pair
  a
  b =
                      Pair a  b deriving stock (Eq, Show);


data Setting =               String := Int deriving stock (Show);

class                    Show a => Described a where { describe :: a -> String

};

instance (                           Show a,  Show b) => Described (Pair a b) where {
     describe x  = "<" ++ show x  ++ ">"
}; total :: forall t n. (Foldable t, Num n) => t n -> n;

   total



  xs



  = sum xs; value :: Setting -> Int;

   value s =
(let {_ := v = s } in
  v
); note :: String -> IO Int;

   note s = do {
  putStrLn s;
  pure(length s)
}; loops :: [String] -> IO ();

   loops xs = (do { curly'for
                xs (\x curly'next1 -> do {
        _ <-note x; curly'next1 })
 (Curly.pure ()); case
          0 of { !n -> curly'while (\curly'next1 -> curly'var n (\ !n -> if
        (n < 2) then case curly'set n
       (n + 1) of { !n -> do {
        _ <-note("turn " Curly.<> curly'show n); curly'next1 n } } else

  putStrLn "loops done")) n } }
); branches :: Bool -> Int -> IO ();

   branches c        n = (curly'join (curly'join (curly'join













 (putStrLn "branches done") (\curly'k1 -> case (n) of { 0 -> do { _ <- note "zero"; curly'k1 }; _ -> do { putStrLn "not zero"; curly'k1 } })) (\curly'k1 -> if (c) then do { putStrLn "then"; _ <- note "and then"; curly'k1 } else do { _ <- note "else"; curly'k1 })) (\curly'k1 -> if (c) then do { _ <- note "yes"; curly'k1 } else curly'k1)
); guarded :: Bool -> IO ();

   guarded c = (curly'join








 (putStrLn "guarded done") (\curly'k1 -> Curly.join (curly'try (Curly.fmap Curly.Right (do { if (c) then do { throwIO (ErrorCall "stop") } else Curly.pure (); _ <- note "tried"; Curly.pure (curly'k1) }) `curly'catch` (\curly'e2 -> case curly'e2 of { ErrorCall m | Curly.null [] -> Curly.Just (do { (_ :: Int) <- note ("caught " ++ m); Curly.pure (curly'k1) }); _ -> Curly.Nothing })) `Curly.finally` (do { _ <- note "finally"; Curly.pure () })))
); main :: IO ();

    main           = do {
  print (lo, hi, first, second, third, size);
  print (count(none ++ "ab"), (nothing ::Maybe Int ), length (none ::[Int]) );
  putStrLn(describe(Pair lo  hi));
  print(total @[] @Int [1, 2, 3]);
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
