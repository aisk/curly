{-# LINE 1 "Tries.curly" #-}
{-# LANGUAGE GHC2021, LambdaCase, GADTs, TypeFamilies, DataKinds, RoleAnnotations, DerivingStrategies, DerivingVia, DeriveAnyClass, UndecidableInstances, AllowAmbiguousTypes, NoStarIsType, LexicalNegation, OverloadedRecordDot, DuplicateRecordFields, NamedFieldPuns, NoStrict, NoStrictData, NoRebindableSyntax, NoOverloadedLists, NoApplicativeDo, NoMagicHash, NoOverloadedStrings #-}{-# OPTIONS_GHC -Wincomplete-uni-patterns -Wno-name-shadowing #-}{ import qualified Data.Foldable as Curly; import qualified Data.List as Curly (reverse); import qualified Data.Monoid as Curly; import qualified Control.Applicative as Curly; import qualified Control.Exception as Curly (Exception, evaluate, finally, tryJust); import qualified Control.Monad as Curly (join, (=<<), (>>=)); import qualified Data.Either as Curly (Either (..), either); import qualified Data.Function as Curly (id); import qualified Data.Functor as Curly (fmap); import qualified Data.Maybe as Curly (Maybe (..)); import qualified System.IO as Curly (IO); import qualified Data.String as Curly (IsString, String, fromString); import qualified Text.Show as Curly (Show, show); import qualified Data.Char as Curly (Char); import qualified GHC.TypeLits as Curly (TypeError, ErrorMessage (Text));

import Control.Concurrent ( forkIO, killThread, threadDelay);
import Control.Concurrent.MVar ( MVar, newEmptyMVar, putMVar, takeMVar);
import Control.Exception (
  ArithException(..),
  ErrorCall(..),
  Exception,
  SomeException,
  catch,
  evaluate,
  finally,
  getMaskingState,
  throwIO,
  try);

import Data.IORef ( IORef, modifyIORef, newIORef, readIORef, writeIORef);

data Boom =               Boom Int deriving stock (Show);

instance Exception Boom;

data Other =               Other deriving stock (Show);

instance Exception Other; say :: String -> IO ();

   say s                    = putStrLn("  " ++ s); way :: Int -> IO String;




   way n = (curly'join (do {












  say "after";
  pure "reached the end" }) (\curly'k1 -> Curly.join (curly'try (Curly.fmap Curly.Right (do { say "block"; if (n == 1) then Curly.fmap Curly.pure (Curly.evaluate Curly.=<< pure "returned from the block") else do { if (n == 2 || n == 4) then do { throwIO (Boom n) } else Curly.pure (); if (n == 3) then do { throwIO Other } else Curly.pure (); _ <- say "end of the block"; Curly.pure (curly'k1) } }) `curly'catch` (\curly'e2 -> case curly'e2 of { Boom k | Curly.null [] -> Curly.Just (do { say ("caught Boom " Curly.<> curly'show k); _ <- if (k == 4) then do { throwIO Other } else Curly.pure (); Curly.pure (curly'k1) }); _ -> Curly.Nothing })) `Curly.finally` (do { say "finally" })))
); first :: IO ();

    first           = do { curly'for
                [0 .. 4] (\n curly'next1 -> do {
    putStrLn("way " Curly.<> curly'show n);
        r <-try(way n); _ <-
    case  (r) of {
      Right s  -> say s;
      Left (e ::SomeException)  -> say("thrown: " Curly.<> curly'show e)
    }; curly'next1 })
 (Curly.pure ())
}; second :: IO ();



    second           = (case
             0 of { !done -> case
              0 of { !turns -> do {
      closed <-newIORef 0; curly'join (curly'var done (\ !done -> curly'var turns (\ !turns -> do {















           curly'b1 <-readIORef closed; print (done, turns, curly'b1); case
          0 of { !n -> case
               0 of { !caught -> curly'join (curly'var caught (\ !caught -> curly'var n (\ !n -> do {















         curly'b2 <-readIORef closed; print (n, caught, curly'b2) }))) (\curly'k1 -> curly'while (\curly'next2 -> curly'var caught (\ !caught -> curly'var n (\ !n -> case curly'set n (n + 1) of { !n -> Curly.join (curly'try (Curly.fmap Curly.Right (do { if (n == 2) then do { throwIO (Boom n) } else Curly.pure (); if (n == 4) then do { throwIO Other } else Curly.pure (); _ <- say ("while " Curly.<> curly'show n); Curly.pure (curly'next2 caught n) }) `curly'catch` (\curly'e3 -> case curly'e3 of { Boom k | Curly.null [] -> Curly.Just (case curly'set caught (caught + k) of { !caught -> Curly.pure (curly'next2 caught n) }); _ -> Curly.Nothing }) `curly'catch` (\(e :: Other) -> Curly.Just (do { say ("leaving at " Curly.<> curly'show n Curly.<> ": " Curly.<> curly'show e); Curly.pure (curly'k1 caught n) }))) `Curly.finally` (do { modifyIORef closed (\c -> c + 1) })) }))) caught n) } } }))) (\curly'k1 -> curly'for [1 .. 6] (\n curly'next2 -> curly'var done (\ !done -> curly'var turns (\ !turns -> case curly'set turns (turns + 1) of { !turns -> Curly.join (curly'try (Curly.fmap Curly.Right (if (n == 2) then Curly.pure (curly'next2 done turns) else do { if (n == 3) then do { throwIO (Boom n) } else Curly.pure (); if (n == 5) then Curly.pure (curly'k1 done turns) else do { _ <- say ("turn " Curly.<> curly'show n); Curly.pure (case curly'set done (done + 1) of { !done -> curly'next2 done turns }) } }) `curly'catch` (\curly'e4 -> case curly'e4 of { Boom k | Curly.null [] -> Curly.Just (do { say ("caught " Curly.<> curly'show k); Curly.pure (curly'next2 done turns) }); _ -> Curly.Nothing })) `Curly.finally` (do { modifyIORef closed (\c -> c + 1) })) }))) (\ !done !turns -> curly'k1 done turns) done turns) } } }
); third :: IO ();



    third           = do {
      a <-(curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<< pure (div 10 2)) `curly'catch` (\(e :: ArithException) -> Curly.Just (do {
    say("caught " Curly.<> curly'show e);
    pure 0 })))
   );
      b <-(curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<< pure (div 1 0)) `curly'catch` (\(e :: ArithException) -> Curly.Just (do {
    say("caught " Curly.<> curly'show e);
    pure(-1) })))
   );
  print (a, b);
      xs <-(curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<< pure [1, div 1 0, 3]) `curly'catch` (\(_ :: ArithException) -> Curly.Just (pure []))));
  print(length xs);
      r <-try(evaluate(sum xs));
  case  (r) of {
    Left DivideByZero  -> say "the element throws where it is used";
    Left e  -> say("other: " Curly.<> curly'show e);
    Right n  -> say("sum " Curly.<> curly'show n)
  }
}; pick :: Int -> IO String;




   pick n =
 (curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<<
    case  (n) of {
      0 -> throwIO(Boom 0);
      1 -> throwIO(Boom 1);
      2 -> throwIO Other;
      3 -> throwIO(ErrorCall "three");
      _ -> pure "no exception"
    })
    `curly'catch` (\curly'e1 -> case curly'e1 of { Boom 0 | Curly.null [] -> Curly.Just
   (pure "the pattern Boom(0)"); _ -> Curly.Nothing })
    `curly'catch` (\(_ :: Boom) -> Curly.Just (do {
    say "second clause, throws Other";
    throwIO Other }))
    `curly'catch` (\(_ :: Other) -> Curly.Just
   (pure "the clause for Other"))
    `curly'catch` (\(e :: SomeException) -> Curly.Just (do {
    say("every exception: " Curly.<> curly'show e);
    throwIO e })))

); only :: Int -> IO ();

   only n =
 (curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<< throwIO (Boom n)) `curly'catch` (\curly'e1 -> case curly'e1 of { Boom 7 | Curly.null [] -> Curly.Just (say "seven"); _ -> Curly.Nothing }))
); fourth :: IO ();

    fourth           = do { curly'for
                [0 .. 4] (\n curly'next1 -> do {
        r <-try(pick n); _ <-
    case  (r) of {
      Right s  -> say s;
      Left (e ::SomeException)  -> say("passed on: " Curly.<> curly'show e)
    }; curly'next1 })
 (Curly.pure ());
      r <-try(only 8);
  case  (r) of {
    Left(Boom k)  -> say("Boom " Curly.<> curly'show k Curly.<> " passed");
    Right _  -> say "caught"
  };
  only 7
}; nested :: Int -> IO String;



   nested n = (curly'join


















 (pure "from the end") (\curly'k1 -> Curly.join (curly'try (Curly.fmap Curly.Right (Curly.join (curly'try (Curly.fmap Curly.Right (if (n == 1) then Curly.fmap (\curly'r -> Curly.pure (Curly.pure (curly'r))) (Curly.evaluate Curly.=<< pure "from the inner block") else do { if (n == 2) then do { throwIO (Boom 2) } else Curly.pure (); if (n == 3) then do { throwIO Other } else Curly.pure (); _ <- say "inner block"; Curly.pure (do { _ <- say "between"; Curly.pure (curly'k1) }) }) `curly'catch` (\curly'e3 -> case curly'e3 of { Boom k | Curly.null [] -> Curly.Just (do { say ("inner clause " Curly.<> curly'show k); Curly.fmap (\curly'r -> Curly.pure (Curly.pure (curly'r))) (Curly.evaluate Curly.=<< pure "from the inner clause") }); _ -> Curly.Nothing })) `Curly.finally` (do { say "inner finally" }))) `curly'catch` (\(_ :: Other) -> Curly.Just (do { _ <- say "outer clause"; Curly.pure (curly'k1) }))) `Curly.finally` (do { say "outer finally" })))
); fifth :: IO ();

    fifth           = (do { curly'for
                [0 .. 3] (\n curly'next1 -> do {
curly'b3 <- nested n; _ <- say curly'b3; curly'next1 })
 (Curly.pure ()); case
              0 of { !count -> curly'join (curly'var count (\ !count ->














  print count)) (\curly'k1 -> curly'for [1 .. 4] (\n curly'next2 -> curly'var count (\ !count -> Curly.join (((Curly.join (((if (n == 2) then Curly.pure (Curly.pure (curly'next2 count)) else if (n == 4) then Curly.pure (Curly.pure (curly'k1 count)) else do { _ <- say ("turn " Curly.<> curly'show n); Curly.pure (Curly.pure (case curly'set count (count + 1) of { !count -> curly'next2 count })) })) `Curly.finally` (do { say ("inner finally " Curly.<> curly'show n) })))) `Curly.finally` (do { say ("outer finally " Curly.<> curly'show n) })))) (\ !count -> curly'k1 count) count) } }
); parseAll :: [String] -> IO ([Int], Int);



   parseAll inputs = (case
            0 of { !bad -> curly'join (\
      ns -> curly'var bad (\ !bad ->








  pure (ns, bad))) (\curly'k1 -> case [] of { !curly'acc1 -> curly'for inputs (\w curly'next2 -> curly'var bad (\ !bad -> curly'var curly'acc1 (\ !curly'acc1 -> curly'join (\n -> curly'var bad (\ !bad -> curly'var curly'acc1 (\ !curly'acc1 -> case curly'yield curly'acc1 n of { !curly'acc1 -> curly'next2 bad curly'acc1 }))) (\curly'k4 -> Curly.join (curly'try (Curly.fmap Curly.Right (do { curly'v4 <- Curly.evaluate Curly.=<< evaluate (read @Int w); Curly.pure (curly'k4 (curly'v4) bad curly'acc1) }) `curly'catch` (\(_ :: ErrorCall) -> Curly.Just (case curly'set bad (bad + 1) of { !bad -> if (w == "skip") then Curly.pure (curly'next2 bad curly'acc1) else case curly'yield curly'acc1 (-1) of { !curly'acc1 -> Curly.pure (curly'next2 bad curly'acc1) } })))))))) (\ !bad !curly'acc1 -> curly'k1 (curly'collect curly'acc1) bad) bad curly'acc1 }) }
); drain :: IORef [Int] -> IO [Int];

   drain queue = do {
      out <-(case [] of { !curly'acc2 -> curly'while (\curly'next1 -> curly'var curly'acc2 (\ !curly'acc2 -> do {
        xs <-readIORef queue; curly'join (\
        x -> curly'var curly'acc2 (\ !curly'acc2 -> case














    curly'yield curly'acc2 x of { !curly'acc2 -> curly'next1 curly'acc2 })) (\curly'k2 -> Curly.join (curly'try (Curly.fmap Curly.Right (case (xs) of { [] -> Curly.pure (Curly.pure (curly'collect curly'acc2)); (y : more) -> do { writeIORef queue more; if (y < 0) then do { throwIO (Boom y) } else Curly.pure (); do { curly'v2 <- Curly.evaluate Curly.=<< pure y; Curly.pure (curly'k2 (curly'v2) curly'acc2) } } }) `curly'catch` (\curly'e3 -> case curly'e3 of { Boom k | Curly.null [] -> Curly.Just (case curly'yield curly'acc2 (k * 100) of { !curly'acc2 -> Curly.pure (curly'next1 curly'acc2) }); _ -> Curly.Nothing })) `Curly.finally` (do { say ("looked at " Curly.<> curly'show (length xs)) }))) })) curly'acc2 }
   );
  pure out
}; masks :: IO ();





    masks           =
 (curly'try (Curly.fmap Curly.Right (do {
       curly'b4 <-getMaskingState; say ("block: " Curly.<> curly'show curly'b4); Curly.evaluate Curly.=<<
    throwIO Other })
    `curly'catch` (\(_ :: Other) -> Curly.Just (do {
        curly'b5 <-getMaskingState; say ("clause: " Curly.<> curly'show curly'b5) })))
    `Curly.finally` (do {
         curly'b6 <-getMaskingState; say ("finally: " Curly.<> curly'show curly'b6) })

); worker :: MVar () -> MVar String -> IO ();

   worker started              notes =
 (curly'try (Curly.fmap Curly.Right (do {
    putMVar started  (); Curly.evaluate Curly.=<<
    threadDelay 10000000 })
    `curly'catch` (\(e :: SomeException) -> Curly.Just (do {
    putMVar notes ("clause: " Curly.<> curly'show e);
    throwIO e })))
    `Curly.finally` (do {
    putMVar notes  "finally" })

); replaced :: IO ();

    replaced           =
 (((Curly.evaluate Curly.=<< throwIO Other)) `Curly.finally` (do { throwIO (Boom 9) })
); seventh :: IO ();

    seventh           = do {
  masks;
      started <-newEmptyMVar;
      notes <-newEmptyMVar;
      thread <-forkIO(worker started  notes);
  takeMVar started;
  killThread thread;
curly'b7 <- takeMVar notes; say curly'b7;
curly'b8 <- takeMVar notes; say curly'b8;
      r <-try replaced;
  case  (r) of {
    Left(Boom k)  -> say("Boom " Curly.<> curly'show k Curly.<> " has replaced Other");
    Right _  -> say "nothing thrown"
  }
}; attempt :: Int -> IO Int;



   attempt n                = Curly.join (curly'try (Curly.fmap Curly.Right
 (if (n < 0) then Curly.fmap Curly.pure (Curly.evaluate Curly.=<< pure 0) else Curly.fmap Curly.pure (Curly.evaluate Curly.=<<
  evaluate(div 100  n)))
  `curly'catch` (\curly'e1 -> case curly'e1 of { DivideByZero | Curly.null [] -> Curly.Just (Curly.fmap Curly.pure
 (pure(-1))); _ -> Curly.Nothing }))); eighth :: IO ();


    eighth           = do {
curly'b9 <- attempt (-5); curly'b10 <- attempt 0; curly'b11 <- attempt 7; print (curly'b9, curly'b10, curly'b11);
      both <-mapM (\n -> curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<< evaluate (div 10 n)) `curly'catch` (\(_ :: ArithException) -> Curly.Just (pure 0)))) [0, 5];
  print both;
curly'b12 <- (curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<< evaluate (length (show (div 1 0)))) `curly'catch` (\(_ :: ArithException) -> Curly.Just (pure (-1))))); print (curly'b12 + 1);
      tens <-(curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<<
    pure(map (\k ->(if (k > 1) then     k * 10 else k))[1, 2]))
    `curly'catch` (\(_ :: ArithException) -> Curly.Just
   (pure [])))
   );
  print tens
}; compute :: Int -> IO Int;



   compute n = do {
  say("compute " Curly.<> curly'show n);
  if (n == 0) then do { throwIO (Boom 0) } else Curly.pure ();
  pure(div 100  n)
}; guarded :: Int -> Maybe Int -> IO Int;

   guarded n       m = (curly'join











 (pure(-2)) (\curly'k1 -> Curly.join (curly'try (Curly.fmap Curly.Right (case m of { Just k -> do { say ("has " Curly.<> curly'show k); Curly.fmap Curly.pure (Curly.evaluate Curly.=<< pure (div k n)) }; _ -> Curly.fmap Curly.pure (Curly.evaluate Curly.=<< compute n) }) `curly'catch` (\curly'e2 -> case curly'e2 of { Boom _ | Curly.null [] -> Curly.Just (do { _ <- say "caught Boom"; Curly.pure (curly'k1) }); _ -> Curly.Nothing }) `curly'catch` (\(e :: ArithException) -> Curly.Just (do { _ <- say ("caught " Curly.<> curly'show e); Curly.pure (curly'k1) }))) `Curly.finally` (do { say "finally" })))
); ninth :: IO ();

    ninth           = do {
curly'b13 <- guarded 5 Nothing; print curly'b13;
curly'b14 <- guarded 0 Nothing; print curly'b14;
curly'b15 <- guarded 5 (Just 50); print curly'b15;
curly'b16 <- guarded 0 (Just 50); print curly'b16
}; tenth :: IO ();



    tenth           = do {
      r <-(try (do { evaluate (div 1 0) }));
  case  (r) of {
    Left DivideByZero  -> say "try with a block alone is the function";
    Left e  -> say("other: " Curly.<> curly'show e);
    Right n  -> say("no exception: " Curly.<> curly'show n)
  };
  catch(throwIO Other)  (\(e::Other) -> do { say ("the function catch: " Curly.<> curly'show e) });
  finally(say "the function finally: first") (say "the function finally: second");
 let {try = 1;
      catch = 2;
      finally = 3 };
  print(try + catch + finally)
}; total :: [String] -> IO Int;



   total inputs = (case
            0 of { !sum -> do {
      part <-(curly'try (Curly.fmap Curly.Right (case
            0 of { !t -> curly'for
                  inputs (\s curly'next2 -> curly'var t (\ !t -> do {
  curly'b17 <-evaluate(read @Int s); case curly'set t (t + curly'b17) of { !t -> curly'next2 t } })) (\ !t -> Curly.evaluate Curly.=<<

    pure t) t })
    `curly'catch` (\(_ :: ErrorCall) -> Curly.Just (do {
    say "not a number";
    pure 0 })))
   ); case curly'set sum
       (sum + part) of { !sum ->
  pure sum } } }
); choose :: Int -> IO String;


   choose n = (curly'join (\
      s ->











  pure("value: " ++ s)) (\curly'k1 -> if (n > 0) then Curly.join (curly'try (Curly.fmap Curly.Right (if (n == 3) then Curly.fmap Curly.pure (Curly.evaluate Curly.=<< pure "three leaves") else do { curly'v2 <- Curly.evaluate Curly.=<< evaluate (show (div 12 (n - 1))); Curly.pure (do { curly'v1 <- Curly.pure curly'v2; curly'k1 (curly'v1) }) }) `curly'catch` (\(e :: ArithException) -> Curly.Just (do { curly'v2 <- pure ("" Curly.<> curly'show e); Curly.pure (do { curly'v1 <- Curly.pure curly'v2; curly'k1 (curly'v1) }) }))) `Curly.finally` (do { say ("finally " Curly.<> curly'show n) })) else do { curly'v1 <- pure "not positive"; curly'k1 (curly'v1) })
); inner :: Int -> IO Int;


   inner n =
 (Curly.join (curly'try (Curly.fmap Curly.Right
   (Curly.join (curly'try (Curly.fmap Curly.Right
     (if (n == 1) then Curly.fmap (\curly'r -> Curly.pure (Curly.pure (curly'r))) (Curly.evaluate Curly.=<< pure 100) else do { curly'v2 <- Curly.evaluate Curly.=<<
      evaluate(div 10  n); Curly.pure (Curly.fmap Curly.pure (Curly.pure curly'v2)) })
      `curly'catch` (\curly'e2 -> case curly'e2 of { Boom k | Curly.null [] -> Curly.Just (do { curly'v2 <- Curly.evaluate Curly.=<<
      pure k; Curly.pure (Curly.fmap Curly.pure (Curly.pure curly'v2)) }); _ -> Curly.Nothing }))
      `Curly.finally` (do {
      say "inner finally" })))

    `curly'catch` (\curly'e1 -> case curly'e1 of { DivideByZero | Curly.null [] -> Curly.Just (do {
    say "the outer clause has it"; Curly.fmap Curly.pure
   (pure(-1)) }); _ -> Curly.Nothing }))
    `Curly.finally` (do {
    say "outer finally" }))

); logged :: IO () -> IO ();



   logged act = (curly'join






 (say "done") (\curly'k1 -> Curly.join (curly'try (Curly.fmap Curly.Right (do { _ <- act; Curly.pure (curly'k1) }) `curly'catch` (\(e :: Boom) -> Curly.Just (do { say ("failed: " Curly.<> curly'show e); _ <- throwIO e; Curly.pure (curly'k1) })))))
); thrower :: [Int] -> IO Int;

   thrower xs = (case
             0 of { !seen -> curly'join (curly'var seen (\ !seen ->














  pure seen)) (\curly'k1 -> curly'for xs (\x curly'next2 -> curly'var seen (\ !seen -> curly'join (curly'var seen (\ !seen -> do { _ <- say "behind the try"; curly'next2 seen })) (\curly'k4 -> Curly.join (curly'try (Curly.fmap Curly.Right (if (x == 0) then Curly.pure (curly'next2 seen) else do { say ("at " Curly.<> curly'show x); _ <- throwIO (Boom x); Curly.pure (curly'k4 seen) }) `curly'catch` (\curly'e5 -> case curly'e5 of { Boom k | Curly.null [] -> Curly.Just (if (k > 3) then Curly.pure (curly'k1 seen) else case curly'set seen (seen + k) of { !seen -> Curly.pure (curly'k4 seen) }); _ -> Curly.Nothing }) `curly'catch` (\(e :: Other) -> Curly.Just (do { say "another"; _ <- throwIO e; Curly.pure (curly'k4 seen) }))))))) (\ !seen -> curly'k1 seen) seen) }
);



data Pair = Pair Int  Int; risky :: Int -> IO ();

   risky n                 = if (n > 0) then throwIO (Boom n) else pure (); deep :: Int -> IO ();

   deep n = (curly'join





















 (say "end") (\curly'k1 -> Curly.join (curly'try (Curly.fmap Curly.Right (do { risky n; _ <- say "nothing thrown"; Curly.pure (curly'k1) }) `curly'catch` (\curly'e2 -> case curly'e2 of { Boom a | Curly.null [] -> Curly.Just (do { _ <- curly'for [Pair a 0, Pair a 1] (\curly'x3 curly'next3 -> case curly'x3 of { Pair p q | Curly.null (Curly.concat [[]]) -> do { _ <- curly'for [Pair p q] (\curly'x5 curly'next5 -> case curly'x5 of { Pair r s | Curly.null (Curly.concat [[], []]) -> case Pair (r + s) 0 of { Pair t u | Curly.null (Curly.concat [[], [], []]) -> curly'join (do { _ <- say ("turn " Curly.<> curly'show r Curly.<> " " Curly.<> curly'show s); curly'next5 }) (\curly'k7 -> Curly.join (curly'try (Curly.fmap Curly.Right (do { risky (t + u - 1); _ <- say "inner: nothing thrown"; Curly.pure (curly'k7) }) `curly'catch` (\curly'e8 -> case curly'e8 of { Boom b | Curly.null (Curly.concat [[], [], [], []]) -> Curly.Just (curly'join (do { _ <- say ("behind the deep one: " Curly.<> curly'show b); Curly.pure (curly'k7) }) (\curly'k9 -> Curly.join (curly'try (Curly.fmap Curly.Right (do { _ <- risky (b + 1); Curly.pure (curly'k9) }) `curly'catch` (\curly'e10 -> case curly'e10 of { Boom c | Curly.null (Curly.concat [[], [], [], [], []]) -> Curly.Just (do { _ <- say ("deep " Curly.<> curly'show c); Curly.pure (curly'k9) }); _ -> Curly.Nothing }))))); _ -> Curly.Nothing })))); _ -> curly'next5 }; _ -> curly'next5 }) (Curly.pure ()); curly'next3 }; _ -> curly'next3 }) (Curly.pure ()); Curly.pure (curly'k1) }); _ -> Curly.Nothing }))))
); main :: IO ();

    main           = do {
  putStrLn "1";
  first;
  putStrLn "2";
  second;
  putStrLn "3";
  third;
  putStrLn "4";
  fourth;
  putStrLn "5";
  fifth;
  putStrLn "6";
curly'b18 <- parseAll ["1", "x", "skip", "22"]; print curly'b18;
  curly'b19 <-newIORef [3, -2, 5]; curly'b20 <- drain curly'b19; print curly'b20;
  putStrLn "7";
  seventh;
  putStrLn "8";
  eighth;
  putStrLn "9";
  ninth;
  putStrLn "10";
  tenth;
  putStrLn "11";
curly'b21 <- total ["1", "2", "3"]; print curly'b21;
curly'b22 <- total ["1", "x", "3"]; print curly'b22;
  putStrLn "12"; curly'for
                [0 .. 3] (\n curly'next1 -> do {
curly'b23 <- choose n; _ <- say curly'b23; curly'next1 })
 (Curly.pure ());
  putStrLn "13";
curly'b24 <- inner 0; print curly'b24;
curly'b25 <- inner 1; print curly'b25;
curly'b26 <- inner 2; print curly'b26;
  putStrLn "14";
  logged(say "fine");
      r <-try(logged(throwIO(Boom 7)));
  case  (r) of {
    Right ()    -> say "not thrown";
    Left(Boom k)  -> say("thrown again: " Curly.<> curly'show k)
  };
curly'b27 <- thrower [1, 0, 2, 5, 1]; print curly'b27;
  putStrLn "15";
  deep 0;
  deep 1
}; curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}; curly'yield :: [a] -> a -> [a]; curly'yield curly's curly'x = curly'x : curly's; {-# INLINE curly'yield #-}; curly'collect :: [a] -> [a]; curly'collect curly's = Curly.reverse curly's; {-# INLINE curly'collect #-}; curly'show :: (Curly'Shown a, Curly.Show a, Curly.IsString s) => a -> s; curly'show curly'x = Curly.fromString (Curly.show (curly'shown curly'x)); {-# INLINE curly'show #-}; class Curly'Shown a where { curly'shown :: a -> a; curly'shown curly'x = curly'x }; instance {-# OVERLAPPABLE #-} Curly'Shown a; instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text "`#{…}` shows a value, and a string would be shown with its quotes: insert a string with `${…}`; if the quotes are wanted, `${show(…)}`") => Curly'Shown Curly.String; instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text "`#{…}` shows a value, and a character would be shown with its quotes: insert it as a string, `${[c]}`; if the quotes are wanted, `${show(…)}`") => Curly'Shown Curly.Char; curly'try :: Curly.IO (Curly.Either (Curly.IO k) k) -> Curly.IO k; curly'try curly'a = curly'a Curly.>>= Curly.either Curly.id Curly.pure; {-# INLINE curly'try #-}; curly'catch :: Curly.Exception e => Curly.IO (Curly.Either h k) -> (e -> Curly.Maybe h) -> Curly.IO (Curly.Either h k); curly'catch curly'a curly'f = Curly.tryJust curly'f curly'a Curly.>>= Curly.either (\curly'h -> Curly.pure (Curly.Left curly'h)) Curly.pure; {-# INLINE curly'catch #-}
}
