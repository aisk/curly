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

data Boom =               Boom Int deriving stock ({-# COLUMN 20 #-}Show);

instance Exception Boom;

data Other =               Other deriving stock ({-# COLUMN 21 #-}Show);

instance Exception Other;

   say :: String ->IO (  );{-# COLUMN 4 #-}say s                    = putStrLn("  " ++ s);




   way :: Int ->IO String;{-# COLUMN 4 #-}way n = (curly'join (do {












  say "after";
  pure "reached the end" }) (\curly'k1 ->
{-# LINE 33 "Tries.curly" #-}
  Curly.join ({-# COLUMN 3 #-}curly'try (Curly.fmap Curly.Right (do {
    say "block";
    if (n == 1) then Curly.fmap Curly.pure (Curly.evaluate Curly.=<<{-# COLUMN 26 #-}pure "returned from the block") else do {
    if (n == 2 || n == 4) then do {{-# COLUMN 29 #-}throwIO(Boom n)  } else Curly.pure ();
    if (n == 3) then do {{-# COLUMN 19 #-}throwIO Other  } else Curly.pure (); _ <-
    say "end of the block"; Curly.pure (curly'k1) } })
    `curly'catch` (\curly'e2 -> case curly'e2 of {{-# COLUMN 12 #-}Boom k | Curly.null [] -> Curly.Just (do {
    say("caught Boom " Curly.<>{-# COLUMN 22 #-}curly'show{-# COLUMN 24 #-}k); _ <-
    if (k == 4) then do {{-# COLUMN 19 #-}throwIO Other  } else Curly.pure (); Curly.pure (curly'k1) }); _ -> Curly.Nothing }))
    `Curly.finally` (do {
    say "finally" })))



);

    first ::{-# COLUMN 12 #-}IO (  );{-# COLUMN 5 #-}first           = do { curly'for
                [0 .. 4] (\{-# COLUMN 12 #-}n curly'next1 -> do {
    putStrLn("way " Curly.<>{-# COLUMN 19 #-}curly'show{-# COLUMN 21 #-}n);
        r <-try(way n); _ <-
    case  (r) of {
      Right s  -> say s;
      Left (e ::SomeException)  -> say("thrown: " Curly.<>{-# COLUMN 49 #-}curly'show{-# COLUMN 51 #-}e)
    }; curly'next1 })
 (Curly.pure{-# COLUMN 3 #-}())
};



    second ::{-# COLUMN 13 #-}IO (  );{-# COLUMN 5 #-}second           = (case
             0 of {{-# COLUMN 6 #-}!done -> case
              0 of {{-# COLUMN 6 #-}!turns -> do {
      closed <-newIORef 0; curly'join (curly'var done (\ !done -> curly'var turns (\ !turns -> do {















           curly'b1 <-readIORef closed;{-# COLUMN 3 #-}print (done, turns, curly'b1          ); case
          0 of {{-# COLUMN 6 #-}!n -> case
               0 of {{-# COLUMN 6 #-}!caught -> curly'join (curly'var caught (\ !caught -> curly'var n (\ !n -> do {















         curly'b2 <-readIORef closed;{-# COLUMN 3 #-}print (n, caught, curly'b2          ) }))) (\curly'k1 -> curly'while (\curly'next2 -> curly'var caught (\ !caught -> curly'var n (\ !n -> case curly'set n
{-# LINE 85 "Tries.curly" #-}
       (n + 1) of {{-# COLUMN 4 #-}!n ->
    Curly.join ({-# COLUMN 5 #-}curly'try (Curly.fmap Curly.Right (do {
      if (n == 2) then do {{-# COLUMN 21 #-}throwIO(Boom n)  } else Curly.pure ();
      if (n == 4) then do {{-# COLUMN 21 #-}throwIO Other  } else Curly.pure (); _ <-
      say("while " Curly.<>{-# COLUMN 18 #-}curly'show{-# COLUMN 20 #-}n); Curly.pure (curly'next2 caught n) })
      `curly'catch` (\curly'e3 -> case curly'e3 of {{-# COLUMN 14 #-}Boom k | Curly.null [] -> Curly.Just (case curly'set caught
              (caught + k) of {{-# COLUMN 6 #-}!caught -> Curly.pure (curly'next2 caught n) }); _ -> Curly.Nothing })
      `curly'catch` (\({-# COLUMN 14 #-}e::Other) -> Curly.Just (do {
      say("leaving at " Curly.<>{-# COLUMN 23 #-}curly'show{-# COLUMN 25 #-}n Curly.<>{-# COLUMN 26 #-}": " Curly.<>{-# COLUMN 29 #-}curly'show{-# COLUMN 31 #-}e); Curly.pure (curly'k1 caught n) })))

      `Curly.finally` (do {
      modifyIORef closed(\c -> c + 1) })) }))) caught n) } } }))) (\curly'k1 -> curly'for
{-# LINE 66 "Tries.curly" #-}
                [1 .. 6] (\{-# COLUMN 12 #-}n curly'next2 -> curly'var done (\ !done -> curly'var turns (\ !turns -> case curly'set turns
           (turns + 1) of {{-# COLUMN 4 #-}!turns ->
    Curly.join ({-# COLUMN 5 #-}curly'try (Curly.fmap Curly.Right
     (if (n == 2) then Curly.pure (curly'next2 done turns) else do {
      if (n == 3) then do {{-# COLUMN 21 #-}throwIO(Boom n)  } else Curly.pure ();
      if (n == 5) then Curly.pure (curly'k1 done turns) else do { _ <-
      say("turn " Curly.<>{-# COLUMN 17 #-}curly'show{-# COLUMN 19 #-}n); Curly.pure (case curly'set done






          (done + 1) of {{-# COLUMN 4 #-}!done -> curly'next2 done turns }) } })
{-# LINE 73 "Tries.curly" #-}
      `curly'catch` (\curly'e4 -> case curly'e4 of {{-# COLUMN 14 #-}Boom k | Curly.null [] -> Curly.Just (do {
      say("caught " Curly.<>{-# COLUMN 19 #-}curly'show{-# COLUMN 21 #-}k); Curly.pure (curly'next2 done turns) }); _ -> Curly.Nothing }))

      `Curly.finally` (do {
      modifyIORef closed(\c -> c + 1) })) }))) (\ !done !turns -> curly'k1 done turns) done turns) } } }






















);



    third ::{-# COLUMN 12 #-}IO (  );{-# COLUMN 5 #-}third           = do {
      a <-(curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<<{-# COLUMN 18 #-}pure(div 10  2))   `curly'catch` (\({-# COLUMN 44 #-}e::ArithException) -> Curly.Just (do {
    say("caught " Curly.<>{-# COLUMN 17 #-}curly'show{-# COLUMN 19 #-}e);
    pure 0 })))
   );
      b <-(curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<<{-# COLUMN 18 #-}pure(div 1  0))   `curly'catch` (\({-# COLUMN 43 #-}e::ArithException) -> Curly.Just (do {
    say("caught " Curly.<>{-# COLUMN 17 #-}curly'show{-# COLUMN 19 #-}e);
    pure(-1) })))
   );
  print (a, b);
      xs <-(curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<<{-# COLUMN 19 #-}pure [1, div 1  0 , 3])   `curly'catch` (\({-# COLUMN 52 #-}_::ArithException) -> Curly.Just ({-# COLUMN 73 #-}pure []))));
  print(length xs);
      r <-try(evaluate(sum xs));
  case  (r) of {
    Left DivideByZero  -> say "the element throws where it is used";
    Left e  -> say("other: " Curly.<>{-# COLUMN 28 #-}curly'show{-# COLUMN 30 #-}e);
    Right n  -> say("sum " Curly.<>{-# COLUMN 26 #-}curly'show{-# COLUMN 28 #-}n)
  }
};




   pick :: Int ->IO String;{-# COLUMN 4 #-}pick n =
 (curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<<
    case  (n) of {
      0 -> throwIO(Boom 0);
      1 -> throwIO(Boom 1);
      2 -> throwIO Other;
      3 -> throwIO(ErrorCall "three");
      _ -> pure "no exception"
    })
    `curly'catch` (\curly'e1 -> case curly'e1 of {{-# COLUMN 12 #-}Boom 0 | Curly.null [] -> Curly.Just
   (pure "the pattern Boom(0)"); _ -> Curly.Nothing })
    `curly'catch` (\({-# COLUMN 12 #-}_::Boom) -> Curly.Just (do {
    say "second clause, throws Other";
    throwIO Other }))
    `curly'catch` (\({-# COLUMN 12 #-}_::Other) -> Curly.Just
   (pure "the clause for Other"))
    `curly'catch` (\({-# COLUMN 12 #-}e::SomeException) -> Curly.Just (do {
    say("every exception: " Curly.<>{-# COLUMN 27 #-}curly'show{-# COLUMN 29 #-}e);
    throwIO e })))

);

   only :: Int ->IO (  );{-# COLUMN 4 #-}only n =
 (curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<<{-# COLUMN 9 #-}throwIO(Boom n))   `curly'catch` (\curly'e1 -> case curly'e1 of {{-# COLUMN 35 #-}Boom 7 | Curly.null [] -> Curly.Just ({-# COLUMN 46 #-}say "seven"); _ -> Curly.Nothing }))
);

    fourth ::{-# COLUMN 13 #-}IO (  );{-# COLUMN 5 #-}fourth           = do { curly'for
                [0 .. 4] (\{-# COLUMN 12 #-}n curly'next1 -> do {
        r <-try(pick n); _ <-
    case  (r) of {
      Right s  -> say s;
      Left (e ::SomeException)  -> say("passed on: " Curly.<>{-# COLUMN 52 #-}curly'show{-# COLUMN 54 #-}e)
    }; curly'next1 })
 (Curly.pure{-# COLUMN 3 #-}());
      r <-try(only 8);
  case  (r) of {
    Left(Boom k)  -> say("Boom " Curly.<>{-# COLUMN 32 #-}curly'show{-# COLUMN 34 #-}k Curly.<>{-# COLUMN 35 #-}" passed");
    Right _  -> say "caught"
  };
  only 7
};



   nested :: Int ->IO String;{-# COLUMN 4 #-}nested n = (curly'join


















 (pure "from the end") (\curly'k1 ->
{-# LINE 172 "Tries.curly" #-}
  Curly.join ({-# COLUMN 3 #-}curly'try (Curly.fmap Curly.Right
   (Curly.join ({-# COLUMN 5 #-}curly'try (Curly.fmap Curly.Right
     (if (n == 1) then Curly.fmap (\curly'r -> Curly.pure (Curly.pure (curly'r))) (Curly.evaluate Curly.=<<{-# COLUMN 28 #-}pure "from the inner block") else do {
      if (n == 2) then do {{-# COLUMN 21 #-}throwIO(Boom 2)  } else Curly.pure ();
      if (n == 3) then do {{-# COLUMN 21 #-}throwIO Other  } else Curly.pure (); _ <-
      say "inner block"; Curly.pure (do { _ <-






    say "between"; Curly.pure (curly'k1) }) })
{-# LINE 178 "Tries.curly" #-}
      `curly'catch` (\curly'e3 -> case curly'e3 of {{-# COLUMN 14 #-}Boom k | Curly.null [] -> Curly.Just (do {
      say("inner clause " Curly.<>{-# COLUMN 25 #-}curly'show{-# COLUMN 27 #-}k); Curly.fmap (\curly'r -> Curly.pure (Curly.pure (curly'r))) (Curly.evaluate Curly.=<<
             pure "from the inner clause") }); _ -> Curly.Nothing }))
      `Curly.finally` (do {
      say "inner finally" })))


    `curly'catch` (\({-# COLUMN 12 #-}_::Other) -> Curly.Just (do { _ <-
    say "outer clause"; Curly.pure (curly'k1) })))
    `Curly.finally` (do {
    say "outer finally" })))


);

    fifth ::{-# COLUMN 12 #-}IO (  );{-# COLUMN 5 #-}fifth           = (do { curly'for
                [0 .. 3] (\{-# COLUMN 12 #-}n curly'next1 -> do {
curly'b3 <-{-# COLUMN 9 #-}nested n; _ <-{-# COLUMN 5 #-}say curly'b3; curly'next1 })
 (Curly.pure{-# COLUMN 3 #-}()); case
              0 of {{-# COLUMN 6 #-}!count -> curly'join (curly'var count (\ !count ->














  print count)) (\curly'k1 -> curly'for
{-# LINE 198 "Tries.curly" #-}
                [1 .. 4] (\{-# COLUMN 12 #-}n curly'next2 -> curly'var count (\ !count ->
    Curly.join ({-# COLUMN 5 #-}(
     (Curly.join ({-# COLUMN 7 #-}(
       (if (n == 2) then Curly.pure (Curly.pure (curly'next2 count)) else
        if (n == 4) then Curly.pure (Curly.pure (curly'k1 count)) else do { _ <-
        say("turn " Curly.<>{-# COLUMN 19 #-}curly'show{-# COLUMN 21 #-}n); Curly.pure (Curly.pure (case curly'set count






           (count + 1) of {{-# COLUMN 4 #-}!count -> curly'next2 count })) }))
{-# LINE 204 "Tries.curly" #-}
        `Curly.finally` (do {
        say("inner finally " Curly.<>{-# COLUMN 28 #-}curly'show{-# COLUMN 30 #-}n) }))))

      `Curly.finally` (do {
      say("outer finally " Curly.<>{-# COLUMN 26 #-}curly'show{-# COLUMN 28 #-}n) })))) (\ !count -> curly'k1 count) count) } }




);



   parseAll ::      [String] ->IO ([Int], Int);{-# COLUMN 4 #-}parseAll inputs = (case
            0 of {{-# COLUMN 6 #-}!bad -> curly'join (\
      ns -> curly'var bad (\ !bad ->








  pure (ns, bad))) (\curly'k1 -> case [] of { !curly'acc1 -> curly'for
{-# LINE 219 "Tries.curly" #-}
                          inputs (\{-# COLUMN 22 #-}w curly'next2 -> curly'var bad (\ !bad -> curly'var curly'acc1 (\ !curly'acc1 -> curly'join (\
        n -> curly'var bad (\ !bad -> curly'var curly'acc1 (\ !curly'acc1 -> case





    curly'yield curly'acc1{-# COLUMN 11 #-}n of { !curly'acc1 -> curly'next2 bad curly'acc1 }))) (\curly'k4 ->
{-# LINE 220 "Tries.curly" #-}
             Curly.join ({-# COLUMN 14 #-}curly'try (Curly.fmap Curly.Right (do { curly'v4 <- Curly.evaluate Curly.=<<{-# COLUMN 20 #-}evaluate(read{-# COLUMN 33 #-}@({-# COLUMN 34 #-}Int) w); Curly.pure (curly'k4 (curly'v4) bad curly'acc1) }){-# COLUMN 45 #-}`curly'catch` (\({-# COLUMN 52 #-}_::ErrorCall) -> Curly.Just (case curly'set bad
           (bad + 1) of {{-# COLUMN 6 #-}!bad ->
      if (w == "skip") then Curly.pure (curly'next2 bad curly'acc1) else case
      curly'yield curly'acc1 ({-# COLUMN 13 #-}-1) of { !curly'acc1 -> Curly.pure (curly'next2 bad curly'acc1) } })))))))) (\ !bad !curly'acc1 -> curly'k1
{-# LINE 219 "Tries.curly" #-}
           (curly'collect{-# COLUMN 13 #-}curly'acc1) bad) bad curly'acc1 }) }









);

   drain ::     IORef [Int] -> IO [Int];{-# COLUMN 4 #-}drain queue = do {
      out <-(case [] of { !curly'acc2 -> curly'while (\curly'next1 -> curly'var curly'acc2 (\ !curly'acc2 -> do {
        xs <-readIORef queue; curly'join (\
        x -> curly'var curly'acc2 (\ !curly'acc2 -> case














    curly'yield curly'acc2{-# COLUMN 11 #-}x of { !curly'acc2 -> curly'next1 curly'acc2 })) (\curly'k2 ->
{-# LINE 234 "Tries.curly" #-}
             Curly.join ({-# COLUMN 14 #-}curly'try (Curly.fmap Curly.Right
     (case  (xs) of {
        [] -> Curly.pure ({-# COLUMN 15 #-}Curly.pure{-# COLUMN 15 #-}({-# COLUMN 15 #-}curly'collect{-# COLUMN 15 #-}curly'acc2));
        (y :   more) -> do {
          writeIORef queue  more;
          if (y < 0) then do {{-# COLUMN 24 #-}throwIO(Boom y)  } else Curly.pure (); do { curly'v2 <- Curly.evaluate Curly.=<<
          pure y; Curly.pure (curly'k2 (curly'v2) curly'acc2) } }

      })
      `curly'catch` (\curly'e3 -> case curly'e3 of {{-# COLUMN 14 #-}Boom k | Curly.null [] -> Curly.Just (case
      curly'yield curly'acc2 ({-# COLUMN 13 #-}k * 100) of { !curly'acc2 -> Curly.pure (curly'next1 curly'acc2) }); _ -> Curly.Nothing }))

      `Curly.finally` (do {
      say("looked at " Curly.<>{-# COLUMN 22 #-}curly'show ({-# COLUMN 24 #-}length xs)) }))) })) curly'acc2 }


   );
  pure out
};





    masks ::{-# COLUMN 12 #-}IO (  );{-# COLUMN 5 #-}masks           =
 (curly'try (Curly.fmap Curly.Right (do {
       curly'b4 <-getMaskingState;{-# COLUMN 5 #-}say("block: " Curly.<>{-# COLUMN 17 #-}curly'show{-# COLUMN 19 #-}curly'b4); Curly.evaluate Curly.=<<
    throwIO Other })
    `curly'catch` (\({-# COLUMN 12 #-}_::Other) -> Curly.Just (do {
        curly'b5 <-getMaskingState;{-# COLUMN 5 #-}say("clause: " Curly.<>{-# COLUMN 18 #-}curly'show{-# COLUMN 20 #-}curly'b5) })))
    `Curly.finally` (do {
         curly'b6 <-getMaskingState;{-# COLUMN 5 #-}say("finally: " Curly.<>{-# COLUMN 19 #-}curly'show{-# COLUMN 21 #-}curly'b6) })

);

   worker ::       MVar (  ) ->       MVar String -> IO (  );{-# COLUMN 4 #-}worker started              notes =
 (curly'try (Curly.fmap Curly.Right (do {
    putMVar started  (  ); Curly.evaluate Curly.=<<
    threadDelay 10000000 })
    `curly'catch` (\({-# COLUMN 12 #-}e::SomeException) -> Curly.Just (do {
    putMVar notes ("clause: " Curly.<>{-# COLUMN 29 #-}curly'show{-# COLUMN 31 #-}e);
    throwIO e })))
    `Curly.finally` (do {
    putMVar notes  "finally" })

);

    replaced ::{-# COLUMN 15 #-}IO (  );{-# COLUMN 5 #-}replaced           =
 (((Curly.evaluate Curly.=<<{-# COLUMN 9 #-}throwIO Other))  `Curly.finally` (do {{-# COLUMN 36 #-}throwIO(Boom 9) })
);

    seventh ::{-# COLUMN 14 #-}IO (  );{-# COLUMN 5 #-}seventh           = do {
  masks;
      started <-newEmptyMVar;
      notes <-newEmptyMVar;
      thread <-forkIO(worker started  notes);
  takeMVar started;
  killThread thread;
curly'b7 <-{-# COLUMN 7 #-}takeMVar notes;{-# COLUMN 3 #-}say curly'b7;
curly'b8 <-{-# COLUMN 7 #-}takeMVar notes;{-# COLUMN 3 #-}say curly'b8;
      r <-try replaced;
  case  (r) of {
    Left(Boom k)  -> say("Boom " Curly.<>{-# COLUMN 32 #-}curly'show{-# COLUMN 34 #-}k Curly.<>{-# COLUMN 35 #-}" has replaced Other");
    Right _  -> say "nothing thrown"
  }
};



   attempt :: Int ->IO Int;{-# COLUMN 4 #-}attempt n                = Curly.join ({-# COLUMN 31 #-}curly'try (Curly.fmap Curly.Right
 (if (n < 0) then Curly.fmap Curly.pure (Curly.evaluate Curly.=<<{-# COLUMN 23 #-}pure 0) else Curly.fmap Curly.pure (Curly.evaluate Curly.=<<
  evaluate(div 100  n)))
  `curly'catch` (\curly'e1 -> case curly'e1 of {{-# COLUMN 10 #-}DivideByZero | Curly.null [] -> Curly.Just (Curly.fmap Curly.pure
 (pure(-1))); _ -> Curly.Nothing })));


    eighth ::{-# COLUMN 13 #-}IO (  );{-# COLUMN 5 #-}eighth           = do {
curly'b9 <-{-# COLUMN 10 #-}attempt(-5); curly'b10 <-{-# COLUMN 24 #-}attempt 0; curly'b11 <-{-# COLUMN 37 #-}attempt 7;{-# COLUMN 3 #-}print (curly'b9    , curly'b10  , curly'b11  );
      both <-mapM (\{-# COLUMN 19 #-}n -> curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<<{-# COLUMN 30 #-}evaluate(div 10  n))   `curly'catch` (\({-# COLUMN 60 #-}_::ArithException) -> Curly.Just ({-# COLUMN 81 #-}pure 0)))) [0, 5];
  print both;
curly'b12 <-{-# COLUMN 9 #-}(curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<<{-# COLUMN 16 #-}evaluate(length(show(div 1  0))))   `curly'catch` (\({-# COLUMN 59 #-}_::ArithException) -> Curly.Just ({-# COLUMN 80 #-}pure(-1)))){-# COLUMN 90 #-});{-# COLUMN 3 #-}print(curly'b12                                                                           + 1);
      tens <-(curly'try (Curly.fmap Curly.Right (Curly.evaluate Curly.=<<
    pure(map (\{-# COLUMN 14 #-}k ->  (if (k > 1) then     k * 10 else{-# COLUMN 51 #-}k )) [1, 2]))
    `curly'catch` (\({-# COLUMN 12 #-}_::ArithException) -> Curly.Just
   (pure [])))
   );
  print tens
};



   compute :: Int ->IO Int;{-# COLUMN 4 #-}compute n = do {
  say("compute " Curly.<>{-# COLUMN 16 #-}curly'show{-# COLUMN 18 #-}n);
  if (n == 0) then do {{-# COLUMN 17 #-}throwIO(Boom 0)  } else Curly.pure ();
  pure(div 100  n)
};

   guarded :: Int ->  Maybe Int -> IO Int;{-# COLUMN 4 #-}guarded n       m = (curly'join











 (pure(-2)) (\curly'k1 ->
{-# LINE 332 "Tries.curly" #-}
  Curly.join ({-# COLUMN 3 #-}curly'try (Curly.fmap Curly.Right (case
                  m of {{-# COLUMN 9 #-}Just k -> do {
    say("has " Curly.<>{-# COLUMN 14 #-}curly'show{-# COLUMN 16 #-}k); Curly.fmap Curly.pure (Curly.evaluate Curly.=<<
           pure(div k  n)) }; _ -> Curly.fmap Curly.pure (Curly.evaluate Curly.=<<
{-# LINE 333 "Tries.curly" #-}
                                  compute n) })


    `curly'catch` (\curly'e2 -> case curly'e2 of {{-# COLUMN 12 #-}Boom _ | Curly.null [] -> Curly.Just (do { _ <-
    say "caught Boom"; Curly.pure (curly'k1) }); _ -> Curly.Nothing })
    `curly'catch` (\({-# COLUMN 12 #-}e::ArithException) -> Curly.Just (do { _ <-
    say("caught " Curly.<>{-# COLUMN 17 #-}curly'show{-# COLUMN 19 #-}e); Curly.pure (curly'k1) })))
    `Curly.finally` (do {
    say "finally" })))


);

    ninth ::{-# COLUMN 12 #-}IO (  );{-# COLUMN 5 #-}ninth           = do {
curly'b13 <-{-# COLUMN 9 #-}guarded 5  Nothing;{-# COLUMN 3 #-}print curly'b13;
curly'b14 <-{-# COLUMN 9 #-}guarded 0  Nothing;{-# COLUMN 3 #-}print curly'b14;
curly'b15 <-{-# COLUMN 9 #-}guarded 5 (Just 50);{-# COLUMN 3 #-}print curly'b15;
curly'b16 <-{-# COLUMN 9 #-}guarded 0 (Just 50);{-# COLUMN 3 #-}print curly'b16
};



    tenth ::{-# COLUMN 12 #-}IO (  );{-# COLUMN 5 #-}tenth           = do {
      r <-(try (do {{-# COLUMN 18 #-}evaluate(div 1  0)  }){-# COLUMN 39 #-});
  case  (r) of {
    Left DivideByZero  -> say "try with a block alone is the function";
    Left e  -> say("other: " Curly.<>{-# COLUMN 28 #-}curly'show{-# COLUMN 30 #-}e);
    Right n  -> say("no exception: " Curly.<>{-# COLUMN 36 #-}curly'show{-# COLUMN 38 #-}n)
  };
  catch(throwIO Other)  (\(e::Other) -> do {{-# COLUMN 41 #-}say("the function catch: " Curly.<>{-# COLUMN 66 #-}curly'show{-# COLUMN 68 #-}e)   });
  finally(say "the function finally: first") (say "the function finally: second");
 let {try = 1;
      catch = 2;
      finally = 3 };
  print(try + catch + finally)
};



   total ::      [String] ->IO Int;{-# COLUMN 4 #-}total inputs = (case
            0 of {{-# COLUMN 6 #-}!sum -> do {
      part <-(curly'try (Curly.fmap Curly.Right (case
            0 of {{-# COLUMN 8 #-}!t -> curly'for
                  inputs (\{-# COLUMN 14 #-}s curly'next2 -> curly'var t (\ !t -> do {
  curly'b17 <-evaluate(read{-# COLUMN 28 #-}@({-# COLUMN 29 #-}Int) s); case curly'set t ({-# COLUMN 11 #-}t + curly'b17) of {{-# COLUMN 6 #-}!t -> curly'next2 t } })) (\ !t -> Curly.evaluate Curly.=<<

    pure t) t })
    `curly'catch` (\({-# COLUMN 12 #-}_::ErrorCall) -> Curly.Just (do {
    say "not a number";
    pure 0 })))
   ); case curly'set sum
       (sum + part) of {{-# COLUMN 2 #-}!sum ->
  pure sum } } }
);


   choose :: Int ->IO String;{-# COLUMN 4 #-}choose n = (curly'join (\
      s ->











  pure("value: " ++ s)) (\curly'k1 ->
{-# LINE 390 "Tries.curly" #-}
           if (n > 0) then
    Curly.join ({-# COLUMN 5 #-}curly'try (Curly.fmap Curly.Right
     (if (n == 3) then Curly.fmap Curly.pure (Curly.evaluate Curly.=<<{-# COLUMN 28 #-}pure "three leaves") else do { curly'v2 <- Curly.evaluate Curly.=<<
      evaluate(show(div 12 (n - 1))); Curly.pure (do { curly'v1 <- Curly.pure curly'v2; curly'k1 (curly'v1) }) })
      `curly'catch` (\({-# COLUMN 14 #-}e::ArithException) -> Curly.Just (do { curly'v2 <-
      pure("" Curly.<>{-# COLUMN 13 #-}curly'show{-# COLUMN 15 #-}e); Curly.pure (do { curly'v1 <- Curly.pure curly'v2; curly'k1 (curly'v1) }) })))
      `Curly.finally` (do {
      say("finally " Curly.<>{-# COLUMN 20 #-}curly'show{-# COLUMN 22 #-}n) }))

    else do { curly'v1 <-
    pure "not positive"; curly'k1 (curly'v1) })


);


   inner :: Int ->IO Int;{-# COLUMN 4 #-}inner n =
 (Curly.join ({-# COLUMN 3 #-}curly'try (Curly.fmap Curly.Right
   (Curly.join ({-# COLUMN 5 #-}curly'try (Curly.fmap Curly.Right
     (if (n == 1) then Curly.fmap (\curly'r -> Curly.pure (Curly.pure (curly'r))) (Curly.evaluate Curly.=<<{-# COLUMN 28 #-}pure 100) else do { curly'v2 <- Curly.evaluate Curly.=<<
      evaluate(div 10  n); Curly.pure (Curly.fmap Curly.pure (Curly.pure curly'v2)) })
      `curly'catch` (\curly'e2 -> case curly'e2 of {{-# COLUMN 14 #-}Boom k | Curly.null [] -> Curly.Just (do { curly'v2 <- Curly.evaluate Curly.=<<
      pure k; Curly.pure (Curly.fmap Curly.pure (Curly.pure curly'v2)) }); _ -> Curly.Nothing }))
      `Curly.finally` (do {
      say "inner finally" })))

    `curly'catch` (\curly'e1 -> case curly'e1 of {{-# COLUMN 12 #-}DivideByZero | Curly.null [] -> Curly.Just (do {
    say "the outer clause has it"; Curly.fmap Curly.pure
   (pure(-1)) }); _ -> Curly.Nothing }))
    `Curly.finally` (do {
    say "outer finally" }))

);



   logged ::   IO (  ) -> IO (  );{-# COLUMN 4 #-}logged act = (curly'join






 (say "done") (\curly'k1 ->
{-# LINE 427 "Tries.curly" #-}
  Curly.join ({-# COLUMN 3 #-}curly'try (Curly.fmap Curly.Right (do { _ <-
    act; Curly.pure (curly'k1) })
    `curly'catch` (\({-# COLUMN 12 #-}e::Boom) -> Curly.Just (do {
    say("failed: " Curly.<>{-# COLUMN 18 #-}curly'show{-# COLUMN 20 #-}e); _ <-
    throwIO e; Curly.pure (curly'k1) })))))


);

   thrower ::  [Int] ->IO Int;{-# COLUMN 4 #-}thrower xs = (case
             0 of {{-# COLUMN 6 #-}!seen -> curly'join (curly'var seen (\ !seen ->














  pure seen)) (\curly'k1 -> curly'for
{-# LINE 438 "Tries.curly" #-}
                xs (\{-# COLUMN 12 #-}x curly'next2 -> curly'var seen (\ !seen -> curly'join (curly'var seen (\ !seen -> do { _ <-











    say "behind the try"; curly'next2 seen })) (\curly'k4 ->
{-# LINE 439 "Tries.curly" #-}
    Curly.join ({-# COLUMN 5 #-}curly'try (Curly.fmap Curly.Right
     (if (x == 0) then Curly.pure (curly'next2 seen) else do {
      say("at " Curly.<>{-# COLUMN 15 #-}curly'show{-# COLUMN 17 #-}x); _ <-
      throwIO(Boom x); Curly.pure (curly'k4 seen) })
      `curly'catch` (\curly'e5 -> case curly'e5 of {{-# COLUMN 14 #-}Boom k | Curly.null [] -> Curly.Just
     (if (k > 3) then Curly.pure (curly'k1 seen) else case curly'set seen
            (seen + k) of {{-# COLUMN 6 #-}!seen -> Curly.pure (curly'k4 seen) }); _ -> Curly.Nothing })
      `curly'catch` (\({-# COLUMN 14 #-}e::Other) -> Curly.Just (do {
      say "another"; _ <-
      throwIO e; Curly.pure (curly'k4 seen) }))))))) (\ !seen -> curly'k1 seen) seen) }




);



data Pair = Pair Int  Int;

   risky :: Int ->IO (  );{-# COLUMN 4 #-}risky n                 = if (n > 0) then{-# COLUMN 41 #-}throwIO(Boom n)  else pure (  );

   deep :: Int ->IO (  );{-# COLUMN 4 #-}deep n = (curly'join





















 (say "end") (\curly'k1 ->
{-# LINE 462 "Tries.curly" #-}
  Curly.join ({-# COLUMN 3 #-}curly'try (Curly.fmap Curly.Right (do {
    risky n; _ <-
    say "nothing thrown"; Curly.pure (curly'k1) })
    `curly'catch` (\curly'e2 -> case curly'e2 of {{-# COLUMN 12 #-}Boom a | Curly.null [] -> Curly.Just (do { _ <- curly'for
                           [Pair a  0 , Pair a  1 ] (\curly'x3 curly'next3 -> case curly'x3 of {{-# COLUMN 14 #-}Pair p  q | Curly.null (Curly.concat [[]]) -> do { _ <- curly'for
                             [Pair p  q ] (\curly'x5 curly'next5 -> case curly'x5 of {{-# COLUMN 16 #-}Pair r  s | Curly.null (Curly.concat [[], []]) -> case{-# COLUMN 61 #-}Pair(r + s) 0 of {{-# COLUMN 48 #-}Pair t  u | Curly.null (Curly.concat [[], [], []]) -> curly'join (do { _ <-











        say("turn " Curly.<>{-# COLUMN 19 #-}curly'show{-# COLUMN 21 #-}r Curly.<>{-# COLUMN 22 #-}" " Curly.<>{-# COLUMN 24 #-}curly'show{-# COLUMN 26 #-}s); curly'next5 }) (\curly'k7 ->
{-# LINE 468 "Tries.curly" #-}
        Curly.join ({-# COLUMN 9 #-}curly'try (Curly.fmap Curly.Right (do {
          risky(t + u - 1); _ <-
          say "inner: nothing thrown"; Curly.pure (curly'k7) })
          `curly'catch` (\curly'e8 -> case curly'e8 of {{-# COLUMN 18 #-}Boom b | Curly.null (Curly.concat [[], [], [], []]) -> Curly.Just (curly'join (do { _ <-





          say("behind the deep one: " Curly.<>{-# COLUMN 37 #-}curly'show{-# COLUMN 39 #-}b); Curly.pure (curly'k7) }) (\curly'k9 ->
{-# LINE 472 "Tries.curly" #-}
          Curly.join ({-# COLUMN 11 #-}curly'try (Curly.fmap Curly.Right (do { _ <-
            risky(b + 1); Curly.pure (curly'k9) })
            `curly'catch` (\curly'e10 -> case curly'e10 of {{-# COLUMN 20 #-}Boom c | Curly.null (Curly.concat [[], [], [], [], []]) -> Curly.Just (do { _ <-
            say("deep " Curly.<>{-# COLUMN 23 #-}curly'show{-# COLUMN 25 #-}c); Curly.pure (curly'k9) }); _ -> Curly.Nothing }))))); _ -> Curly.Nothing })))); _ -> curly'next5 }; _ -> curly'next5 })




     (Curly.pure{-# COLUMN 7 #-}()); curly'next3 }; _ -> curly'next3 })
   (Curly.pure{-# COLUMN 5 #-}()); Curly.pure (curly'k1) }); _ -> Curly.Nothing }))))


);

    main ::{-# COLUMN 11 #-}IO (  );{-# COLUMN 5 #-}main           = do {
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
curly'b18 <-{-# COLUMN 9 #-}parseAll ["1", "x", "skip", "22"];{-# COLUMN 3 #-}print curly'b18;
  curly'b19 <-newIORef [3, -2, 5]; curly'b20 <-{-# COLUMN 9 #-}drain curly'b19;{-# COLUMN 3 #-}print curly'b20;
  putStrLn "7";
  seventh;
  putStrLn "8";
  eighth;
  putStrLn "9";
  ninth;
  putStrLn "10";
  tenth;
  putStrLn "11";
curly'b21 <-{-# COLUMN 9 #-}total ["1", "2", "3"];{-# COLUMN 3 #-}print curly'b21;
curly'b22 <-{-# COLUMN 9 #-}total ["1", "x", "3"];{-# COLUMN 3 #-}print curly'b22;
  putStrLn "12"; curly'for
                [0 .. 3] (\{-# COLUMN 12 #-}n curly'next1 -> do {
curly'b23 <-{-# COLUMN 9 #-}choose n; _ <-{-# COLUMN 5 #-}say curly'b23; curly'next1 })
 (Curly.pure{-# COLUMN 3 #-}());
  putStrLn "13";
curly'b24 <-{-# COLUMN 9 #-}inner 0;{-# COLUMN 3 #-}print curly'b24;
curly'b25 <-{-# COLUMN 9 #-}inner 1;{-# COLUMN 3 #-}print curly'b25;
curly'b26 <-{-# COLUMN 9 #-}inner 2;{-# COLUMN 3 #-}print curly'b26;
  putStrLn "14";
  logged(say "fine");
      r <-try(logged(throwIO(Boom 7)));
  case  (r) of {
    Right (  )  -> say "not thrown";
    Left(Boom k)  -> say("thrown again: " Curly.<>{-# COLUMN 41 #-}curly'show{-# COLUMN 43 #-}k)
  };
curly'b27 <-{-# COLUMN 9 #-}thrower [1, 0, 2, 5, 1];{-# COLUMN 3 #-}print curly'b27;
  putStrLn "15";
  deep 0;
  deep 1
}; curly'for :: Curly.Foldable t => t a -> (a -> r -> r) -> r -> r; curly'for curly's curly'f curly'z = Curly.foldr curly'f curly'z curly's; {-# INLINE curly'for #-}; curly'join :: k -> (k -> r) -> r; curly'join curly'k curly'f = curly'f curly'k; {-# INLINE curly'join #-}; curly'while :: (r -> r) -> r; curly'while curly'f = let { curly'go = curly'f curly'go } in curly'go; {-# INLINE curly'while #-}; curly'set :: a -> a -> a; curly'set _ curly'x = curly'x; {-# INLINE curly'set #-}; curly'var :: a -> (a -> r) -> a -> r; curly'var _ curly'f = curly'f; {-# INLINE curly'var #-}; curly'yield :: [a] -> a -> [a]; curly'yield curly's curly'x = curly'x : curly's; {-# INLINE curly'yield #-}; curly'collect :: [a] -> [a]; curly'collect curly's = Curly.reverse curly's; {-# INLINE curly'collect #-}; curly'show :: (Curly'Shown a, Curly.Show a, Curly.IsString s) => a -> s; curly'show curly'x = Curly.fromString (Curly.show (curly'shown curly'x)); {-# INLINE curly'show #-}; class Curly'Shown a where { curly'shown :: a -> a; curly'shown curly'x = curly'x }; instance {-# OVERLAPPABLE #-} Curly'Shown a; instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text "`#{…}` shows a value, and a string would be shown with its quotes: insert a string with `${…}`; if the quotes are wanted, `${show(…)}`") => Curly'Shown Curly.String; instance {-# INCOHERENT #-} Curly.TypeError ('Curly.Text "`#{…}` shows a value, and a character would be shown with its quotes: insert it as a string, `${[c]}`; if the quotes are wanted, `${show(…)}`") => Curly'Shown Curly.Char; curly'try :: Curly.IO (Curly.Either (Curly.IO k) k) -> Curly.IO k; curly'try curly'a = curly'a Curly.>>= Curly.either Curly.id Curly.pure; {-# INLINE curly'try #-}; curly'catch :: Curly.Exception e => Curly.IO (Curly.Either h k) -> (e -> Curly.Maybe h) -> Curly.IO (Curly.Either h k); curly'catch curly'a curly'f = Curly.tryJust curly'f curly'a Curly.>>= Curly.either (\curly'h -> Curly.pure (Curly.Left curly'h)) Curly.pure; {-# INLINE curly'catch #-}
}
