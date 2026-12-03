-- |
-- Child processes with a wall-clock limit.  A test that starts a compiler, a
-- build tool or a generated program must fail when the child hangs, not wait
-- for it: the child runs in a process group of its own, and when the limit
-- is reached the whole group is killed.
--
-- The same module is used by the test-suites of curly, curly-lsp and
-- curly-tools; each package has its copy.
module Timed
  ( runTimed
  , killGroup
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar
import Control.Exception (SomeException, evaluate, try)
import Control.Monad (void)
import System.Exit (ExitCode)
import System.IO (hClose, hGetContents, hPutStr)
import System.Posix.Signals (sigKILL, signalProcessGroup)
import System.Process
import System.Timeout (timeout)

-- | 'readCreateProcessWithExitCode' with a limit in seconds.  A child that
-- is still running at the limit is killed together with its process group,
-- and an exception that names the command is thrown, so the test fails
-- whatever it does with the result.
runTimed :: Int -> CreateProcess -> String -> IO (ExitCode, String, String)
runTimed seconds cp input =
  withCreateProcess cp { std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe, create_group = True } $ \mi mo me ph ->
    case (mi, mo, me) of
      (Just i, Just o, Just e) -> do
        outV <- newEmptyMVar
        errV <- newEmptyMVar
        _ <- forkIO (drain o >>= putMVar outV)
        _ <- forkIO (drain e >>= putMVar errV)
        _ <- forkIO (quietly (hPutStr i input) >> quietly (hClose i))
        r <- timeout (seconds * 1000000) (waitForProcess ph)
        case r of
          Just code -> do
            out <- collect outV
            err <- collect errV
            pure (code, out, err)
          Nothing -> do
            killGroup ph
            _ <- waitForProcess ph
            out <- collect outV
            err <- collect errV
            ioError (userError (describe cp ++ ": killed after " ++ show seconds ++ " seconds\n" ++ lastLines out ++ lastLines err))
      _ -> ioError (userError "runTimed: no pipes")
  where
    drain h = do
      r <- try (hGetContents h >>= \s -> evaluate (length s) >> pure s) :: IO (Either SomeException String)
      pure (either (const "") id r)
    -- a grandchild that survived can keep a pipe open: do not wait for it for ever
    collect v = maybe "" id <$> timeout 10000000 (takeMVar v)
    lastLines = unlines . reverse . take 20 . reverse . lines
    quietly io = void (try io :: IO (Either SomeException ()))
    describe p = case cmdspec p of
      ShellCommand s -> s
      RawCommand exe _ -> exe

-- | Kill a child started with @create_group = True@ and everything in its
-- process group.
killGroup :: ProcessHandle -> IO ()
killGroup ph = do
  pid <- getPid ph
  case pid of
    Just p -> void (try (signalProcessGroup sigKILL p) :: IO (Either SomeException ()))
    Nothing -> pure ()
  void (try (terminateProcess ph) :: IO (Either SomeException ()))
