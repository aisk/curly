-- |
-- Module      : Curly.Lsp.Child
-- Description : Running the haskell-language-server process
--
-- One process at a time, each with the generation number it was asked for
-- under.  What it writes on standard output is handed on in pieces as it
-- arrives, and its end is reported once, with the generation, so that the
-- pure side can tell the news of a process it has given up from that of the
-- current one.
--
-- The process runs in its own process group, with pipes on all three
-- standard handles; it never sees the handles the server talks to the
-- editor on.  What it writes on standard error is read and thrown away.
-- Messages for it are queued and written by a thread of their own, so a
-- process that does not read cannot stop the server, and they may be sent
-- before the process is there: a start can be asked for with a delay.
--
-- Stopping interrupts the whole group, as Ctrl-C in a terminal would, and
-- terminates the process if that was not enough.
module Curly.Lsp.Child
  ( Children (..)
  , newChildren
  ) where

import Control.Concurrent
import Control.Exception
import Control.Monad (forever, unless, void, when)
import qualified Data.ByteString as BS
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import System.Exit (ExitCode (..))
import System.IO
import System.Process
import System.Timeout (timeout)

import Curly.Lsp.Hls (HlsStart (..))

data Children = Children
  { childStart :: HlsStart -> IO ()
    -- ^ start a process, after its delay; one that is running or waiting is ended
  , childSend  :: Int -> BS.ByteString -> IO ()
    -- ^ bytes for the standard input of the process of a generation; dropped if it is not the current one
  , childStop  :: IO ()
    -- ^ end the current process: it gets a moment to end by itself; does not wait for it
  , childKill  :: IO ()
    -- ^ end the current process now and wait until it is gone
  }

data Running = Running
  { runGeneration :: !Int
  , runQueue      :: Chan Item
  , runThread     :: ThreadId      -- ^ waits, starts the process and reads its output
  , runSlot       :: MVar Slot
  }

-- | What the writer of a process is given: bytes for its standard input, or
-- a mark that is filled when everything before it has been written.
data Item = Bytes BS.ByteString | Written (MVar ())

-- | Where the process of a start is.
data Slot = Waiting | Cancelled | Started ProcessHandle

-- | The callbacks get the output of a process and its end: the exit code,
-- or why it could not be started.
newChildren :: (Int -> BS.ByteString -> IO ()) -> (Int -> Either Text Int -> IO ()) -> IO Children
newChildren output ended = do
  current <- newMVar Nothing
  -- processes that were told to end and may not have done so yet
  leaving <- newMVar []
  let start request = modifyMVar_ current $ \running -> do
        mapM_ (end leaving 0) running
        queue <- newChan
        slot <- newMVar Waiting
        thread <- forkIO (run request queue slot)
        pure (Just (Running (startGeneration request) queue thread slot))
      send generation bytes = withMVar current $ \running -> case running of
        Just r | runGeneration r == generation -> writeChan (runQueue r) (Bytes bytes)
        _ -> pure ()
      stop grace = modifyMVar_ current $ \running -> do
        mapM_ (end leaving grace) running
        pure Nothing
      kill = do
        stop 0
        handles <- readMVar leaving
        mapM_ (finish soon) handles
  pure (Children start send (stop 2000000) kill)
  where
    run request queue slot = do
      threadDelay (startDelay request)
      started <- modifyMVar slot $ \state -> case state of
        Waiting -> do
          r <- try $ createProcess (proc (startProgram request) (startArguments request))
            { cwd = Just (startDirectory request)
            , std_in = CreatePipe, std_out = CreatePipe, std_err = CreatePipe
            , create_group = True }
          pure $ case r of
            Right handles@(_, _, _, ph) -> (Started ph, Just (Right handles))
            Left e -> (Cancelled, Just (Left (T.pack (show (e :: IOException)))))
        other -> pure (other, Nothing)
      case started of
        Nothing -> pure ()
        Just (Left problem) -> ended (startGeneration request) (Left problem)
        Just (Right (Just stdinEnd, Just stdoutEnd, Just stderrEnd, ph)) -> do
          hSetBinaryMode stdinEnd True
          hSetBinaryMode stdoutEnd True
          writer <- forkIO (ignore (forever (readChan queue >>= \item -> case item of
            Bytes bytes -> BS.hPut stdinEnd bytes >> hFlush stdinEnd
            Written mark -> putMVar mark ())))
          drain <- forkIO (ignore (forever (BS.hGetSome stderrEnd 65536 >>= \b -> when (BS.null b) (throwIO (userError "end")))))
          let pump = do
                bytes <- either (\e -> const BS.empty (e :: IOException)) id <$> try (BS.hGetSome stdoutEnd 65536)
                unless (BS.null bytes) (output (startGeneration request) bytes >> pump)
          (pump >> waitForProcess ph >>= \code ->
              ended (startGeneration request) (Right (case code of
                ExitSuccess -> 0
                ExitFailure n -> n)))
            `finally` (killThread writer >> killThread drain >> mapM_ (ignore . hClose) [stdinEnd, stdoutEnd, stderrEnd])
        Just (Right (_, _, _, ph)) -> ignore (terminateProcess ph) >> ended (startGeneration request) (Left "no pipes")

    -- End what a start led to.  A process gets the grace period to end by
    -- itself, in the background; with no grace period this waits until it
    -- is gone.
    end :: MVar [ProcessHandle] -> Int -> Running -> IO ()
    end leaving grace running = do
      state <- modifyMVar (runSlot running) $ \state -> pure $ case state of
        Started ph -> (state, Just ph)
        _ -> (Cancelled, Nothing)
      case state of
        Nothing -> killThread (runThread running)
        Just ph -> do
          -- what was queued for it, the request to leave above all, is
          -- written before anything is done to the process
          mark <- newEmptyMVar
          writeChan (runQueue running) (Written mark)
          void (timeout 500000 (takeMVar mark))
          if grace > 0
            then do
              modifyMVar_ leaving (pure . (ph :))
              void (forkIO (finish grace ph >> killThread (runThread running)))
            else finish soon ph >> killThread (runThread running)

    -- Wait for a process to end, then interrupt its group, then terminate it.
    finish :: Int -> ProcessHandle -> IO ()
    finish wait ph = do
      gone <- if wait > 0 then timeout wait (waitForProcess ph) else pure Nothing
      when (isNothing gone) $ do
        alive <- isNothing <$> getProcessExitCode ph
        when alive $ do
          ignore (interruptProcessGroupOf ph)
          stopped <- timeout 2000000 (waitForProcess ph)
          when (isNothing stopped) (ignore (terminateProcess ph) >> void (timeout 2000000 (waitForProcess ph)))

    -- the time a process has to read what was just written to it
    soon = 300000 :: Int

    ignore io = void (try io :: IO (Either SomeException ()))
