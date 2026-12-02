-- |
-- Module      : Curly.Lsp.Runner
-- Description : Running the build command
--
-- One build at a time.  A request waits a moment before it starts the
-- command, so that the saves of a "save all" start one build and not
-- several; a request that arrives while an earlier one is waiting or
-- running replaces it, and the command of the earlier one is interrupted.
--
-- The command is a shell command line.  It runs in its own process group,
-- with nothing on standard input and with standard output and standard
-- error on one pipe; it never sees the handles the server talks to the
-- editor on.  Interrupting it sends the interrupt signal to the whole
-- group, as Ctrl-C in a terminal does, and terminates the shell if that was
-- not enough.
module Curly.Lsp.Runner
  ( Runner (..)
  , newRunner
  , runBuild
  ) where

import Control.Concurrent
import Control.Exception
import Control.Monad (filterM, void, when)
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import System.Directory (doesFileExist)
import System.Exit (ExitCode (..))
import System.IO
import System.Process
import System.Timeout (timeout)

import Curly.Ghc.Locate
import Curly.Lsp.Build

data Runner = Runner
  { runnerStart  :: BuildRequest -> IO ()   -- ^ replaces a build that is waiting or running
  , runnerCancel :: IO ()
  }

-- | A runner that waits the given number of microseconds before it starts a
-- command and hands every result that was not overtaken to the callback.
newRunner :: Int -> (BuildResult -> IO ()) -> IO Runner
newRunner delay deliver = do
  current <- newMVar Nothing
  let cancel = modifyMVar_ current $ \running -> do
        mapM_ killThread running
        pure Nothing
      start request = modifyMVar_ current $ \running -> do
        mapM_ killThread running
        thread <- forkIO $ do
          threadDelay delay
          result <- runBuild request
          deliver result
        pure (Just thread)
  pure (Runner start cancel)

-- | Run the command of a request to its end and read the files its output
-- names.  An asynchronous exception interrupts the command.
runBuild :: BuildRequest -> IO BuildResult
runBuild request = do
  outcome <- try (bracket start stop finish)
  (exit, bytes) <- case outcome of
    Right r -> pure r
    Left e -> pure (Left (T.pack (show (e :: IOException))), BS.empty)
  let output = TE.decodeUtf8With TE.lenientDecode bytes
      dir = reqDirectory request
  packages <- findPackages dir
  existing <- filterM doesFileExist (outputFiles dir packages output)
  contents <- mapM readSource existing
  pure BuildResult
    { resGeneration = reqGeneration request
    , resDirectory = dir
    , resExit = exit
    , resOutput = output
    , resPackages = packages
    , resFiles = M.fromList [(f, t) | (f, Just t) <- zip existing contents]
    }
  where
    start = do
      (readEnd, writeEnd) <- createPipe
      (stdinEnd, _, _, process) <- createProcess (shell (T.unpack (reqCommand request)))
        { cwd = Just (reqDirectory request)
        , std_in = CreatePipe
        , std_out = UseHandle writeEnd
        , std_err = UseHandle writeEnd
        , create_group = True
        } `onException` (hClose readEnd >> hClose writeEnd)
      mapM_ hClose stdinEnd
      pure (readEnd, process)

    finish (readEnd, process) = do
      bytes <- BS.hGetContents readEnd
      code <- waitForProcess process
      pure (Right (case code of
        ExitSuccess -> 0
        ExitFailure n -> n), bytes)

    -- after a normal end there is nothing left to do; otherwise the command
    -- is still running and nobody wants its result
    stop (readEnd, process) = do
      code <- getProcessExitCode process
      when (isNothing code) $ do
        ignore (interruptProcessGroupOf process)
        void $ forkIO $ do
          ended <- timeout 3000000 (waitForProcess process)
          when (isNothing ended) (ignore (terminateProcess process) >> void (waitForProcess process))
      ignore (hClose readEnd)

    ignore io = void (try io :: IO (Either IOException ()))

    readSource file = do
      bytes <- try (BS.readFile file)
      pure (case bytes of
        Left e -> const Nothing (e :: IOException)
        Right b -> either (const Nothing) Just (TE.decodeUtf8' b))
