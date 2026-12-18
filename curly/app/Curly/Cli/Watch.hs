{-# LANGUAGE CPP #-}
-- |
-- Module      : Curly.Cli.Watch
-- Description : Waiting for changes below the source directories
--
-- @curly build --watch@ finds out what changed by comparing the modification
-- time and size of every source file with what it saw last ("Curly.Cli.Build").
-- This module only says /when/ to look again.
--
-- Without the cabal flag @fsnotify@, the default (the tool depends on boot
-- libraries only), that is a fixed interval.
--
-- With the flag it is when the file system reports a change.  The
-- directories are watched one by one, not as a tree: a recursive watch
-- learns of a new directory only after files may have been created in it,
-- and never hears of those.  So the caller lists the directories every time
-- it looks ('rewatch'), and looks again when one of them was not watched
-- before.  The directories above the source directories are watched for a
-- @curly.toml@ and for the source directory itself being replaced.  A look
-- every few seconds regardless covers what cannot be watched (the limit on
-- the number of watches, a file system without notifications).
module Curly.Cli.Watch
  ( watchBackend
  , Watcher (..)
  , withWatcher
  ) where

import Control.Concurrent (threadDelay)
#ifdef CURLY_FSNOTIFY
import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar, tryTakeMVar)
import Control.Exception (SomeException, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.IORef
import qualified Data.Map.Strict as M
import System.Directory (makeAbsolute)
import System.FilePath (dropTrailingPathSeparator, takeDirectory, takeFileName)
import System.FSNotify
import System.IO (hPutStrLn, stderr)
import System.Timeout (timeout)
#endif

-- | The name of the mechanism, for the message @--watch@ prints.
watchBackend :: String

data Watcher = Watcher
  { -- | Block until the source directories should be looked at again.
    waitForChange :: IO ()
    -- | Given the directories that hold the sources now, make sure each of
    -- them is watched.  True if one was not watched before: something may
    -- have happened in it unnoticed, so the caller lists the directories
    -- again before it relies on being told about changes.
  , rewatch :: IO [FilePath] -> IO Bool
  }

-- | Run an action with a watcher for the given source directories.
withWatcher :: [FilePath] -> (Watcher -> IO a) -> IO a

#ifdef CURLY_FSNOTIFY

watchBackend = "fsnotify"

withWatcher sourceDirs body = withManager $ \manager -> do
  signal <- newEmptyMVar
  watched <- newIORef M.empty
  -- a directory appeared, disappeared or moved: the watch of a directory
  -- that is replaced by another of the same name is silently gone, so all
  -- of them are made again
  stale <- newIORef False
  warned <- newIORef False
  let notify event = do
        when (eventIsDirectory event == IsDirectory) (writeIORef stale True)
        void (tryPutMVar signal ())
      stop action = void (try action :: IO (Either SomeException ()))
      start dir = do
        r <- try (watchDir manager dir (const True) notify) :: IO (Either SomeException StopListening)
        case r of
          Right s -> pure [(dir, s)]
          Left e -> do
            already <- readIORef warned
            unless already $ do
              writeIORef warned True
              hPutStrLn stderr ("curly: warning: watch: " ++ dir ++ " cannot be watched (" ++ show e
                                ++ "); changes there are found within " ++ show (rescanInterval `div` 1000000) ++ " seconds")
            pure []
  -- the directories above: only what concerns the sources
  forM_ sourceDirs $ \d -> do
    absolute <- dropTrailingPathSeparator <$> makeAbsolute d
    forM_ (ancestors absolute) $ \(dir, child) ->
      try (watchDir manager dir (\e -> takeFileName (eventPath e) `elem` ["curly.toml", child]) notify)
        :: IO (Either SomeException StopListening)
  body Watcher
    { waitForChange = do
        void (timeout rescanInterval (takeMVar signal))
        settle (10 :: Int) signal
    , rewatch = \list -> do
        wasStale <- atomicModifyIORef' stale (\s -> (False, s))
        when wasStale $ do
          old <- readIORef watched
          mapM_ stop (M.elems old)
          writeIORef watched M.empty
        dirs <- list
        old <- readIORef watched
        let wanted = M.fromList [(d, ()) | d <- dirs]
        mapM_ stop (M.elems (M.difference old wanted))
        added <- fmap concat (forM (M.keys (M.difference wanted old)) start)
        writeIORef watched (M.union (M.intersection old wanted) (M.fromList added))
        pure (not (null added))
    }
  where
    -- editors write a file in several steps: wait until it is quiet
    settle :: Int -> MVar () -> IO ()
    settle 0 _ = pure ()
    settle n signal = do
      threadDelay 50000
      more <- tryTakeMVar signal
      case more of
        Just () -> settle (n - 1) signal
        Nothing -> pure ()
    rescanInterval = 5000000 :: Int
    -- every directory above a path, with the name of the entry that leads to the path
    ancestors path
      | parent == path = []
      | otherwise = (parent, takeFileName path) : ancestors parent
      where parent = takeDirectory path

#else

watchBackend = "polling"

withWatcher _ body = body Watcher
  { waitForChange = threadDelay 300000
  , rewatch = \_ -> pure False
  }

#endif
