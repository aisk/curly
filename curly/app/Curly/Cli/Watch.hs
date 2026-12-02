{-# LANGUAGE CPP #-}
-- |
-- Module      : Curly.Cli.Watch
-- Description : Waiting for changes below the source directories
--
-- @curly build --watch@ finds out what changed by comparing the modification
-- time and size of every source file with what it saw last ("Curly.Cli.Build").
-- This module only says /when/ to look again.
--
-- With the cabal flag @fsnotify@ that is when the file system reports a
-- change below one of the directories (and every few seconds regardless: a
-- file created in a directory that was itself just created can be missed by
-- the notifications).  Without the flag, the default (the
-- tool depends on boot libraries only), it is a fixed interval.
module Curly.Cli.Watch
  ( watchBackend
  , withWakeups
  ) where

import Control.Concurrent (threadDelay)
#ifdef CURLY_FSNOTIFY
import Control.Concurrent.MVar (MVar, newEmptyMVar, takeMVar, tryPutMVar, tryTakeMVar)
import Control.Monad (forM_, void)
import System.FSNotify (watchTree, withManager)
import System.Timeout (timeout)
#endif

-- | The name of the mechanism, for the message @--watch@ prints.
watchBackend :: String

-- | Run an action that is given a way to block until the directories should
-- be looked at again.
withWakeups :: [FilePath] -> (IO () -> IO a) -> IO a

#ifdef CURLY_FSNOTIFY

watchBackend = "fsnotify"

withWakeups dirs body = withManager $ \manager -> do
  signal <- newEmptyMVar
  forM_ dirs $ \d -> watchTree manager d (const True) (\_ -> void (tryPutMVar signal ()))
  body $ do
    void (timeout rescanInterval (takeMVar signal))
    settle (10 :: Int) signal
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
    rescanInterval = 5000000

#else

watchBackend = "polling"

withWakeups _ body = body (threadDelay 300000)

#endif
