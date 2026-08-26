{- | This process is very simple. It will periodically assess whether a file
has changed on the disk. I am not sure sure how this will be inspected (it can
either check the last modified timestamp, or compute and inspect the manifest).
The second is perhaps more robust, but the first is much cheaper.

It is important that we start this process supervised, so that it is ensured to
be restarted if it dies. Otherwise, we will miss local changes. -}
module Process.FileTracker.ModifyDetector where

import Control.Monad.IO.Class
import Control.Concurrent
import Data.Int

import Data.Time
import Data.EventLog
import Node
import Process.EventLogger.Logger
import Process.FileTracker.API

data Resume   = Resume

data ModifyDetectorState = ModifyDetectorState
  { lastmodified :: Int64
  , filepath     :: FilePath
  , period       :: Int
  }

-- | Runs a process that will inspect the given file every delay milliseconds,
-- and notify the FileTracker process when it has been modified.
modifyDetector :: FilePath -> Int -> ProcessM ()
modifyDetector fp delay = do
    lmtime <- liftIO $ getMTime fp
    case lmtime of
        Just t -> loop $ ModifyDetectorState { lastmodified = t
                                             , filepath     = fp
                                             , period       = delay
                                             }
        Nothing -> do
            liftIO $ putStrLn $ "ModifyDetector: waiting for " ++ fp ++ " to appear"
            liftIO $ threadDelay delay
            modifyDetector fp delay

-- | process loop. Wait until a new check should be done. If the file has been
-- modified, send a notice to the FileTracker process (identified via the name),
-- and then wait for the FileTracker process to tell us that the update has been
-- dealt with, at which point we'll resume monitoring.
loop :: ModifyDetectorState -> ProcessM ()
loop st = do
    liftIO $ threadDelay (period st)
    mtime <- liftIO $ getMTime (filepath st)
    case mtime of
      Nothing -> do
          liftIO $ putStrLn $ "ModifyDetector: " ++ filepath st ++ " is missing"
          loop st
      Just lmtime -> do
          liftIO $ putStrLn $ "ModifyDetector: " ++ filepath st ++ " last modified at " ++ show lmtime
          if lmtime /= lastmodified st
              then do
                  mTracker <- whois (filepath st)
                  case mTracker of
                    Nothing -> do
                        liftIO $ putStrLn $ "ModifyDetector: no tracker registered for " ++ filepath st
                        loop st
                    Just trackerPid -> do
                        me <- self
                        recordEvent ModifyDetectorProcess (EventLocalModificationDetected (filepath st))
                        localModified (fileTrackerFromPid trackerPid) me
                        Resume <- expect
                        loop $ st { lastmodified = lmtime }
              else loop st
