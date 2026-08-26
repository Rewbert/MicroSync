{- |
The event logger process is a small generic server that responds to requests to
modify the event log. The event log can be inspected at a later stage to see what
happened during execution.
-}
module Process.EventLogger.Logger
  ( EventLogger
  , EventLoggerCall(..)
  , EventLoggerCast(..)
  , EventLoggerReply(..)
  , eventLogger
  , eventLoggerFromPid
  , getEventLogPath
  , recordEvent
  , recordEventTo
  ) where

import Control.Monad.IO.Class
import System.Directory (createDirectoryIfMissing)
import System.IO.TimeMilli (getTimeMilli)

import Data.EventLog
import GenServer
import Node hiding (call)

-- | Since the event logger is a generic server, we wrap its Server pid
-- to hide the boring internal types used to communicate with the server.
type EventLogger = Server EventLoggerCall EventLoggerCast EventLoggerReply

data EventLoggerCall = GetEventLogPath

data EventLoggerReply = EventLogPath FilePath

data EventLoggerCast = RecordEvent ProcessKind SyncEvent

eventLoggerFromPid :: Pid -> EventLogger
eventLoggerFromPid = serverFromPid

-- | Ask the event logger for the path to its event log
getEventLogPath :: EventLogger -> ProcessM FilePath
getEventLogPath logger = do
    EventLogPath path <- call logger GetEventLogPath
    return path

-- | Ask the event logger to record an event
recordEvent :: ProcessKind -> SyncEvent -> ProcessM ()
recordEvent processKind event = do
    mLogger <- whois "eventlogger"
    case mLogger of
      Nothing -> return ()
      Just pid -> recordEventTo (eventLoggerFromPid pid) processKind event

recordEventTo :: EventLogger -> ProcessKind -> SyncEvent -> ProcessM ()
recordEventTo logger processKind event =
    cast logger (RecordEvent processKind event)

-- | Start the event logger process in the *current* process
eventLogger :: FilePath -> ProcessM ()
eventLogger syncRoot = runServer ServerSpec
    { setup      = setupLogger syncRoot
    , handleCall = handleLoggerCall
    , handleCast = handleLoggerCast
    , tearDown   = \_ -> return ()
    }

setupLogger :: FilePath -> ProcessM FilePath
setupLogger syncRoot = do
    me <- self
    register me "eventlogger"
    let logDir = eventLogDirectory syncRoot
        deleteDir = deletedFilesDirectory syncRoot
        logFile = eventLogFile syncRoot
    liftIO $ createDirectoryIfMissing True logDir
    liftIO $ createDirectoryIfMissing True deleteDir
    return logFile

handleLoggerCall :: FilePath -> EventLoggerCall -> ProcessM (FilePath, EventLoggerReply)
handleLoggerCall path GetEventLogPath =
    return (path, EventLogPath path)

handleLoggerCast :: FilePath -> EventLoggerCast -> ProcessM FilePath
handleLoggerCast path (RecordEvent processKind event) = do
    timestamp <- liftIO getTimeMilli
    liftIO $ appendEvent path timestamp processKind event
    return path
