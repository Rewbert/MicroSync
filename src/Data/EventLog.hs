{- |
This module contains supporting code for the event logger process. It describes
the kinds of events that can be logged, and how to render them as line-oriented
records. The records are intentionally descriptive rather than compressed, since
the log is meant to be inspected while developing the example application.
-}
module Data.EventLog
  ( FileSummary(..)
  , ProcessKind(..)
  , SyncEvent(..)
  , fileSummaryFromManifest
  , eventLogDirectory
  , deletedFilesDirectory
  , eventLogFile
  , renderEvent
  , appendEvent
  ) where

import Data.Int
import System.IO (appendFile)

import Data.FileManifest
import Data.Path
import Node
import Process.Protocol

-- | Summary of a file. It records the path to the file, the size of the file
-- manifest, and the number of chunks that make up the contents of the file.
data FileSummary = FileSummary FilePath Int Int

-- | The kind of process that emitted an event. This is deliberately about the
-- role in the supervision tree rather than the concrete pid, since pids are
-- already included by individual events when they are meaningful.
data ProcessKind
  = MicroSyncProcess
  | FolderManagerProcess
  | FolderScannerProcess
  | FileTrackerProcess
  | ModifyDetectorProcess
  | FileAccessorProcess
  | PeerProcess
  | PeerConnectorProcess
  | EventLoggerProcess

-- | Events that can be logged. I think most of them are descriptive enough to
-- not warrant a further explanation... we'll see if I remember all of them!
data SyncEvent
  = EventSyncStarted FilePath
  | EventLocalModificationDetected FilePath
  | EventLocalFileAvailable FileVersion
  | EventLocalFileDeleted FilePath
  | EventRemoteFileAvailable FileVersion
  | EventRemoteFileDeleted FilePath
  | EventPeerDiscovered Pid
  | EventPeerConnected Pid
  | EventPeerDisconnected Pid ExitReason
  | EventTrackerStarted FilePath
  | EventTrackerStopped FilePath
  | EventRemoteUpdateIgnored FilePath
  | EventRemoteUpdateApplied FileVersion
  | EventDeletedFileArchived FilePath FilePath
  | EventRemoteDeleteApplied FilePath
  | EventRemoteDeleteIgnored FilePath
  | EventRemoteDeleteFailed FilePath
  | EventChunkRequestSent FilePath ChunkRequestId Int Pid
  | EventChunkRequestReceived FilePath ChunkRequestId Int Pid
  | EventChunkRequestTimedOut FilePath ChunkRequestId
  | EventFileUpdateApplied FileSummary
  | EventFileUpdateFailed FilePath Int

fileSummaryFromManifest :: FilePath -> FileManifest -> FileSummary
fileSummaryFromManifest path manifest =
    FileSummary path (manifestSize manifest) (length (manifestChunks manifest))

-- | Where to find the event log file
eventLogDirectory :: FilePath -> FilePath
eventLogDirectory root =
    joinPath root ".microsync"

-- | Where to temporarily keep files removed by remote delete messages.
deletedFilesDirectory :: FilePath -> FilePath
deletedFilesDirectory root =
    joinPath (eventLogDirectory root) "deleted-files"

-- | The compelte path to the event log file, relative to the root that is
-- being synced
eventLogFile :: FilePath -> FilePath
eventLogFile root =
    joinPath (eventLogDirectory root) "events.log"

-- | Render a complete event to log as a string
renderEvent :: Int -> ProcessKind -> SyncEvent -> String
renderEvent timestamp processKind event =
    unwords ([timestampField timestamp, processKindField processKind] ++ renderEventFields event) ++ "\n"

-- | Append the event to the event log file
appendEvent :: FilePath -> Int -> ProcessKind -> SyncEvent -> IO ()
appendEvent path timestamp processKind event =
    appendFile path (renderEvent timestamp processKind event)

-- | A helper that renders the fields of an event
renderEventFields :: SyncEvent -> [String]
renderEventFields (EventSyncStarted root) =
    [eventField "sync-started", rootField root]
renderEventFields (EventLocalModificationDetected path) =
    [eventField "local-modification-detected", filePathField path]
renderEventFields (EventLocalFileAvailable version) =
    eventField "local-file-available" : renderFileVersion trackerPidField version
renderEventFields (EventLocalFileDeleted path) =
    [eventField "local-file-deleted", filePathField path]
renderEventFields (EventRemoteFileAvailable version) =
    eventField "remote-file-available" : renderFileVersion remoteTrackerPidField version
renderEventFields (EventRemoteFileDeleted path) =
    [eventField "remote-file-deleted", filePathField path]
renderEventFields (EventPeerDiscovered pid) =
    [eventField "peer-discovered", peerPidField pid]
renderEventFields (EventPeerConnected pid) =
    [eventField "peer-connected", peerPidField pid]
renderEventFields (EventPeerDisconnected pid reason) =
    [eventField "peer-disconnected", peerPidField pid, reasonField reason]
renderEventFields (EventTrackerStarted path) =
    [eventField "tracker-started", filePathField path]
renderEventFields (EventTrackerStopped path) =
    [eventField "tracker-stopped", filePathField path]
renderEventFields (EventRemoteUpdateIgnored path) =
    [eventField "remote-update-ignored", filePathField path]
renderEventFields (EventRemoteUpdateApplied version) =
    eventField "remote-update-applied" : renderFileVersion remoteTrackerPidField version
renderEventFields (EventDeletedFileArchived path archivePath) =
    [eventField "deleted-file-archived", filePathField path, archivePathField archivePath]
renderEventFields (EventRemoteDeleteApplied path) =
    [eventField "remote-delete-applied", filePathField path]
renderEventFields (EventRemoteDeleteIgnored path) =
    [eventField "remote-delete-ignored", filePathField path]
renderEventFields (EventRemoteDeleteFailed path) =
    [eventField "remote-delete-failed", filePathField path]
renderEventFields (EventChunkRequestSent path reqId count pid) =
    [ eventField "chunk-request-sent"
    , filePathField path
    , requestField reqId
    , requestedChunksField count
    , peerPidField pid
    ]
renderEventFields (EventChunkRequestReceived path reqId count pid) =
    [ eventField "chunk-request-received"
    , filePathField path
    , requestField reqId
    , requestedChunksField count
    , peerPidField pid
    ]
renderEventFields (EventChunkRequestTimedOut path reqId) =
    [eventField "chunk-request-timed-out", filePathField path, requestField reqId]
renderEventFields (EventFileUpdateApplied summary) =
    eventField "file-update-applied" : renderFileSummary summary
renderEventFields (EventFileUpdateFailed path missingCount) =
    [eventField "file-update-failed", filePathField path, missingChunksField missingCount]

renderFileSummary :: FileSummary -> [String]
renderFileSummary (FileSummary path size chunks) =
    [filePathField path, fileSizeField size, chunkCountField chunks]

renderFileVersion :: (Pid -> String) -> FileVersion -> [String]
renderFileVersion pidField (FileVersion path manifest mtime trackerPid) =
    [ filePathField path
    , fileSizeField (manifestSize manifest)
    , chunkCountField (length (manifestChunks manifest))
    , mtimeField mtime
    , pidField trackerPid
    ]

timestampField :: Int -> String
timestampField timestamp = "timestamp=" ++ show timestamp

processKindField :: ProcessKind -> String
processKindField processKind =
    "process=" ++ renderProcessKind processKind

renderProcessKind :: ProcessKind -> String
renderProcessKind MicroSyncProcess      = "microsync"
renderProcessKind FolderManagerProcess  = "folder-manager"
renderProcessKind FolderScannerProcess  = "folder-scanner"
renderProcessKind FileTrackerProcess    = "file-tracker"
renderProcessKind ModifyDetectorProcess = "modify-detector"
renderProcessKind FileAccessorProcess   = "file-accessor"
renderProcessKind PeerProcess           = "peer"
renderProcessKind PeerConnectorProcess  = "peer-connector"
renderProcessKind EventLoggerProcess    = "event-logger"

eventField :: String -> String
eventField eventName = "event=" ++ eventName

rootField :: FilePath -> String
rootField path = "sync_root=" ++ show path

filePathField :: FilePath -> String
filePathField path = "file_path=" ++ show path

archivePathField :: FilePath -> String
archivePathField path = "archive_path=" ++ show path

trackerPidField :: Pid -> String
trackerPidField pid = "tracker_pid=" ++ show (show pid)

remoteTrackerPidField :: Pid -> String
remoteTrackerPidField pid = "remote_tracker_pid=" ++ show (show pid)

peerPidField :: Pid -> String
peerPidField pid = "peer_pid=" ++ show (show pid)

reasonField :: ExitReason -> String
reasonField reason = "exit_reason=" ++ show (show reason)

requestField :: ChunkRequestId -> String
requestField (ChunkRequestId reqId) = "chunk_request_id=" ++ show reqId

requestedChunksField :: Int -> String
requestedChunksField count = "requested_chunk_count=" ++ show count

fileSizeField :: Int -> String
fileSizeField size = "file_size=" ++ show size

chunkCountField :: Int -> String
chunkCountField chunks = "chunk_count=" ++ show chunks

missingChunksField :: Int -> String
missingChunksField missing = "missing_chunk_count=" ++ show missing

mtimeField :: Int64 -> String
mtimeField mtime = "mtime=" ++ show mtime
