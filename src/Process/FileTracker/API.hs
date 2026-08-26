module Process.FileTracker.API
  ( FileTracker
  , FileTrackerCall(..)
  , FileTrackerCast(..)
  , FileTrackerReply(..)
  , fileTrackerFromPid
  , getManifest
  , localModified
  , peerRequestedChunks
  , peerUpdatedManifest
  , peerSentChunks
  , chunkRequestTimedOut
  ) where

import Data.FileManifest (FileManifest)
import GenServer
import Node hiding (call)

import Process.Protocol

type FileTracker = Server FileTrackerCall FileTrackerCast FileTrackerReply

data FileTrackerCall
  = GetManifest

data FileTrackerReply
  = TrackerManifest FileManifest

data FileTrackerCast
  = LocalModified Pid
  | PeerRequestedChunks RequestChunks
  | PeerUpdatedManifest UpdatedManifest
  | PeerSentChunks Chunks
  | ChunkRequestTimedOut ChunkRequestId

fileTrackerFromPid :: Pid -> FileTracker
fileTrackerFromPid = serverFromPid

getManifest :: FileTracker -> ProcessM FileManifest
getManifest tracker = do
    TrackerManifest manifest <- call tracker GetManifest
    return manifest

localModified :: FileTracker -> Pid -> ProcessM ()
localModified tracker detectorPid =
    cast tracker (LocalModified detectorPid)

peerRequestedChunks :: FileTracker -> RequestChunks -> ProcessM ()
peerRequestedChunks tracker request =
    cast tracker (PeerRequestedChunks request)

peerUpdatedManifest :: FileTracker -> UpdatedManifest -> ProcessM ()
peerUpdatedManifest tracker manifest =
    cast tracker (PeerUpdatedManifest manifest)

peerSentChunks :: FileTracker -> Chunks -> ProcessM ()
peerSentChunks tracker chunks =
    cast tracker (PeerSentChunks chunks)

chunkRequestTimedOut :: FileTracker -> ChunkRequestId -> ProcessM ()
chunkRequestTimedOut tracker reqId =
    cast tracker (ChunkRequestTimedOut reqId)
