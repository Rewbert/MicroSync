module Process.Protocol where

import Data.Int

import Data.FileChunking
import Data.FileManifest

import Node

data ChunkRequestId = ChunkRequestId Int
  deriving (Eq, Show)

data RequestChunks = RequestChunks ChunkRequestId [ChunkRef] Pid
data Chunks        = Chunks ChunkRequestId [Chunk]

data UpdatedManifest = UpdatedManifest FileManifest Pid
data LocalManifestChanged = LocalManifestChanged FilePath FileManifest Pid

data FolderSnapshot = FolderSnapshot [FilePath]

data FileVersion = FileVersion FilePath FileManifest Int64 Pid

data LocalFileAvailable = LocalFileAvailable FileVersion
data LocalFileDeleted   = LocalFileDeleted FilePath

data AnnounceLocalFile   = AnnounceLocalFile FileVersion
data AnnounceLocalDelete = AnnounceLocalDelete FilePath

data AnnounceCurrentFiles = AnnounceCurrentFiles

data PeerDiscovered = PeerDiscovered Pid
data PeerHello = PeerHello Pid
data PeerUp = PeerUp Pid
data PeerFileAvailable = PeerFileAvailable FileVersion
data PeerFileDeleted   = PeerFileDeleted FilePath

data RemoteFileAvailable = RemoteFileAvailable FileVersion
data RemoteFileDeleted   = RemoteFileDeleted FilePath
data PeerDown = PeerDown Pid ExitReason
