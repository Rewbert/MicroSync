module Process.FileTracker.FileAccessor where

import Control.Monad.IO.Class
import qualified Data.ByteString as BS

import Data.FileChunking (Chunk, ChunkRef, makeChunks)
import Data.FileManifest
import GenServer
import Node hiding (call)

-- * File accessor server API

type FileAccessor = Server FileAccessorCall FileAccessorCast FileAccessorReply

data FileAccessorCall
  = ReadManifest
  | ReadChunks [ChunkRef]
  | PlanUpdate FileManifest
  | ApplyUpdate FileManifest [Chunk]

data FileAccessorCast = FileAccessorNoop

data FileAccessorReply
  = ManifestReply FileManifest
  | ChunksReply [Chunk]
  | MissingChunksReply [ChunkRef]
  | UpdateReply UpdateResult

data UpdateResult
  = UpdateApplied
  | UpdateMissing [ChunkRef]
  deriving (Eq, Show)

fileAccessorFromPid :: Pid -> FileAccessor
fileAccessorFromPid = serverFromPid

readManifest :: FileAccessor -> ProcessM FileManifest
readManifest accessor = do
    ManifestReply manifest <- call accessor ReadManifest
    return manifest

readChunks :: FileAccessor -> [ChunkRef] -> ProcessM [Chunk]
readChunks accessor chunkRefs = do
    ChunksReply chunks <- call accessor (ReadChunks chunkRefs)
    return chunks

planUpdate :: FileAccessor -> FileManifest -> ProcessM [ChunkRef]
planUpdate accessor newManifest = do
    MissingChunksReply missing <- call accessor (PlanUpdate newManifest)
    return missing

applyUpdate :: FileAccessor -> FileManifest -> [Chunk] -> ProcessM UpdateResult
applyUpdate accessor newManifest newChunks = do
    UpdateReply result <- call accessor (ApplyUpdate newManifest newChunks)
    return result

-- * Main file accessor process loop

fileAccessor :: FilePath -> ProcessM ()
fileAccessor fp = runServer ServerSpec
    { setup      = return fp
    , handleCall = handleAccessorCall
    , handleCast = handleAccessorCast
    , tearDown   = \_ -> return ()
    }

-- * Handlers

handleAccessorCall :: FilePath -> FileAccessorCall -> ProcessM (FilePath, FileAccessorReply)
handleAccessorCall fp ReadManifest = do
    manifest <- liftIO $ manifestFromPath fp
    forceFileManifest manifest `seq` return (fp, ManifestReply manifest)
handleAccessorCall fp (ReadChunks chunkrefs) = do
    bs <- liftIO $ strictReadFile fp
    let chunks = makeChunks bs chunkrefs
    forceChunks chunks `seq` return (fp, ChunksReply chunks)
handleAccessorCall fp (PlanUpdate newmanifest) = do
    bs <- liftIO $ strictReadFile fp
    let localmanifest = manifestFromBytes bs
        missingChunks  = whatChunksDoIWant localmanifest newmanifest
    forceChunkRefs missingChunks `seq` return (fp, MissingChunksReply missingChunks)
handleAccessorCall fp (ApplyUpdate newmanifest newchunks) = do
    bs <- liftIO $ strictReadFile fp
    let localmanifest = manifestFromBytes bs
        knownchunks   = makeChunks bs (manifestChunks localmanifest)
    forceChunks newchunks `seq` forceChunks knownchunks `seq`
      case assembleChunks newmanifest (newchunks ++ knownchunks) of
        Left missingChunks ->
            return (fp, UpdateReply (UpdateMissing missingChunks))
        Right assembled -> do
            forceByteString assembled `seq` return ()
            liftIO $ BS.writeFile fp assembled
            return (fp, UpdateReply UpdateApplied)

handleAccessorCast :: FilePath -> FileAccessorCast -> ProcessM FilePath
handleAccessorCast fp FileAccessorNoop = return fp

-- * Helpers

-- | Compare a local filemanifest with a remote, updated one, to figure out what
-- chunks to request
whatChunksDoIWant :: FileManifest -> FileManifest -> [ChunkRef]
whatChunksDoIWant localmanifest newmanifest =
    missingChunkRefs (map chunkKey $ manifestChunks localmanifest) newmanifest
