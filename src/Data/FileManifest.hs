{- | This module implements a more high-level view that the file-tracker
process can use. A file is represented into a manifest, which records information
about which chunks it has and so on. If a process updates its local file it can
transmit the new file manifest to the peer nodes, which can then compute which
chunks they should ask for.

The idea is that a local node keeps track of file manifests for the file that it
watches. If a file change is detected, a new manifest is computed and broadcasted
to the peer nodes.
They will use the manifest with missingChunkRefs to figure out what chunks to
ask me to send. Once I've sent them, they will use assembleChunks to build the
final file. The failure case in assembleChunks is there in case a requested chunk
gets dropped during transit or something, but I suspect that I will be able to
drop this failure case completely.
-}
module Data.FileManifest where

import Data.List
import Data.Maybe
import qualified Data.ByteString as BS

import Data.FileChunking

strictReadFile :: FilePath -> IO BS.ByteString
strictReadFile fp = do
    bs <- BS.readFile fp
    forceByteString bs `seq` return bs

forceByteString :: BS.ByteString -> ()
forceByteString bs = BS.length bs `seq` ()

forceChunkRef :: ChunkRef -> ()
forceChunkRef (ChunkRef h o s) = h `seq` o `seq` s `seq` ()

forceChunkRefs :: [ChunkRef] -> ()
forceChunkRefs [] = ()
forceChunkRefs (c:cs) = forceChunkRef c `seq` forceChunkRefs cs

forceChunk :: Chunk -> ()
forceChunk (Chunk ref bytes) =
    forceChunkRef ref `seq` forceByteString bytes

forceChunks :: [Chunk] -> ()
forceChunks [] = ()
forceChunks (c:cs) = forceChunk c `seq` forceChunks cs

forceFileManifest :: FileManifest -> ()
forceFileManifest (FileManifest path total chunks) =
    forceMaybeString path `seq` total `seq` forceChunkRefs chunks

forceMaybeString :: Maybe String -> ()
forceMaybeString Nothing = ()
forceMaybeString (Just str) = forceString str

forceString :: String -> ()
forceString [] = ()
forceString (c:cs) = c `seq` forceString cs

-- | A chunk key, identifying an individual chunk
data ChunkKey = ChunkKey
  { keyHash :: Int -- ^ Hash of the chunk, identifying the content
  , keySize :: Int -- ^ Size of the chunk
  } deriving (Eq, Show)

-- | A file manifest, recording information about a version of a file
data FileManifest = FileManifest
  { manifestPath   :: Maybe FilePath -- ^ Path to the file
  , manifestSize   :: Int            -- ^ Size of the file
  , manifestChunks :: [ChunkRef]     -- ^ Meta-data about the chunks of the files
  } deriving (Eq, Show)

-- | Convert a ChunkRef to a ChunkKey
chunkKey :: ChunkRef -> ChunkKey
chunkKey cr = ChunkKey { keyHash = hash cr
                       , keySize = size cr
                       }

-- | Turn the contents of a file into a file manifest
manifestFromBytes :: BS.ByteString -> FileManifest
manifestFromBytes bs =
    let chunks = chunkRefs bs
        totalSize = sum $ map size chunks
        manifest = FileManifest { manifestPath   = Nothing
                                , manifestSize   = totalSize
                                , manifestChunks = chunks
                                }
    in forceFileManifest manifest `seq` manifest

-- | Create a file manifest from a file path
manifestFromPath :: FilePath -> IO FileManifest
manifestFromPath fp = do
    contents <- strictReadFile fp
    let manifest = (manifestFromBytes contents) { manifestPath = Just fp }
    forceFileManifest manifest `seq` return manifest

-- | Given the known chunk keys, and a new file manifest that a remote node has
-- told us it has, compute which of the new manifests chunks are unknown to us.
-- Once we know that, we can ask that the remote node sends us those chunks.
missingChunkRefs :: [ChunkKey] -> FileManifest -> [ChunkRef]
missingChunkRefs myAvailableKeys newManifest =
    filter (\cr -> chunkKey cr `notElem` myAvailableKeys) $
      manifestChunks newManifest

-- | Given a new file manifest and a list of known chunks, either compute which
-- chunks are missing, or produce the bytestring of the contents.
assembleChunks :: FileManifest -> [Chunk] -> Either [ChunkRef] BS.ByteString
assembleChunks newManifest knownChunks =
    let withChunks = map maybeAttachChunk (manifestChunks newManifest)
        missingChunks = map fst $ filter (isNothing . snd) withChunks
    in case missingChunks of
        [] -> let assembled = decodeChunks $ map (fromJust . snd) withChunks
              in forceByteString assembled `seq` Right assembled
        _ -> forceChunkRefs missingChunks `seq` Left missingChunks
  where
    maybeAttachChunk :: ChunkRef -> (ChunkRef, Maybe Chunk)
    maybeAttachChunk cr =
      (cr, find (\c -> chunkKey cr == chunkKey (ref c)) knownChunks)
