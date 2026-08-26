{- | This module implements chunking of files. It implements content derived
chunking, meaning that chunks will become different sizes etc. The pro is that
adding e.g. a byte to the beginning of a file doesn't change every subsequent
chunk, but rather one the first few chunks.

It is all very exciting, and I will document it more here later. I look forward
to showing Koen.
-}
module Data.FileChunking (
  -- * Types
  ChunkedFile(..),
  ChunkRef(..),
  Chunk(..),

  -- * Encoding a file as a chunkedfile
  encodeFile,

  -- * Decoding chunks into a bytestring
  decodeChunks,

  -- * Convenience function
  chunkRefs,
  readChunk,
  readChunks,
  makeChunks
) where

import Data.Bits
import Data.Word

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

-- | A representation of a chunked file
data ChunkedFile = ChunkedFile
  { filepath :: FilePath -- ^ The path to the file on the disk
  , chunks   :: [ChunkRef] -- ^ Metadata for the chunks that make up the file
  } deriving (Eq, Show)

-- | Metadata describing a chunk of a file.
data ChunkRef = ChunkRef
  { hash    :: Int        -- ^ Hash of the chunk
  , offset  :: Int        -- ^ Offset of the chunk in the file
  , size    :: Int        -- ^ Size of the chunk
  } deriving (Eq, Show)

-- | A chunk reference paired with the bytes it describes.
data Chunk = Chunk
  { ref     :: ChunkRef   -- ^ Metadata for the chunk
  , content :: ByteString -- ^ The data of the chunk
  } deriving (Eq, Show)

-- | Encode the contents of a file as a list of chunks.
encodeFile :: FilePath -> IO ChunkedFile
encodeFile path = do
  bs <- BS.readFile path
  return (chunkBytes path bs)

-- | Encode a bytestring as a list of chunks.
chunkBytes :: FilePath -> ByteString -> ChunkedFile
chunkBytes path bs = ChunkedFile
  { filepath = path
  , chunks   = chunkRefs bs
  }

-- | Encode a bytestring as chunk references, without attaching a filepath.
chunkRefs :: ByteString -> [ChunkRef]
chunkRefs bs = go 0 0
  where
    -- length of the entire bytestring
    len :: Int
    len = BS.length bs

    -- start is the start (inclusive) if the current chunk, and pos is the
    -- current position being considered for chunk termination
    go :: Int -> Int -> [ChunkRef]
    go start pos
        -- if we are at the end of the file, create a chunk
      | pos >= len =
          if start < len
          then [makeChunkRef bs (start, len)]
          else []
        
        -- if we should create a chunk of the current [start, pos)
      | shouldCut chunkSize nextPos =
          makeChunkRef bs (start, nextPos) : go nextPos nextPos
        
        -- otherwise, simply proceed one step and consider again
      | otherwise = go start nextPos
      where
        nextPos = pos + 1
        chunkSize = nextPos - start

    -- we decide to create a chunk if either
    -- 1: we have exceeded the max chunk size or
    -- 2: we have exceeded the minimum chunk size _and_
    --    the chunk size is larger than the window size used for hashing _and_
    --    the hash from the current window produces the boundary hash
    shouldCut :: Int -> Int -> Bool
    shouldCut chunkSize boundaryEnd =
      chunkSize >= maxChunkSize ||
      (chunkSize >= minChunkSize &&
       chunkSize >= windowSize &&
       isBoundary (boundaryHashAt bs boundaryEnd))

-- | Materialize all chunks for an already-loaded bytestring.
makeChunks :: ByteString -> [ChunkRef] -> [Chunk]
makeChunks bs = map (makeChunk bs)

-- | Read and materialize one chunk from a file.
readChunk :: FilePath -> ChunkRef -> IO Chunk
readChunk path chunkRef = do
  bs <- BS.readFile path
  return (makeChunk bs chunkRef)

-- | Read and materialize all chunks from a chunked file manifest.
readChunks :: ChunkedFile -> IO [Chunk]
readChunks cf = do
  bs <- BS.readFile (filepath cf)
  return (makeChunks bs (chunks cf))

-- | Decode chunk payloads as a single bytestring.
decodeChunks :: [Chunk] -> ByteString
decodeChunks = BS.concat . map content

-- | Create a chunk reference for the bytestring between the low and high index.
--
-- low is inclusive, while high is exclusive
makeChunkRef :: ByteString -> (Int, Int) -> ChunkRef
makeChunkRef bs bounds@(low, _) = ChunkRef
  { hash   = contentHash chunkContent
  , offset = low
  , size   = BS.length chunkContent
  }
  where
    chunkContent = slice bs bounds

-- | Small deterministic content hash for prototype manifests.
contentHash :: ByteString -> Int
contentHash = BS.foldl' step 5381
  where
    step acc byte = ((acc * 33) + fromIntegral byte) `mod` 65521

-- | Materialize a chunk payload from a chunk reference.
--
-- NOTE: this uses copy, to not retain a pointer back into the original
-- bytestring.
makeChunk :: ByteString -> ChunkRef -> Chunk
makeChunk bs chunkRef = Chunk
  { ref     = chunkRef
  , content = BS.copy (slice bs (offset chunkRef, offset chunkRef + size chunkRef))
  }

-- | Take the bytes in the interval [low, high).
-- Low is inclusive, high is exclusive. This gives the nice one-liner below
slice :: ByteString -> (Int, Int) -> ByteString
slice bs (low, high) = BS.take (high - low) (BS.drop low bs)

----------

-- | Minimum size of a chunk
minChunkSize :: Int
minChunkSize = 8

-- | Maximum size of a chunk
maxChunkSize :: Int
maxChunkSize = 32

-- | Boundary mask, which controls how large the chunks will become (average)
boundaryMask :: Word64
boundaryMask = 0x7

-- | Number of local bytes that influence a natural chunk boundary.
windowSize :: Int
windowSize = 8

-- | Is the hash marking a chunk boundary?
isBoundary :: Word64 -> Bool
isBoundary rollingHash = rollingHash .&. boundaryMask == 0

-- | Hash the local window ending at the candidate boundary.
--
-- The end offset is exclusive. Callers must only pass offsets where a full
-- window is available.
boundaryHashAt :: ByteString -> Int -> Word64
boundaryHashAt bs end = mix64 (go (end - windowSize) startHash)
  where
    -- hash to start from!
    startHash :: Word64
    startHash = 0

    go :: Int -> Word64 -> Word64
    go pos h
        -- if there are not windowSize bytes left to consider
      | pos >= end = h
      | otherwise = go (pos + 1) (updateRollingHash h (BS.index bs pos))

-- | Update a rolling hash with a new observed byte
updateRollingHash :: Word64 -> Word8 -> Word64
updateRollingHash h byte = (h `shiftL` 1) + gearTable byte

-- | Map a byte to a deterministic, random-looking word.
gearTable :: Word8 -> Word64
gearTable byte = mix64 (fromIntegral byte + 0x9e3779b97f4a7c15)

-- | Mix bits so low-bit boundary checks can depend on the whole input word.
mix64 :: Word64 -> Word64
mix64 x0 =
  let x1 = (x0 `xor` (x0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
      x2 = (x1 `xor` (x1 `shiftR` 27)) * 0x94d049bb133111eb
  in x2 `xor` (x2 `shiftR` 31)
