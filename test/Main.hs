module Main where

import Test.QuickCheck
import qualified Data.ByteString as BS
import Data.FileChunking
import Data.FileManifest

genBS :: Gen BS.ByteString
genBS = choose (1, 5000) >>= \n -> BS.pack <$> vectorOf n arbitrary

genMutation :: BS.ByteString -> Gen BS.ByteString
genMutation bs = do
    pos <- choose (0, BS.length bs - 1)
    oneof
      [ do b <- arbitrary
           let (l, r) = BS.splitAt pos bs
           return (l <> BS.singleton b <> r)
      , return (BS.take pos bs <> BS.drop (pos + 1) bs)
      ]

-- Chunking a bytestring and reassembling returns the original bytes.
prop_roundTrip :: BS.ByteString -> Bool
prop_roundTrip bs =
    decodeChunks (makeChunks bs (chunkRefs bs)) == bs

-- The total size of all chunks equals the length of the input.
prop_chunksPartition :: BS.ByteString -> Bool
prop_chunksPartition bs =
    sum (map size (chunkRefs bs)) == BS.length bs

-- Chunk offsets are contiguous starting at zero.
prop_chunksContiguous :: BS.ByteString -> Bool
prop_chunksContiguous bs =
    let refs = chunkRefs bs
    in case refs of
        []     -> True
        (r:rs) -> offset r == 0
                  && all (uncurry (==))
                         (zipWith (\a b -> (offset b, offset a + size a)) refs rs)

-- The manifest size field equals the length of the input bytes.
prop_manifestSize :: BS.ByteString -> Bool
prop_manifestSize bs =
    manifestSize (manifestFromBytes bs) == BS.length bs

-- Assembling all chunks for a manifest returns the original bytes.
prop_assembleAllChunks :: BS.ByteString -> Bool
prop_assembleAllChunks bs =
    let manifest = manifestFromBytes bs
        ch       = makeChunks bs (manifestChunks manifest)
    in assembleChunks manifest ch == Right bs

-- A node that already has all its own chunks sees none as missing.
prop_noMissingChunksSelf :: BS.ByteString -> Bool
prop_noMissingChunksSelf bs =
    let manifest = manifestFromBytes bs
        myKeys   = map chunkKey (manifestChunks manifest)
    in missingChunkRefs myKeys manifest == []

-- Every missing chunk ref is actually in the remote manifest.
prop_missingChunksAreSubset :: BS.ByteString -> BS.ByteString -> Bool
prop_missingChunksAreSubset bs1 bs2 =
    let manifest1 = manifestFromBytes bs1
        manifest2 = manifestFromBytes bs2
        myKeys    = map chunkKey (manifestChunks manifest1)
        missing   = missingChunkRefs myKeys manifest2
    in all (`elem` manifestChunks manifest2) missing

-- Full sync simulation: fetch only the missing chunks from a mutated remote
-- file and verify that assembling them recovers the remote bytes exactly.
prop_assembleAfterFetch :: BS.ByteString -> BS.ByteString -> Bool
prop_assembleAfterFetch bs1 bs2 =
    let manifest1    = manifestFromBytes bs1
        manifest2    = manifestFromBytes bs2
        myKeys       = map chunkKey (manifestChunks manifest1)
        missingRefs  = missingChunkRefs myKeys manifest2
        missingKeys  = map chunkKey missingRefs
        localChunks  = makeChunks bs1 (manifestChunks manifest1)
        remoteChunks = makeChunks bs2 (manifestChunks manifest2)
        fetched      = filter (\c -> chunkKey (ref c) `elem` missingKeys) remoteChunks
        allChunks    = localChunks ++ fetched
    in assembleChunks manifest2 allChunks == Right bs2

main :: IO ()
main = do
    putStrLn "prop_roundTrip"
    quickCheck $ forAll genBS prop_roundTrip

    putStrLn "prop_chunksPartition"
    quickCheck $ forAll genBS prop_chunksPartition

    putStrLn "prop_chunksContiguous"
    quickCheck $ forAll genBS prop_chunksContiguous

    putStrLn "prop_manifestSize"
    quickCheck $ forAll genBS prop_manifestSize

    putStrLn "prop_assembleAllChunks"
    quickCheck $ forAll genBS prop_assembleAllChunks

    putStrLn "prop_noMissingChunksSelf"
    quickCheck $ forAll genBS prop_noMissingChunksSelf

    putStrLn "prop_missingChunksAreSubset"
    quickCheck $ forAll2 genBS genBS prop_missingChunksAreSubset

    putStrLn "prop_assembleAfterFetch"
    quickCheck $ forAll genBS $ \bs1 ->
                 forAll (genMutation bs1) $ \bs2 ->
                 prop_assembleAfterFetch bs1 bs2
