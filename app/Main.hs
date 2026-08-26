module Main where

import qualified Data.ByteString as BS
import System.Environment (getArgs)

import Data.FileChunking
import Data.FileManifest
import Process.FolderManager.Manager (defaultScanPeriod)
import Process.Peer.Connector (defaultPeerDiscoveryPeriod)
import Process.MicroSync
import Node

defaultPath :: FilePath
defaultPath = "examplefiles"

defaultPort :: Int
defaultPort = 3232

data MainConfig = MainConfig
  { mainFolder      :: FilePath
  , mainPort        :: Int
  , mainPeerAddress :: Maybe (String, Int)
  }

main :: IO ()
main = do
  args <- getArgs
  let cfg = parseArgs args

  runNode defaultFlags (mkNodeConfig ("127.0.0.1", mainPort cfg)) $
    runProcessM $
      microsync MicroSyncConfig
        { syncFolder              = mainFolder cfg
        , syncPeerAddress         = mainPeerAddress cfg
        , syncScanPeriod          = defaultScanPeriod
        , syncPeerDiscoveryPeriod = defaultPeerDiscoveryPeriod
        }


  -- mt <- getMTime path
  -- putStrLn $ "last modified: " ++ show mt

  -- original <- BS.readFile path
  -- loadAndCompareTwo original
  -- loadAndCompareManifests original

  -- chunked <- encodeFile path
  -- let refs = chunks chunked
  --     byteCount = BS.length original
  --     chunkCount = length refs
  --     payloads = makeChunks original refs
  --     rebuilt = decodeChunks payloads

  -- putStrLn ("file: " ++ filepath chunked)
  -- putStrLn ("bytes: " ++ show byteCount)
  -- putStrLn ("chunks: " ++ show chunkCount)
  -- putStrLn ("average chunk size: " ++ averageSize byteCount chunkCount)
  -- putStrLn ("roundtrip ok: " ++ show (rebuilt == original))
  -- putStrLn ("offsets: " ++ show (map offset refs))
  -- putStrLn ("sizes: " ++ show (map size refs))
  -- putStrLn ("hashes: " ++ show (map hash refs))

averageSize :: Int -> Int -> String
averageSize _ 0 = "n/a"
averageSize bytes chunkCount = show (bytes `div` chunkCount)

parseArgs :: [String] -> MainConfig
parseArgs [] =
    MainConfig defaultPath defaultPort Nothing
parseArgs [folder] =
    MainConfig folder defaultPort Nothing
parseArgs [folder, localPort] =
    MainConfig folder (readPort "local port" localPort) Nothing
parseArgs [folder, localPort, peerHost, peerPort] =
    MainConfig
      folder
      (readPort "local port" localPort)
      (Just (peerHost, readPort "peer port" peerPort))
parseArgs _ =
    error "usage: MicroSync [folder] [localPort] [peerHost peerPort]"

readPort :: String -> String -> Int
readPort label input =
    case reads input of
      [(port, "")] -> port
      _            -> error $ "invalid " ++ label ++ ": " ++ input

loadAndCompareTwo :: BS.ByteString -> IO ()
loadAndCompareTwo original = do
  let --modified = BS.cons 42 original
      modified = BS.snoc original 42

      -- modified = let (h1, h2) = BS.splitAt (BS.length original `div` 2) original
      --            in BS.append h1 (BS.cons 42 h2)

      first = chunkRefs original
      secon = chunkRefs modified

      paddedOrigHashes = showAndPad $ map hash first
      paddedModiHashes = showAndPad $ map hash secon

      produceOutput orig modi =
        concat ["orig = ", orig, " modi = ", modi, " ", show (orig == modi)]

      output = unlines $ zipWith produceOutput paddedOrigHashes paddedModiHashes
  
  putStrLn $ "number of chunks in orig: " ++ show (length first)
  putStrLn $ "number of chunks in modi: " ++ show (length secon)
  putStrLn output

  where
    showAndPad :: Show a => [a] -> [String]
    showAndPad xs = let showed = map show xs
                        
                        maxl = foldl max 0 (map length showed)

                    in map (\str -> if length str < maxl then str ++ replicate (maxl - length str) ' ' else str) showed

loadAndCompareManifests :: BS.ByteString -> IO ()
loadAndCompareManifests original = do
  let modified = BS.snoc original 42

      orig = manifestFromBytes original
      modi = manifestFromBytes modified

      missingChunks = missingChunkRefs (map chunkKey (manifestChunks orig)) modi

      -- mocking that I fetched the remote chunks
      theRetrievedChunks = makeChunks modified missingChunks

      alreadyKnownChunks = makeChunks original (manifestChunks orig)

      new = assembleChunks modi (theRetrievedChunks ++ alreadyKnownChunks)

  putStrLn $ show missingChunks
  
  case new of
    Left mc -> putStrLn $ "I still need these chunks: " ++ show mc
    Right bs -> putStrLn $ "new bytestring matches the expected: " ++ show (bs == modified)
