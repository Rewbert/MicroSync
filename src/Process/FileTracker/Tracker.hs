{- | This process tracks an individual file. It owns a small nested supervision
tree that keeps the file accessor and modification detector online, while the
tracker itself exposes a typed GenServer API to the folder manager and peer
trackers.

It registers itself with the local node under the filepath it tracks.
-}
module Process.FileTracker.Tracker where

import Control.Concurrent (threadDelay)
import Control.Monad.IO.Class

import Data.EventLog
import Data.FileChunking (Chunk, ChunkRef)
import Data.FileManifest (FileManifest)
import GenServer (ServerSpec(..), runServer)
import Node
import Supervisor

import Process.FileTracker.API
import qualified Process.FileTracker.FileAccessor as FA
import Process.FileTracker.ModifyDetector hiding (filepath)
import Process.EventLogger.Logger
import Process.Protocol

-- | The state of a file tracker
data FileTrackerSt = FileTrackerSt
  { filepath           :: FilePath -- ^ The underlying file to track
  , managerPid         :: Pid      -- ^ The pid of the folder manager that owns the tracker
  , serviceSupervisor  :: Pid      -- ^ The pid of the supervisor that manages the accessor and detector
  , nextChunkRequestId :: Int      -- ^ ID generator for when requesting chunks
  , pendingUpdate      :: Maybe PendingUpdate -- ^ If we are in the middle of requesting blocks
  }

-- | The state of a pending update
data PendingUpdate = PendingUpdate
  { pendingRequestId :: ChunkRequestId -- ^ ID to use when requesting blocks
  , pendingManifest  :: FileManifest   -- ^ The file we want to construct
  , pendingPeer      :: Pid            -- ^ The peer we are asking for chunks
  , pendingMissing   :: [ChunkRef]     -- ^ The missing chunks
  , pendingFetched   :: [Chunk]        -- ^ Partially fetched missing chunks
  , attemptsLeft     :: Int            -- ^ If fetching fails, this controls when we stop
  }

-- | How many times we try to fetch a remote file
maxUpdateAttempts :: Int
maxUpdateAttempts = 3

-- | After how long we consider a request to have failed
chunkRequestTimeout :: Int
chunkRequestTimeout = 10000000

-- | The top-level tracker process. Internally spawned as a generic server
fileTracker :: Pid -> FilePath -> ProcessM ()
fileTracker parent fp = runServer ServerSpec
    { setup      = setupTracker parent fp
    , handleCall = handleTrackerCall
    , handleCast = handleTrackerCast
    , tearDown   = tearDownTracker
    }

-- | The file tracker setup spawns the helper processes under a supervisor, to
-- ensure that they remain alive.
setupTracker :: Pid -> FilePath -> ProcessM FileTrackerSt
setupTracker parent fp = do
    s <- self
    register s fp

    sup <- supervise $ SupervisorSpec
      { strategy  = OneForOne
      , intensity = 10
      , period    = 60000
      , children  =
          [ ChildSpec
              { childName    = "modifydetector"
              , childStart   = modifyDetector fp 2000000
              , childNode    = Nothing
              , childRestart = Permanent
              }
          , ChildSpec
              { childName    = "fileaccessor"
              , childStart   = FA.fileAccessor fp
              , childNode    = Nothing
              , childRestart = Permanent
              }
          ]
      }

    return FileTrackerSt
      { filepath           = fp
      , managerPid         = parent
      , serviceSupervisor  = sup
      , nextChunkRequestId = 0
      , pendingUpdate      = Nothing
      }

-- | During teardown, tell the private supervisor to terminate its supporting
-- processes. This is intentionally one-way: if the supervisor has already died,
-- a synchronous stop would wait forever for a reply that cannot arrive.
tearDownTracker :: FileTrackerSt -> ProcessM ()
tearDownTracker st =
    exit (serviceSupervisor st) ExitShutdown

-- | A call to return the manifest of the tracked file. Synchronous.
handleTrackerCall :: FileTrackerSt -> FileTrackerCall -> ProcessM (FileTrackerSt, FileTrackerReply)
handleTrackerCall st GetManifest = do
    accessor <- getAccessor (serviceSupervisor st)
    manifest <- FA.readManifest accessor
    return (st, TrackerManifest manifest)

-- | Handles asynchronous requests. Asynchronous requests to the server right now are
--
-- 1. the detector detected that the local file has changed
-- 2. a remote peer filetracker requested some of our chunks
-- 3. a peer informs us that its file manifest has changed, and that we may want to
--    look at it and act on it (update our version of the file)
-- 4. a spawned timer process informs us that we should consider a request for
--    chunks from a remote peer as timed out
--
-- I think I want to change this at some point. I am not too fond of the fact that the
-- server exposes, as part of its API, a functionality that is used by the internals.
--
handleTrackerCast :: FileTrackerSt -> FileTrackerCast -> ProcessM FileTrackerSt
handleTrackerCast st (LocalModified detectorPid) =
    modifiedHandler st detectorPid
handleTrackerCast st (PeerRequestedChunks request) =
    requestChunksHandler st request
handleTrackerCast st (PeerUpdatedManifest manifest) =
    updatedManifestHandler st manifest
handleTrackerCast st (PeerSentChunks chunks) =
    chunksHandler st chunks
handleTrackerCast st (ChunkRequestTimedOut reqId) =
    timeoutHandler st reqId

-- | When the detector tells us that the local file is changed, we ask the
-- accessor for the manifest, and send it up to the folder manager. It will
-- make decisions of whether we should update the file or not.
--
-- We then inform the detector to continue detecting. It will have paused until
-- we confirmed that we've taken notice.
modifiedHandler :: FileTrackerSt -> Pid -> ProcessM FileTrackerSt
modifiedHandler st detectorPid = do
    liftIO $ putStrLn $ "FileTracker: I was notified that the file has been modified"

    accessor <- getAccessor (serviceSupervisor st)
    manifest <- FA.readManifest accessor
    me <- self
    send (managerPid st) (LocalManifestChanged (filepath st) manifest me)
    send detectorPid Resume
    return st

-- | A remote peer has asked us for some chunks of the underlying file. We ask the
-- accessor service for the chunks, which will read them from the file.
requestChunksHandler :: FileTrackerSt -> RequestChunks -> ProcessM FileTrackerSt
requestChunksHandler st (RequestChunks reqId cs requester) = do
    liftIO $ putStrLn $ "FileTracker: received a request for " ++ show (length cs) ++ " chunks"
    recordEvent FileTrackerProcess (EventChunkRequestReceived (filepath st) reqId (length cs) requester)
    accessor <- getAccessor (serviceSupervisor st)
    chunks <- FA.readChunks accessor cs
    peerSentChunks (fileTrackerFromPid requester) (Chunks reqId chunks)
    return st

-- | Our manager has told us to update our file according to the manifest, and that the
-- given peer is who we should ask for the chunks. This is where most of the interesting
-- work in this process happens.
updatedManifestHandler :: FileTrackerSt -> UpdatedManifest -> ProcessM FileTrackerSt
updatedManifestHandler st (UpdatedManifest manifest peer) = do
    accessor <- getAccessor (serviceSupervisor st)
    missing <- FA.planUpdate accessor manifest
    continueUpdate st accessor manifest peer missing [] maxUpdateAttempts

-- | Someone has sent us some chunks, and we deal with it by inspecting our
-- pending update state.
chunksHandler :: FileTrackerSt -> Chunks -> ProcessM FileTrackerSt
chunksHandler st (Chunks reqId chunks) =
    case pendingUpdate st of
      Just pending
          -- if these are the chunks we've been waiting for
        | pendingRequestId pending == reqId -> do
            accessor <- getAccessor (serviceSupervisor st)
            let fetched = chunks ++ pendingFetched pending
            result <- FA.applyUpdate accessor (pendingManifest pending) fetched
            case result of
              -- update complete!
              FA.UpdateApplied -> do
                  recordEvent FileTrackerProcess (EventFileUpdateApplied (fileSummaryFromManifest (filepath st) (pendingManifest pending)))
                  return st { pendingUpdate = Nothing }
              -- update not completely finished yet
              FA.UpdateMissing missing -> do
                  liftIO $ putStrLn $
                      "FileTracker: update attempt still missing "
                      ++ show (length missing)
                      ++ " chunks"
                  continueUpdate
                    (st { pendingUpdate = Nothing })
                    accessor
                    (pendingManifest pending)
                    (pendingPeer pending)
                    missing
                    fetched
                    (attemptsLeft pending - 1)
      _ -> return st

-- | A request for some remote chunks failed with a timeout.
timeoutHandler :: FileTrackerSt -> ChunkRequestId -> ProcessM FileTrackerSt
timeoutHandler st reqId =
    case pendingUpdate st of
      Just pending
        | pendingRequestId pending == reqId -> do
            liftIO $ putStrLn $
                "FileTracker: timed out waiting for chunks for request " ++ show reqId
            recordEvent FileTrackerProcess (EventChunkRequestTimedOut (filepath st) reqId)
            accessor <- getAccessor (serviceSupervisor st)
            continueUpdate
              (st { pendingUpdate = Nothing })
              accessor
              (pendingManifest pending)
              (pendingPeer pending)
              (pendingMissing pending)
              (pendingFetched pending)
              (attemptsLeft pending - 1)
      _ -> return st

-- | Continue the update protocol. If we have enough pieces to reconstruct the file,
-- go ahead and do so. Otherwise, send out another request for chunks.
continueUpdate :: FileTrackerSt
               -> FA.FileAccessor
               -> FileManifest
               -> Pid
               -> [ChunkRef]
               -> [Chunk]
               -> Int
               -> ProcessM FileTrackerSt
continueUpdate st accessor manifest peer missing fetched attempts
  | null missing = do
      result <- FA.applyUpdate accessor manifest fetched
      case result of
        FA.UpdateApplied ->
            do
              recordEvent FileTrackerProcess (EventFileUpdateApplied (fileSummaryFromManifest (filepath st) manifest))
              return st { pendingUpdate = Nothing }
        FA.UpdateMissing stillMissing ->
            requestMissing st manifest peer stillMissing fetched attempts
  | otherwise =
      requestMissing st manifest peer missing fetched attempts

-- | Send a request for some missing chunks. This tags the request with a token
-- so that we know we receive the chunks we requested.
--
-- This should really perhaps have a collection of all the remote nodes that has this
-- updated version and ask for some pieces from each. Now it will request the whole
-- thing from a single peer.
requestMissing :: FileTrackerSt
               -> FileManifest
               -> Pid
               -> [ChunkRef]
               -> [Chunk]
               -> Int
               -> ProcessM FileTrackerSt
requestMissing st _ _ missing _ attempts
  | attempts <= 0 = do
      liftIO $ putStrLn $
          "FileTracker: failed to update file, still missing "
          ++ show (length missing)
          ++ " chunks"
      recordEvent FileTrackerProcess (EventFileUpdateFailed (filepath st) (length missing))
      return st { pendingUpdate = Nothing }
requestMissing st manifest peer missing fetched attempts = do
    let (reqId, st') = nextRequestId st
        pending = PendingUpdate
          { pendingRequestId = reqId
          , pendingManifest  = manifest
          , pendingPeer      = peer
          , pendingMissing   = missing
          , pendingFetched   = fetched
          , attemptsLeft     = attempts
          }
    me <- self
    recordEvent FileTrackerProcess (EventChunkRequestSent (filepath st) reqId (length missing) peer)
    peerRequestedChunks (fileTrackerFromPid peer) (RequestChunks reqId missing me)
    startChunkTimer reqId
    return st' { pendingUpdate = Just pending }

-- | Spawn a process that tells us when a request has timed out
startChunkTimer :: ChunkRequestId -> ProcessM ()
startChunkTimer reqId = do
    n <- node
    trackerPid <- self
    _ <- spawn n $ do
        liftIO $ threadDelay chunkRequestTimeout
        chunkRequestTimedOut (fileTrackerFromPid trackerPid) reqId
    return ()

-- | Get the server handle for the file accessor process.
getAccessor :: Pid -> ProcessM FA.FileAccessor
getAccessor serviceSup = do
    mFileAccessor <- getChild serviceSup "fileaccessor"
    case mFileAccessor of
      Just fileAccessorPid -> return (FA.fileAccessorFromPid fileAccessorPid)
      Nothing -> error "FileTracker: fileaccessor child is missing"

-- | Get the next ID to use when requesting chunks
nextRequestId :: FileTrackerSt -> (ChunkRequestId, FileTrackerSt)
nextRequestId st =
    let n = nextChunkRequestId st
    in (ChunkRequestId n, st { nextChunkRequestId = n + 1 })
