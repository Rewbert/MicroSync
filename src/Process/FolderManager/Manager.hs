module Process.FolderManager.Manager where

import Control.Monad.IO.Class
import Data.List ((\\), sort)
import Foreign.C.String
import qualified Data.ByteString as BS
import System.Directory (createDirectoryIfMissing, removeFile, doesFileExist)
import System.IO.TimeMilli (getTimeMilli)

import Data.EventLog
import Data.FileManifest
import Data.Path
import Data.Time
import Process.Protocol
import Process.EventLogger.Logger
import Process.FolderManager.FolderScanner
import Process.FileTracker.API
import Process.FileTracker.Tracker
import Node
import Supervisor

defaultScanPeriod :: Int
defaultScanPeriod = 2000000

data ManagerState = ManagerState
  { folderRoot   :: FilePath
  , trackerSup   :: Pid
  , trackedFiles :: [FilePath]
  }

manager :: FilePath -> ProcessM ()
manager folder = managerWithScanPeriod folder defaultScanPeriod

managerWithScanPeriod :: FilePath -> Int -> ProcessM ()
managerWithScanPeriod folder scanPeriod = do
    s <- self
    register s "foldermanager"

    sup <- supervise $ SupervisorSpec
      { strategy  = OneForOne
      , intensity = 10
      , period    = 60000
      , children  = [scannerSpec s]
      }

    managerLoop ManagerState
      { folderRoot   = folder
      , trackerSup   = sup
      , trackedFiles = []
      }
  where
    scannerSpec :: Pid -> ChildSpec
    scannerSpec managerPid = ChildSpec
      { childName    = "folderscanner"
      , childStart   = folderScanner managerPid folder scanPeriod
      , childNode    = Nothing
      , childRestart = Permanent
      }

-- | The folder manager loop
managerLoop :: ManagerState -> ProcessM ()
managerLoop st =
    receiveWait
      [ match $ \(LocalManifestChanged fp manifest peer) -> do
          st' <- handleLocalManifestChanged st fp manifest peer
          managerLoop st'
      , match $ \(RemoteFileAvailable version) -> do
          st' <- handleRemoteFileAvailable st version
          managerLoop st'
      , match $ \(RemoteFileDeleted rel) -> do
          st' <- handleRemoteFileDeleted st rel
          managerLoop st'
      , match $ \AnnounceCurrentFiles -> do
          announceCurrentFiles st
          managerLoop st
      , match $ \(FolderSnapshot files) -> do
          st' <- handleFolderSnapshot st files
          managerLoop st'
      ]

-- | If the local manifest changed, we inspect what changed and inform the microsync
-- process of this fact
handleLocalManifestChanged :: ManagerState -> FilePath -> FileManifest -> Pid -> ProcessM ManagerState
handleLocalManifestChanged st fp manifest trackerPid = do
    liftIO $ putStrLn $ "FolderManager: received updated manifest for " ++ fp ++ " from " ++ show trackerPid
    case stripRoot (folderRoot st) fp of
      Nothing -> liftIO $ putStrLn $ "FolderManager: could not relativize path " ++ fp
      Just rel -> do
          mVersion <- localVersionFromManifest st rel manifest trackerPid
          case mVersion of
            Nothing -> return ()
            Just version -> notifyLocalFileAvailable version
    return st

-- | Handles the reciept of a folder snapshot. If the snapshot includes files we are not
-- yet tracking, we'll spawn a tracker for the new files. Similarly, if the snapshot
-- no longer contains files we are already tracking, we terminate that tracker process.
handleFolderSnapshot :: ManagerState -> [FilePath] -> ProcessM ManagerState
handleFolderSnapshot st files = do
    let current = sort files
        previous = trackedFiles st
        added = current \\ previous
        removed = previous \\ current
    mapM_ (startTrackerAndAnnounce st) added
    mapM_ (stopTracker st) removed
    return st { trackedFiles = current }

-- | Start a file tracker and announce to the microsync process that we are
-- tracking the file, and what its file version is
startTrackerAndAnnounce :: ManagerState -> FilePath -> ProcessM ()
startTrackerAndAnnounce st rel = do
    trackerPid <- startTracker st rel
    mVersion <- readLocalVersion st rel trackerPid
    case mVersion of
      Nothing -> return ()
      Just version -> notifyLocalFileAvailable version

-- | Start tracking a local file, and register the tracker with the supervisor.
startTracker :: ManagerState -> FilePath -> ProcessM Pid
startTracker st rel = do
    me <- self
    trackerPid <- startAnotherChild (trackerSup st) (trackerSpec me (folderRoot st) rel)
    recordEvent FolderManagerProcess (EventTrackerStarted rel)
    liftIO $ putStrLn $ "FolderManager: started tracker for " ++ rel
    return trackerPid

-- | Stop a file tracker. This will terminate its helper processes as well.
stopTrackerOnly :: ManagerState -> FilePath -> ProcessM ()
stopTrackerOnly st rel = do
    terminateChild (trackerSup st) (trackerChildName rel)
    recordEvent FolderManagerProcess (EventTrackerStopped rel)
    liftIO $ putStrLn $ "FolderManager: stopped tracker for " ++ rel

-- | Stop a file tracker and announce that this node deleted the file locally.
stopTracker :: ManagerState -> FilePath -> ProcessM ()
stopTracker st rel = do
    stopTrackerOnly st rel
    notifyLocalFileDeleted rel

-- | Announce the entirety of the local files we are tracking
announceCurrentFiles :: ManagerState -> ProcessM ()
announceCurrentFiles st = mapM_ (announceCurrentFile st) (trackedFiles st)

-- | Announce that we have a local file available, and what it looks like
announceCurrentFile :: ManagerState -> FilePath -> ProcessM ()
announceCurrentFile st rel = do
    mTracker <- getChild (trackerSup st) (trackerChildName rel)
    case mTracker of
      Nothing -> return ()
      Just trackerPid -> do
          mVersion <- readLocalVersion st rel trackerPid
          case mVersion of
            Nothing -> return ()
            Just version -> notifyLocalFileAvailable version

-- | A remote file has announced that it has a file available, and we should decide
-- what to do. Should we mirror the remote version, or make the remote version mirror
-- our version of it?
handleRemoteFileAvailable :: ManagerState -> FileVersion -> ProcessM ManagerState
handleRemoteFileAvailable st version@(FileVersion rel _ _ _) = do
    mTracker <- getChild (trackerSup st) (trackerChildName rel)
    case mTracker of
      -- there is no local tracker for this file yet, so it most likely does not exist yet
      Nothing -> handleRemoteUntracked st version
      Just trackerPid -> do
          decideRemoteVersion st version trackerPid
          return st

handleRemoteUntracked :: ManagerState -> FileVersion -> ProcessM ManagerState
handleRemoteUntracked st version@(FileVersion rel _ _ _) = do
    -- ensure that there is a local empty version of the file
    mExisting <- liftIO $ getMTime (joinPath (folderRoot st) rel)
    case mExisting of
      Nothing -> ensureEmptyLocalFile st rel
      Just _  -> return ()

    -- start tracking it
    trackerPid <- startTracker st rel
    let st' = trackFile st rel

    -- either track the remote one (if we don't have one), or figure out which one to track
    case mExisting of
      Nothing -> applyRemoteVersion version trackerPid
      Just _  -> decideRemoteVersion st' version trackerPid

    return st'

-- | Decide whether we should apply the remote version of the file to our local version, or
-- whether our local version should trump the remote one.
decideRemoteVersion :: ManagerState -> FileVersion -> Pid -> ProcessM ()
decideRemoteVersion st remoteVersion@(FileVersion rel remoteManifest remoteMTime remoteTrackerPid) localTrackerPid = do
    mLocalVersion <- readLocalVersion st rel localTrackerPid
    case mLocalVersion of
      -- if we don't even have a local version of the file, we must clearly let the remote
      -- ersion win
      Nothing -> do
          ensureEmptyLocalFile st rel
          applyRemoteVersion remoteVersion localTrackerPid
      Just localVersion@(FileVersion _ localManifest localMTime _) ->
          if localManifest == remoteManifest
            then return ()
            else if remoteMTime > localMTime
              then applyRemoteVersion remoteVersion localTrackerPid
              else if localMTime > remoteMTime
                then announceLocalWinner rel localVersion
                -- this is a super rare case where both nodes have the same modified time
                -- but different contents. In that case, we order the process identifiers
                -- and decide that way.
                else if remoteTrackerPid > localTrackerPid
                  then applyRemoteVersion remoteVersion localTrackerPid
                  else announceLocalWinner rel localVersion

-- | Tell the local file tracker that it should apply the remote version of the file to
-- the file we have on disk, eventually updating it.
applyRemoteVersion :: FileVersion -> Pid -> ProcessM ()
applyRemoteVersion version@(FileVersion rel manifest _ remoteTrackerPid) localTrackerPid = do
    recordEvent FolderManagerProcess (EventRemoteUpdateApplied version)
    liftIO $ putStrLn $ "FolderManager: applying remote manifest for " ++ rel
    peerUpdatedManifest (fileTrackerFromPid localTrackerPid) (UpdatedManifest manifest remoteTrackerPid)

-- | Our local copy 'won', and will be restored on the other nodes. We emit this
-- to the event logger before we announce this to the microsync process.
announceLocalWinner :: FilePath -> FileVersion -> ProcessM ()
announceLocalWinner rel version = do
    recordEvent FolderManagerProcess (EventRemoteUpdateIgnored rel)
    liftIO $ putStrLn $ "FolderManager: keeping local version of " ++ rel
    notifyLocalFileAvailable version

-- | Apply a delete that came from a remote peer. Before deleting the local copy,
-- archive it under .microsync/deleted-files for a bit of safety.
handleRemoteFileDeleted :: ManagerState -> FilePath -> ProcessM ManagerState
handleRemoteFileDeleted st rel = do
    let fullPath = joinPath (folderRoot st) rel
    mExisting <- liftIO $ getMTime fullPath
    mTracker <- getChild (trackerSup st) (trackerChildName rel)
    case mExisting of
      Nothing -> do
          case mTracker of
            Nothing -> return ()
            Just _  -> stopTrackerOnly st rel
          recordEvent FolderManagerProcess (EventRemoteDeleteIgnored rel)
          liftIO $ putStrLn $ "FolderManager: remote deletion already applied for " ++ rel
          return (untrackFile st rel)
      Just _ -> do
          archivePath <- archiveDeletedFile st rel
          recordEvent FolderManagerProcess (EventDeletedFileArchived rel archivePath)
          case mTracker of
            Nothing -> return ()
            Just _  -> stopTrackerOnly st rel
          
          liftIO $ removeFile fullPath
          recordEvent FolderManagerProcess (EventRemoteDeleteApplied rel)
          liftIO $ putStrLn $ "FolderManager: applied remote deletion for " ++ rel
          notifyLocalFileDeleted rel
          return (untrackFile st rel)

-- | Read and produce a local version of a file, to be inspected at a later point
-- includes the manifest, filepath, modified time, etc.
readLocalVersion :: ManagerState -> FilePath -> Pid -> ProcessM (Maybe FileVersion)
readLocalVersion st rel trackerPid = do
    mMTime <- liftIO $ getMTime (joinPath (folderRoot st) rel)
    case mMTime of
      Nothing -> return Nothing
      Just mtime -> do
          manifest <- getManifest (fileTrackerFromPid trackerPid)
          return (Just (FileVersion rel (relativeManifest rel manifest) mtime trackerPid))

-- | Produce a file version, without reading the contents of the file. There is a
-- file manifest supplied instead. Will still read the last modified time from
-- the file on disk.
localVersionFromManifest :: ManagerState -> FilePath -> FileManifest -> Pid -> ProcessM (Maybe FileVersion)
localVersionFromManifest st rel manifest trackerPid = do
    mMTime <- liftIO $ getMTime (joinPath (folderRoot st) rel)
    case mMTime of
      Nothing -> return Nothing
      Just mtime -> return (Just (FileVersion rel (relativeManifest rel manifest) mtime trackerPid))

relativeManifest :: FilePath -> FileManifest -> FileManifest
relativeManifest rel manifest = manifest { manifestPath = Just rel }

trackFile :: ManagerState -> FilePath -> ManagerState
trackFile st rel = st { trackedFiles = sort (rel : filter (/= rel) (trackedFiles st)) }

untrackFile :: ManagerState -> FilePath -> ManagerState
untrackFile st rel = st { trackedFiles = filter (/= rel) (trackedFiles st) }

-- | Archive a file before it is deleted. This function only archives it, and it must
-- be deleted at a later stage by whoever invokes this function.
archiveDeletedFile :: ManagerState -> FilePath -> ProcessM FilePath
archiveDeletedFile st rel = do
    timestamp <- liftIO getTimeMilli
    let archiveRoot = joinPath (deletedFilesDirectory (folderRoot st)) (show timestamp)
        archivePath = joinPath archiveRoot rel
    ensureParentPath archivePath
    bytes <- liftIO $ strictReadFile (joinPath (folderRoot st) rel)
    liftIO $ BS.writeFile archivePath bytes
    return archivePath

-- | Ensure that we create an empty local file. We do this by first making sure
-- that a potential parent directory exists, and then writing an empty file inside.
ensureEmptyLocalFile :: ManagerState -> FilePath -> ProcessM ()
ensureEmptyLocalFile st rel = do
    ensureParentDirectory (folderRoot st) rel
    liftIO $ writeFile (joinPath (folderRoot st) rel) ""

-- | Ensure that a parent directory exists
ensureParentDirectory :: FilePath -> FilePath -> ProcessM ()
ensureParentDirectory root rel =
    ensureParentPath (joinPath root rel)

ensureParentPath :: FilePath -> ProcessM ()
ensureParentPath path =
    case parentDirectory path of
      "" -> return ()
      parent -> liftIO $ createDirectoryIfMissing True parent

-- Silly function to find the parent directory of a filepath.
-- Reverse the path to swiftly find the last /, rather than looking from the
-- beginning, lol.
parentDirectory :: FilePath -> FilePath
parentDirectory path =
    case dropWhile (/= '/') (reverse path) of
      [] -> ""
      (_:rest) -> reverse rest

trackerSpec :: Pid -> FilePath -> FilePath -> ChildSpec
trackerSpec managerPid root rel = ChildSpec
  { childName    = trackerChildName rel
  , childStart   = fileTracker managerPid (joinPath root rel)
  , childNode    = Nothing
  , childRestart = Permanent
  }

trackerChildName :: FilePath -> String
trackerChildName rel = "file:" ++ rel

notifyLocalFileAvailable :: FileVersion -> ProcessM ()
notifyLocalFileAvailable version = do
    mMicroSync <- whois "microsync"
    case mMicroSync of
      Nothing -> return ()
      Just microSyncPid ->
          send microSyncPid (LocalFileAvailable version)

notifyLocalFileDeleted :: FilePath -> ProcessM ()
notifyLocalFileDeleted rel = do
    mMicroSync <- whois "microsync"
    case mMicroSync of
      Nothing -> return ()
      Just microSyncPid ->
          send microSyncPid (LocalFileDeleted rel)
