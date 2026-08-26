{- |
This is the overarching MicroSync process. It spawns the other processes
that together implement the complete functionality. It is registered under a
name, "microsync", to that child processes can find it.
-}
module Process.MicroSync
  ( MicroSyncConfig(..)
  , microsync
  ) where

import Control.Monad.IO.Class
import Data.Typeable

import Data.EventLog
import Node
import Process.EventLogger.Logger
import Process.FolderManager.Manager
import Process.Peer.Connector
import Process.Peer.Peer
import Process.Protocol
import Supervisor

-- | A configuration of a MicroSync process. This should eventually be
-- created from a configuration file on the disk, but we will get there
-- eventually.
data MicroSyncConfig = MicroSyncConfig
  { syncFolder     :: FilePath -- ^ The folder to sync
  , syncPeerAddress :: Maybe (String, Int) -- ^ An optional peer node address
  , syncScanPeriod :: Int      -- ^ How frequently to scan for changes
                               -- to the contents of the folder
  , syncPeerDiscoveryPeriod :: Int -- ^ How frequently to discover peer processes
  }

-- | The state of the MicroSync process, is simply the supervisor it has spawned
-- to monitor the child processes.
data MicroSyncState = MicroSyncState
  { syncSupervisor :: Pid
  }

microsync :: MicroSyncConfig -> ProcessM ()
microsync cfg = do
    me <- self
    register me "microsync"
    sup <- supervise $ SupervisorSpec
      { strategy  = OneForOne
      , intensity = 10
      , period    = 60000
      , children  =
          [ ChildSpec
              { childName    = "eventlogger"
              , childStart   = eventLogger (syncFolder cfg)
              , childNode    = Nothing
              , childRestart = Permanent
              }
          , ChildSpec
              { childName    = "foldermanager"
              , childStart   = managerWithScanPeriod (syncFolder cfg) (syncScanPeriod cfg)
              , childNode    = Nothing
              , childRestart = Permanent
              }
          , ChildSpec
              { childName    = "peer"
              , childStart   = peer
              , childNode    = Nothing
              , childRestart = Permanent
              }
          , ChildSpec
              { childName    = "peerconnector"
              , childStart   = peerConnector (syncPeerAddress cfg) (syncPeerDiscoveryPeriod cfg)
              , childNode    = Nothing
              , childRestart = Permanent
              }
          ]
      }

    -- Manually aks the event logger to register the logger event. Depending on scheduling of
    -- processes the event logger may not yet have had enough time to register itself under its
    -- name, hence the manual logging here.
    mLogger <- getChild sup "eventlogger"
    case mLogger of
      Nothing -> return ()
      Just loggerPid ->
          recordEventTo (eventLoggerFromPid loggerPid) MicroSyncProcess (EventSyncStarted (syncFolder cfg))

    microSyncLoop MicroSyncState
      { syncSupervisor = sup
      }

microSyncLoop :: MicroSyncState -> ProcessM ()
microSyncLoop st =
    receiveWait
      [ match $ \(LocalFileAvailable version) -> do
          recordEvent MicroSyncProcess (EventLocalFileAvailable version)
          sendToChild st "peer" (AnnounceLocalFile version)
          microSyncLoop st
      , match $ \(LocalFileDeleted rel) -> do
          recordEvent MicroSyncProcess (EventLocalFileDeleted rel)
          sendToChild st "peer" (AnnounceLocalDelete rel)
          microSyncLoop st
      , match $ \(RemoteFileAvailable version) -> do
          recordEvent MicroSyncProcess (EventRemoteFileAvailable version)
          sendToChild st "foldermanager" (RemoteFileAvailable version)
          microSyncLoop st
      , match $ \(RemoteFileDeleted rel) -> do
          recordEvent MicroSyncProcess (EventRemoteFileDeleted rel)
          sendToChild st "foldermanager" (RemoteFileDeleted rel)
          microSyncLoop st
      , match $ \(PeerUp pid) -> do
          recordEvent MicroSyncProcess (EventPeerConnected pid)
          sendToChild st "foldermanager" AnnounceCurrentFiles
          microSyncLoop st
      , match $ \(PeerDown pid reason) -> do
          recordEvent MicroSyncProcess (EventPeerDisconnected pid reason)
          liftIO $ putStrLn $ "MicroSync: peer down " ++ show pid ++ " because " ++ show reason
          microSyncLoop st
      ]

sendToChild :: Typeable a => MicroSyncState -> String -> a -> ProcessM ()
sendToChild st childName msg = do
    mPid <- getChild (syncSupervisor st) childName
    case mPid of
      Nothing ->
          liftIO $ putStrLn $ "MicroSync: missing child " ++ childName
      Just pid ->
          send pid msg
