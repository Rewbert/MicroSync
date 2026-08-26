{- |
A peer process is the process that speaks to other microsync processes
running on other machines, via their remote peer processes.

It is responsible for detecting that a remote peer goes down, aside from the
other expected peer communication.
-}
module Process.Peer.Peer
  ( peer
  ) where

import Control.Monad.IO.Class

import Data.EventLog
import Node
import Process.EventLogger.Logger
import Process.Protocol

-- | The state of a peer process contains, primarily, the process identifiers
-- of the remote peer processes
data PeerState = PeerState
  { remotePeers  :: [Pid]
  }

-- | Start the peer process
peer :: ProcessM ()
peer = do
    me <- self
    register me "peer"

    peerLoop PeerState
      { remotePeers  = []
      }

peerLoop :: PeerState -> ProcessM ()
peerLoop st =
    receiveWait
      [ match $ \(AnnounceLocalFile version) -> do
          mapM_ (\p -> send p (PeerFileAvailable version)) (remotePeers st)
          peerLoop st
      , match $ \(AnnounceLocalDelete rel) -> do
          mapM_ (\p -> send p (PeerFileDeleted rel)) (remotePeers st)
          peerLoop st
      , match $ \(PeerFileAvailable version) -> do
          send "microsync" (RemoteFileAvailable version)
          peerLoop st
      , match $ \(PeerFileDeleted rel) -> do
          send "microsync" (RemoteFileDeleted rel)
          peerLoop st
      , match $ \(PeerDiscovered remotePid) -> do
          (st', added) <- addPeer st remotePid
          if added
            then do
              me <- self
              send remotePid (PeerHello me)
            else return ()
          peerLoop st'
      , match $ \(PeerHello remotePid) -> do
          (st', added) <- addPeer st remotePid
          if added
            then do
              me <- self
              send remotePid (PeerHello me)
            else return ()
          peerLoop st'
      , match $ \(ProcessDied pid reason) -> do
          st' <- removePeer st pid reason
          peerLoop st'
      ]

-- | Add a new peer to our collection of remote peers. Install a monitor that
-- traps exits, so that we are aware of its potential demise.
addPeer :: PeerState -> Pid -> ProcessM (PeerState, Bool)
addPeer st pid
  | pid `elem` remotePeers st = return (st, False)
  | otherwise = do
      monitor TrapExit pid
      recordEvent PeerProcess (EventPeerConnected pid)
      liftIO $ putStrLn $ "Peer: connected to " ++ show pid
      send "microsync" (PeerUp pid)
      return (st { remotePeers = pid : remotePeers st }, True)

-- | A peer has disconnected, and we remove it from the state. We also inform the
-- parent microsync process that our peer is down.
removePeer :: PeerState -> Pid -> ExitReason -> ProcessM PeerState
removePeer st pid reason
  | pid `elem` remotePeers st = do
      liftIO $ putStrLn $ "Peer: disconnected from " ++ show pid
      send "microsync" (PeerDown pid reason)
      return st { remotePeers = filter (/= pid) (remotePeers st) }
  | otherwise = return st
