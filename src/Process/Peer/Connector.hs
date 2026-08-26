module Process.Peer.Connector
  ( defaultPeerDiscoveryPeriod
  , peerConnector
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad.IO.Class
import Data.List (nub)
import Data.Maybe (catMaybes)

import Data.EventLog
import Node
import Process.EventLogger.Logger
import Process.Protocol

defaultPeerDiscoveryPeriod :: Int
defaultPeerDiscoveryPeriod = 2000000

-- | Bridge connected MicroCloudHaskell nodes to MicroSync peer processes.
peerConnector :: Maybe (String, Int) -> Int -> ProcessM ()
peerConnector mPeerAddress period = do
    me <- self
    register me "peerconnector"
    case mPeerAddress of
      Nothing -> return ()
      Just address -> connect address
    connectorLoop []
  where
    -- loop and try to discover new microsync nodes periodically
    connectorLoop knownPeers = do
        discovered <- discoverPeers
        sendDiscoveredPeers discovered

        let newPeers = filter (`notElem` knownPeers) discovered
        mapM_ (recordEvent PeerConnectorProcess . EventPeerDiscovered) newPeers

        liftIO $ threadDelay period
        connectorLoop (nub (knownPeers ++ discovered))

-- | Discover which connected nodes is running a microsync node by looking for their
-- peer process
discoverPeers :: ProcessM [Pid]
discoverPeers = do
    localNode <- node
    allNodes <- nodes
    let remoteNodes = filter (/= localNode) allNodes

    mPeers <- mapM (flip call (whois "peer")) remoteNodes

    return (nub (catMaybes mPeers))

-- | Notify the local peer process that the peer connector has discovered a new
-- remote peer process
sendDiscoveredPeers :: [Pid] -> ProcessM ()
sendDiscoveredPeers peers = do
    mPeer <- whois "peer"
    case mPeer of
      Nothing -> return ()
      Just localPeer ->
          mapM_ (\remotePeer -> send localPeer (PeerDiscovered remotePeer)) peers
