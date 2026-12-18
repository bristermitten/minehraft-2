module Status (serveStatus) where

import Connection
import Control.Monad.Error.Class
import Packet

-- | Answer server list queries until the ping request, then send a 'PongResponse' and nothing more
serveStatus :: (MonadIO m, MonadError Text m) => StatusResponse -> Connection Status -> m ()
serveStatus response conn =
    recv conn >>= \case
        InStatusRequest StatusRequest -> do
            send conn response
            serveStatus response conn
        (InPingRequest ping) -> onPing conn ping

onPing :: (MonadIO m, MonadError Text m) => Connection Status -> PingRequest -> m ()
onPing conn (PingRequest payload) = send conn (PongResponse payload)
