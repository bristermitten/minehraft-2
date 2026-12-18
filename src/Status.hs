module Status (serveStatus) where

import Connection
import Packet

-- | Answer server list queries until the ping request, then send a 'PongResponse' and nothing more
serveStatus :: StatusResponse -> Connection Status -> IO (Either Text ())
serveStatus response conn = runExceptT $
    ExceptT (recv conn) >>= \case
        InStatusRequest StatusRequest -> do
            ExceptT $ send conn response
            ExceptT $ serveStatus response conn
        (InPingRequest ping) -> ExceptT $ onPing conn ping

onPing :: Connection Status -> PingRequest -> IO (Either Text ())
onPing conn (PingRequest payload) = send conn (PongResponse payload)
