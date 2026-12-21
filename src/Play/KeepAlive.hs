module Play.KeepAlive (
    ticker,
    ackKeepAlive,
) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (swapTVar)
import Control.Monad.Error.Class
import Packet (KeepAlive (..))
import Play.Env

-- | Send a keep-alive every 10 seconds, giving up if the last one went unanswered
ticker ::
    (MonadIO m, MonadError Text m, MonadReader PlayEnv m) =>
    -- | the ID to use
    Int64 ->
    m Void
ticker keepAliveId = do
    pending <- asks (.pendingKeepAlive)
    previousId <- atomically (swapTVar pending (Just keepAliveId)) -- mark that we're sending the new one, and retrieve the old one
    -- if the old one is present then we've reached a new ticker iteration without the client replying, so they presumably timed out
    when (isJust previousId) $ throwError "keep-alive timed out"
    sendPacket (KeepAlive keepAliveId)
    liftIO (threadDelay 10_000_000)
    ticker (keepAliveId + 1)

{- | Handle the client's reply to a keep alive.
Returns 'True' if the reply was well formed, or 'False' if there was a mismatch
-}
ackKeepAlive ::
    -- | The most recently sent keepalive id
    TVar (Maybe Int64) ->
    -- | the reply the client sent
    Int64 ->
    STM Bool
ackKeepAlive pending reply = do
    expected <- readTVar pending
    if expected == Just reply
        then do
            writeTVar pending Nothing
            pure True
        else pure False
