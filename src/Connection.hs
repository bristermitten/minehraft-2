{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}

module Connection (
    Connection,
    newConnection,
    recv,
    send,
    Next (..),
    handshake,
    toConfiguration,
    toPlay,
    encodePacket,
) where

import Control.Monad.Except
import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString qualified as BS
import Packet
import Packet.Types
import Witch (tryInto)
import Prelude hiding (put)

type role Connection nominal
data Connection s = Connection
    { pull :: IO ByteString
    -- ^ Read the next chunk, which might be empty, indicating a closed connection
    , push :: ByteString -> IO ()
    -- ^ Write some bytes to the connection
    , leftover :: IORef ByteString
    -- ^ Any bytes read past the last packet
    }

newConnection :: IO ByteString -> (ByteString -> IO ()) -> IO (Connection Handshaking)
newConnection pullChunk pushChunk' = Connection pullChunk pushChunk' <$> newIORef mempty

recv :: forall s m. (Receive s, MonadIO m, MonadError Text m) => Connection s -> m (Incoming s)
recv conn = do
    buffered <- readIORef conn.leftover
    feed (decoder `pushChunk` buffered)
  where
    decoder :: Decoder (Incoming s)
    decoder = runGetIncremental (getFrame getIncoming)

    feed :: Decoder (Incoming s) -> m (Incoming s)
    feed = \case
        Done rest _ packet -> writeIORef conn.leftover rest $> packet
        Fail _ _ err -> throwError (toText err)
        Partial continue -> do
            chunk <- liftIO conn.pull
            feed (continue (endOfInput chunk))

    endOfInput chunk =
        if BS.null chunk
            then Nothing -- client closed connection
            else Just chunk

encodePacket :: (Send p) => p -> Either Text ByteString
encodePacket packet = case tryInto @Int32 (BS.length body) of
    Right len
        | len <= 0x1fffff -> -- max packet size = 2^21 - 1
            Right (toStrict (runPut (put (VarInt len))) <> body)
    _ -> Left "packet too large"
  where
    body = toStrict (runPut (putPacket packet))

send :: (Send p, MonadIO m, MonadError Text m) => Connection (SendState p) -> p -> m ()
send conn packet = do
    encoded <- liftEither (encodePacket packet)
    liftIO (conn.push encoded)

data Next
    = SwitchToStatus Handshake (Connection Status)
    | SwitchToLogin Handshake (Connection Login)

handshake :: (MonadIO m, MonadError Text m) => Connection Handshaking -> m Next
handshake conn@Connection{pull, push, leftover} =
    advance <$> recv conn
  where
    advance (InHandshake hello) = case hello.nextState of
        WantsStatus -> SwitchToStatus hello (Connection pull push leftover)
        WantsLogin -> SwitchToLogin hello (Connection pull push leftover)
        WantsTransfer -> SwitchToLogin hello (Connection pull push leftover)

toConfiguration :: Connection Login -> Connection Configuration
toConfiguration Connection{pull, push, leftover} = Connection pull push leftover

toPlay :: Connection Configuration -> Connection Play
toPlay Connection{pull, push, leftover} = Connection pull push leftover
