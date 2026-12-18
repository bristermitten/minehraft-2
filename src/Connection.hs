{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}

module Connection (
    Connection,
    newConnection,
    recv,
    send,
    Next (..),
    handshake,
) where

import Data.Binary
import Data.Binary.Get
import Data.Binary.Put
import Data.ByteString qualified as BS
import Packet
import Packet.Types
import Witch (tryInto)
import Prelude hiding (put)

type role Connection nominal
data Connection (s :: ConnState) = Connection
    { pull :: IO ByteString
    -- ^ Read the next chunk, which might be empty, indicating a closed connection
    , push :: ByteString -> IO ()
    -- ^ Write some bytes to the connection
    , leftover :: IORef ByteString
    -- ^ Any bytes read past the last packet
    }

newConnection :: IO ByteString -> (ByteString -> IO ()) -> IO (Connection Handshaking)
newConnection pullChunk pushChunk' = Connection pullChunk pushChunk' <$> newIORef mempty

recv :: (Receive s) => Connection s -> IO (Either Text (Incoming s))
recv conn = do
    buffered <- readIORef (leftover conn)
    feed (runGetIncremental (getFrame getIncoming) `pushChunk` buffered)
  where
    feed = \case
        Done rest _ packet -> writeIORef (leftover conn) rest $> Right packet
        Fail _ _ err -> pure (Left (toText err))
        Partial k -> do
            chunk <- pull conn
            feed (k (guard (not (BS.null chunk)) $> chunk))

send :: (Send p) => Connection (SendState p) -> p -> IO (Either Text ())
send conn packet = case tryInto @Int32 (BS.length body) of
    Right len
        | len <= 0x1fffff -> -- max packet size = 2^21 - 1
            Right <$> push conn (toStrict (runPut (put (VarInt len))) <> body)
    _ -> pure (Left "packet too large")
  where
    body = toStrict (runPut (putPacket packet))

data Next
    = SwitchToStatus Handshake (Connection Status)
    | SwitchToLogin Handshake (Connection Login)

handshake :: Connection Handshaking -> IO (Either Text Next)
handshake conn@Connection{pull, push, leftover} =
    fmap advance <$> recv conn
  where
    advance (InHandshake hello) = case nextState hello of
        WantsStatus -> SwitchToStatus hello (Connection pull push leftover)
        WantsLogin -> SwitchToLogin hello (Connection pull push leftover)
        WantsTransfer -> SwitchToLogin hello (Connection pull push leftover)
