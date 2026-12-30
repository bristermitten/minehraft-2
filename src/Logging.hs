module Logging where

import Colog
import Control.Concurrent.Async
import Control.Concurrent.STM.TBMQueue
import Control.Exception (finally)

stmQueueAction :: TBMQueue Message -> LogAction STM Message
stmQueueAction q = LogAction (void . tryWriteTBMQueue q)

drainLogQueue :: TBMQueue Message -> LogAction IO Message -> IO ()
drainLogQueue q backend = loop
  where
    loop =
        atomically (readTBMQueue q) >>= \case
            Nothing -> pass
            Just msg -> do
                backend <& msg
                loop

type Logger = LogAction STM Message

withLogger :: Severity -> (Logger -> IO a) -> IO a
withLogger minSeverity run = do
    queue <- newTBMQueueIO 1024
    let backend :: LogAction IO Message
        backend = formatWith fmtMessage logTextStdout

        frontend :: Logger
        frontend =
            filterBySeverity minSeverity (.msgSeverity) $
                LogAction (void . tryWriteTBMQueue queue)

    withAsync (drain queue backend) $ \drainer ->
        run frontend `finally` do
            atomically (closeTBMQueue queue)
            wait drainer
  where
    drain :: TBMQueue Message -> LogAction IO Message -> IO ()
    drain queue backend =
        atomically (readTBMQueue queue) >>= \case
            Nothing -> pass
            Just msg -> do
                backend <& msg
                drain queue backend

withPrefix :: Text -> Logger -> Logger
withPrefix prefix =
    cmap (\m -> m{msgText = "[" <> prefix <> "] " <> m.msgText})

logSTM :: (HasCallStack) => Logger -> Severity -> Text -> STM ()
logSTM logger sev txt = withFrozenCallStack (logger <& Msg sev callStack txt)

logIO :: (HasCallStack, MonadIO m) => Logger -> Severity -> Text -> m ()
logIO logger sev txt = withFrozenCallStack (atomically (logSTM logger sev txt))
