{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Internal helpers shared by "Database.MSSQLServer.Connection" and
-- "Database.MSSQLServer.Query". Not part of the public API.
module Database.MSSQLServer.Internal.Socket ( ProtocolError(..)
                                            , Stream(..)
                                            , plainStream
                                            , tlsStream
                                            , readMessage
                                            , readMessageS
                                            , Connection(..)
                                            , newConnection
                                            , Request(..)
                                            , exchange
                                            , ResponseTimeout(..)
                                            ) where

import Control.Concurrent.MVar
import Control.Concurrent (forkIO)
import Control.Exception (Exception, SomeException, throwIO, catch, onException, mask, try, finally, toException)
import Control.Monad (when, unless, void)
import Data.Bits ((.&.))
import Data.IORef
import Data.Typeable (Typeable)
import Data.Word (Word32, Word64)
import System.Timeout (timeout)
import Data.Binary.Get (runGetOrFail)

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Binary.Get as Get
import qualified Data.Binary.Put as Put

import Network.Socket (Socket)
import qualified Network.Socket as Socket
import Network.Socket.ByteString (recv)
import qualified Network.Socket.ByteString.Lazy as SL

import qualified Network.TLS as TLS

import Database.Tds.Message


data ProtocolError = ProtocolError String
                   deriving (Show,Typeable)
instance Exception ProtocolError


-- | A byte stream to the server: a plain socket or TLS over the socket.
data Stream = Stream { streamSend  :: LB.ByteString -> IO ()
                     , streamRecv  :: IO B.ByteString -- ^ empty on end of stream
                     , streamClose :: IO ()
                     }

plainStream :: Socket -> Stream
plainStream sock = Stream { streamSend  = SL.sendAll sock
                          , streamRecv  = recv sock 32768
                          , streamClose = Socket.close sock
                          }

tlsStream :: Socket -> TLS.Context -> Stream
tlsStream sock ctx = Stream { streamSend  = mapM_ (TLS.sendData ctx . LB.fromStrict . LB.toStrict) . splitPackets
                            , streamRecv  = TLS.recvData ctx
                            , streamClose = (TLS.bye ctx `catch` ignore) >> Socket.close sock
                            }
  where
    ignore :: SomeException -> IO ()
    ignore _ = return ()


-- | Split a message into TDS packets. SQL Server expects each packet in its
-- own TLS record.
splitPackets :: LB.ByteString -> [LB.ByteString]
splitPackets bs
  | LB.length bs < 4 = [bs | not (LB.null bs)]
  | otherwise =
      let len = fromIntegral (LB.index bs 2) * 256 + fromIntegral (LB.index bs 3)
          (p, rest) = LB.splitAt (max 8 len) bs
      in p : splitPackets rest


-- | Feed the decoder with data from the socket until it finishes.
--
-- Throws 'ProtocolError' when the server closes the connection or sends
-- something that cannot be decoded.
readMessage :: Socket -> Get.Decoder a -> IO a
readMessage sock = readMessageS (plainStream sock)

readMessageS :: Stream -> Get.Decoder a -> IO a
readMessageS st = go
  where
    go dec = case dec of
      Get.Done _ _ x -> return x
      Get.Fail _ _ err -> throwIO $ ProtocolError $ "readMessage: failed to decode a server message: " <> err
      Get.Partial _ -> do
        bs <- streamRecv st
        if B.null bs
          then throwIO $ ProtocolError "readMessage: connection closed by the server"
          else go $ Get.pushChunk dec bs


-- | A connection to the server.
--
-- One request / response exchange runs at a time ('connLock'), so a
-- 'Connection' can be shared between threads (requests are serialized).
--
-- An exchange runs in a worker thread that is never interrupted, so the
-- position in the stream is always known. When the caller gives up (command
-- timeout, or an asynchronous exception such as 'System.Timeout.timeout' or
-- 'Control.Concurrent.killThread'), an ATTENTION is sent; the worker discards
-- the rest of the response up to the acknowledgment and releases the
-- connection, which stays usable. The connection is marked broken only when
-- that fails (an I/O or protocol error, or no acknowledgment in time).
data Connection = Connection { connStream      :: !Stream
                             , connPacketSize  :: !Word32
                             , connTdsVersion  :: !Word32       -- ^ from LOGINACK
                             , connLock        :: !(MVar ())
                             , connBroken      :: !(IORef Bool)
                             , connTxDesc      :: !(IORef Word64) -- ^ current transaction descriptor (TDS 7.2+)
                             , connCmdTimeout  :: !(Maybe Int)    -- ^ microseconds
                             , connLeftover    :: !(IORef B.ByteString) -- ^ received bytes after the last message
                             }

newConnection :: Stream -> Word32 -> Word32 -> Maybe Int -> TokenStreams -> IO Connection
newConnection st ps ver tmo loginResponse = do
  lock <- newMVar ()
  broken <- newIORef False
  txDesc <- newIORef 0
  leftover <- newIORef B.empty
  let conn = Connection st ps ver lock broken txDesc tmo leftover
  trackTransaction conn loginResponse
  return conn


data Request = ReqSqlBatch !SqlBatch
             | ReqRpc !RpcRequest

-- | The server did not answer within the command timeout. The request is
-- cancelled (ATTENTION) and the connection stays usable.
data ResponseTimeout = ResponseTimeout
                     deriving (Show,Typeable)
instance Exception ResponseTimeout


-- | Seconds to wait for the acknowledgment of an ATTENTION before the
-- connection is closed and marked broken.
attentionTimeout :: Int
attentionTimeout = 10

data ExchangeState = Pending   -- ^ the request is not sent yet
                   | Aborted   -- ^ cancelled before the request was sent
                   | Running   -- ^ the request was sent; reading the response
                   | Finished  -- ^ the response was handed to the caller
                   | Cancelled -- ^ an ATTENTION was sent


-- | Send a request and read the whole response.
exchange :: Connection -> Request -> IO TokenStreams
exchange conn req = mask $ \restore -> do
  restore $ takeMVar (connLock conn)
  broken <- readIORef (connBroken conn)
  when broken $ do
    putMVar (connLock conn) ()
    throwIO $ ProtocolError "the connection is broken (a previous request could not be completed)"
  state <- newMVar Pending
  result <- newEmptyMVar
  finished <- newEmptyMVar
  -- the worker owns the lock from here on
  _ <- forkIO $ worker state result `finally` (putMVar (connLock conn) () >> putMVar finished ())
  let wait = case connCmdTimeout conn of
        Nothing -> takeMVar result
        Just us -> timeout us (takeMVar result) >>= maybe (throwIO ResponseTimeout) return
  r <- restore wait `onException` forkIO (cancel state finished)
  either throwIO return r
  where
    st = connStream conn
    ver = connTdsVersion conn

    worker state result = do
      r <- try $ do
        -- the state is held while sending, so that an ATTENTION follows the
        -- whole request
        sent <- modifyMVar state $ \s -> case s of
         Aborted -> return (s, False)
         _ -> do
          desc <- readIORef (connTxDesc conn)
          let msg | ver >= 0x72000000 = case req of
                      ReqSqlBatch b -> CMSqlBatchH (transactionHeaders desc) b
                      ReqRpc r' -> CMRpcRequestH (transactionHeaders desc) r'
                  | otherwise = case req of
                      ReqSqlBatch b -> CMSqlBatch b
                      ReqRpc r' -> CMRpcRequest r'
          streamSend st $ Put.runPut $ putClientMessage (connPacketSize conn) msg
          return (Running, True)
        if not sent then return Nothing else do
         ts <- readResponse
         trackTransaction conn ts
         cancelled <- modifyMVar state $ \s -> return $ case s of
           Cancelled -> (Cancelled, True)
           _ -> (Finished, False)
         if cancelled
           then unless (isAttentionAck ts) drain >> return Nothing
           else return (Just ts)
      case r of
        Right (Just ts) -> void $ tryPutMVar result (Right ts)
        Right Nothing -> void $ tryPutMVar result (Left (toException ResponseTimeout))
        Left (e :: SomeException) -> do
          writeIORef (connBroken conn) True
          void $ tryPutMVar result (Left e)

    -- discard responses up to the acknowledgment of the ATTENTION
    drain = do
      ts <- readResponse
      trackTransaction conn ts
      unless (isAttentionAck ts) drain

    readResponse = readMessageC conn $ Get.runGetIncremental $ getServerTokenStreams ver

    cancel state finished = do
      sent <- modifyMVar state $ \s -> case s of
        Pending -> return (Aborted, False)
        Running -> do
          r <- try $ streamSend st $ Put.runPut $ putClientMessage (connPacketSize conn) CMAttention
          case r of
            Right () -> return (Cancelled, True)
            Left (_ :: SomeException) -> do
              writeIORef (connBroken conn) True
              streamClose st `catch` ignore
              return (s, False)
        _ -> return (s, False)
      -- give up when the server does not acknowledge in time
      when sent $ do
        ok <- timeout (attentionTimeout * 1000000) $ readMVar finished
        when (ok == Nothing) $ do
          writeIORef (connBroken conn) True
          streamClose st `catch` ignore

    ignore :: SomeException -> IO ()
    ignore _ = return ()


-- | A DONE token with the DONE_ATTN status bit.
isAttentionAck :: TokenStreams -> Bool
isAttentionAck (TokenStreams ts) = or [ st .&. 0x20 /= 0 | Done st _ _ <- dones ]
  where
    dones = [ d | t <- ts, d <- case t of
                                  TSDone d' -> [d']
                                  TSDoneProc d' -> [d']
                                  TSDoneInProc d' -> [d']
                                  _ -> [] ]


-- | Like 'readMessageS', keeping the bytes received after the message for the
-- next one (a response and an attention acknowledgment can arrive together).
readMessageC :: Connection -> Get.Decoder a -> IO a
readMessageC conn dec0 = do
  lo <- readIORef (connLeftover conn)
  writeIORef (connLeftover conn) B.empty
  go $ if B.null lo then dec0 else Get.pushChunk dec0 lo
  where
    go dec = case dec of
      Get.Done rest _ x -> writeIORef (connLeftover conn) rest >> return x
      Get.Fail _ _ err -> throwIO $ ProtocolError $ "readMessage: failed to decode a server message: " <> err
      Get.Partial _ -> do
        bs <- streamRecv (connStream conn)
        if B.null bs
          then throwIO $ ProtocolError "readMessage: connection closed by the server"
          else go $ Get.pushChunk dec bs


-- | Follow the transaction descriptor from ENVCHANGE tokens.
trackTransaction :: Connection -> TokenStreams -> IO ()
trackTransaction conn (TokenStreams tss) = mapM_ f tss
  where
    f (TSEnvChange t new _)
      | t == 8 || t == 12 = case runGetOrFail Get.getWord64le (LB.fromStrict new) of -- begin / defect
          Right (_,_,d) -> writeIORef (connTxDesc conn) d
          Left _ -> return ()
      | t `elem` [9,10,11,17] = writeIORef (connTxDesc conn) 0 -- commit / rollback / enlist / ended
    f _ = return ()
