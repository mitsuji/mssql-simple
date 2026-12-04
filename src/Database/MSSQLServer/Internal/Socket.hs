{-# LANGUAGE DeriveDataTypeable #-}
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
import Control.Exception (Exception, SomeException, throwIO, catch, onException)
import Control.Monad (when, void)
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
-- When an exchange is interrupted (an exception while sending or receiving,
-- or a timeout), the position in the stream is unknown and the connection is
-- marked broken.
data Connection = Connection { connStream      :: !Stream
                             , connPacketSize  :: !Word32
                             , connTdsVersion  :: !Word32       -- ^ from LOGINACK
                             , connLock        :: !(MVar ())
                             , connBroken      :: !(IORef Bool)
                             , connTxDesc      :: !(IORef Word64) -- ^ current transaction descriptor (TDS 7.2+)
                             , connCmdTimeout  :: !(Maybe Int)    -- ^ microseconds
                             }

newConnection :: Stream -> Word32 -> Word32 -> Maybe Int -> TokenStreams -> IO Connection
newConnection st ps ver tmo loginResponse = do
  lock <- newMVar ()
  broken <- newIORef False
  txDesc <- newIORef 0
  let conn = Connection st ps ver lock broken txDesc tmo
  trackTransaction conn loginResponse
  return conn


data Request = ReqSqlBatch !SqlBatch
             | ReqRpc !RpcRequest

-- | The server did not answer within the command timeout.
-- The connection can not be used any more.
data ResponseTimeout = ResponseTimeout
                     deriving (Show,Typeable)
instance Exception ResponseTimeout


-- | Send a request and read the whole response.
exchange :: Connection -> Request -> IO TokenStreams
exchange conn req = withMVar (connLock conn) $ \_ -> do
  broken <- readIORef (connBroken conn)
  when broken $ throwIO $ ProtocolError "the connection is broken (a previous request was interrupted)"
  let st = connStream conn
      ver = connTdsVersion conn
  desc <- readIORef (connTxDesc conn)
  let msg | ver >= 0x72000000 = case req of
              ReqSqlBatch b -> CMSqlBatchH (transactionHeaders desc) b
              ReqRpc r -> CMRpcRequestH (transactionHeaders desc) r
          | otherwise = case req of
              ReqSqlBatch b -> CMSqlBatch b
              ReqRpc r -> CMRpcRequest r
      go = do streamSend st $ Put.runPut $ putClientMessage (connPacketSize conn) msg
              readMessageS st $ Get.runGetIncremental $ getServerTokenStreams ver
      withTimeout act = case connCmdTimeout conn of
        Nothing -> act
        Just us -> timeout us act >>= maybe (throwIO ResponseTimeout) return
  r <- withTimeout go `onException` writeIORef (connBroken conn) True
  trackTransaction conn r
  return r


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
