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
                                            , exchange
                                            ) where

import Control.Concurrent.MVar
import Control.Exception (Exception, SomeException, throwIO, catch, onException)
import Control.Monad (when, void)
import Data.IORef
import Data.Typeable (Typeable)
import Data.Word (Word32)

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
tlsStream sock ctx = Stream { streamSend  = TLS.sendData ctx
                            , streamRecv  = TLS.recvData ctx
                            , streamClose = (TLS.bye ctx `catch` ignore) >> Socket.close sock
                            }
  where
    ignore :: SomeException -> IO ()
    ignore _ = return ()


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
-- When an exchange is interrupted (an exception while sending or receiving),
-- the position in the stream is unknown and the connection is marked broken.
data Connection = Connection { connStream     :: !Stream
                             , connPacketSize :: !Word32
                             , connTdsVersion :: !Word32
                             , connLock       :: !(MVar ())
                             , connBroken     :: !(IORef Bool)
                             }

-- | Send a client message and read the whole response.
exchange :: Connection -> ClientMessage -> IO TokenStreams
exchange conn msg = withMVar (connLock conn) $ \_ -> do
  broken <- readIORef (connBroken conn)
  when broken $ throwIO $ ProtocolError "the connection is broken (a previous request was interrupted)"
  let st = connStream conn
  r <- (do streamSend st $ Put.runPut $ putClientMessage (connPacketSize conn) msg
           readMessageS st $ Get.runGetIncremental getServerMessage)
       `onException` writeIORef (connBroken conn) True
  return r
