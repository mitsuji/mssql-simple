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
                                            , exchangeWith
                                            , ResponseTimeout(..)
                                            ) where

import Control.Concurrent.MVar
import Control.Concurrent (forkIO)
import Control.Concurrent.STM
import Numeric.Natural (Natural)
import Control.Exception (Exception, SomeException, throwIO, catch, onException, mask, try, finally, evaluate)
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
                             , connMsgHandler  :: !(IORef (Info -> IO ())) -- ^ INFO messages (PRINT, RAISERROR with a low severity)
                             }

newConnection :: Stream -> Word32 -> Word32 -> Maybe Int -> TokenStreams -> IO Connection
newConnection st ps ver tmo loginResponse = do
  lock <- newMVar ()
  broken <- newIORef False
  txDesc <- newIORef 0
  leftover <- newIORef B.empty
  handler <- newIORef (const (return ()))
  let conn = Connection st ps ver lock broken txDesc tmo leftover handler
  trackTransaction conn loginResponse
  return conn


data Request = ReqSqlBatch !SqlBatch
             | ReqRpc !RpcRequest
             -- | An @INSERT BULK@ statement and its data: the data is sent
             -- when the statement succeeded
             | ReqBulk !SqlBatch !BulkLoad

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
                   | Finished  -- ^ the whole response was read
                   | Cancelled -- ^ an ATTENTION was sent

-- | A token decoder, and whether it has consumed part of a token.
data TokDec = TokDec !(Get.Decoder (TokenStream, TokenParserState)) !Bool

-- | What the worker hands to the caller.
data Item = ITokens ![TokenStream]  -- ^ the tokens of one packet
          | IEnd                    -- ^ end of the response
          | IError !SomeException


-- | Send a request and read the whole response.
exchange :: Connection -> Request -> IO TokenStreams
exchange conn req = exchangeWith conn req $ \next ->
  let go acc = next >>= maybe (return $ TokenStreams $ concat $ reverse acc) (\ts -> go (ts : acc))
  in go []


-- | Send a request and consume the response as it arrives: the consumer gets
-- an action that returns the tokens of the next packet, or 'Nothing' at the
-- end of the response. At most a few packets are buffered, so a large result
-- does not have to fit in memory.
--
-- When the consumer returns before the end of the response, or throws (also
-- on a command timeout, 'ResponseTimeout', or an asynchronous exception), the
-- request is cancelled with an ATTENTION and the rest of the response is
-- discarded in the background; the connection stays usable.
exchangeWith :: Connection -> Request -> (IO (Maybe [TokenStream]) -> IO a) -> IO a
exchangeWith conn req consumer = mask $ \restore -> do
  restore $ takeMVar (connLock conn)
  broken <- readIORef (connBroken conn)
  when broken $ do
    putMVar (connLock conn) ()
    throwIO $ ProtocolError "the connection is broken (a previous request could not be completed)"
  -- Encode the whole request before sending any of it: a value that cannot
  -- be encoded (e.g. out of the range of its type) is thrown here and the
  -- connection stays usable. The transaction descriptor is stable while the
  -- lock is held.
  desc <- readIORef (connTxDesc conn)
  let bytes = map Put.runPut (messages desc)
  encoded <- try $ restore $ evaluate (sum (map LB.length bytes))
  case encoded of
    Left (ex :: SomeException) -> putMVar (connLock conn) () >> throwIO ex
    Right _ -> return ()
  state <- newMVar Pending
  queue <- newTBQueueIO queueSize
  dropping <- newTVarIO False -- set when the caller is gone: drop what the worker delivers
  ended <- newIORef False
  finished <- newEmptyMVar
  -- the worker owns the lock from here on
  _ <- forkIO $ worker bytes state queue dropping `finally` (putMVar (connLock conn) () >> putMVar finished ())
  let next = do
        e <- readIORef ended
        if e then return Nothing else do
          let readQ = atomically (readTBQueue queue)
          item <- case connCmdTimeout conn of
            Nothing -> readQ
            Just us -> timeout us readQ >>= maybe (throwIO ResponseTimeout) return
          case item of
            ITokens ts -> do
              -- INFO messages go to the handler, in the caller's thread
              h <- readIORef (connMsgHandler conn)
              mapM_ h [ i | TSInfo i <- ts ]
              return (Just ts)
            IEnd -> writeIORef ended True >> return Nothing
            IError ex -> writeIORef ended True >> throwIO ex
      abandon = void $ forkIO (cancel state dropping finished)
  r <- restore (consumer next) `onException` abandon
  e <- readIORef ended
  unless e abandon -- the consumer stopped early
  return r
  where
    st = connStream conn
    ver = connTdsVersion conn

    deliver queue dropping item = atomically $
      (readTVar dropping >>= check) `orElse` writeTBQueue queue item

    -- the messages of the request: the next one is sent when the response
    -- to the previous one has no error
    messages desc = case req of
      ReqSqlBatch b -> [batch b]
      ReqRpc r'
        | ver >= 0x72000000 -> [msg $ CMRpcRequestH (transactionHeaders desc) r']
        | otherwise -> [msg $ CMRpcRequest r']
      ReqBulk b bl -> [batch b, putBulkLoadMessage (connPacketSize conn) ver bl]
      where
        msg = putClientMessage (connPacketSize conn)
        batch b
          | ver >= 0x72000000 = msg $ CMSqlBatchH (transactionHeaders desc) b
          | otherwise = msg $ CMSqlBatch b

    worker bytes state queue dropping = do
      r <- try $ sendAll bytes
      case r of
        Right () -> return ()
        Left (ex :: SomeException) -> do
          writeIORef (connBroken conn) True
          deliver queue dropping (IError ex)

      where
        sendAll [] = deliver queue dropping IEnd
        sendAll (b : rest) = do
          -- the state is held while sending, so that an ATTENTION follows the
          -- whole message
          sent <- modifyMVar state $ \s -> case s of
           Aborted -> return (s, Just False)
           Cancelled -> return (s, Nothing) -- cancelled between two messages
           _ -> do
            streamSend st b
            return (Running, Just True)
          case sent of
            Just False -> return ()
            Nothing -> drain
            Just True -> do
              failed <- newIORef False
              ack <- readResponse $ \ts -> do
                when (any isError ts) $ writeIORef failed True
                deliver queue dropping (ITokens ts)
              failed' <- readIORef failed
              let rest' = if failed' then [] else rest
              cancelled <- modifyMVar state $ \s -> return $ case s of
                Cancelled -> (Cancelled, True)
                _ | null rest' -> (Finished, False)
                  | otherwise -> (s, False)
              if cancelled
                then unless ack drain
                else sendAll rest'
        isError t = case t of
          TSError _ -> True
          _ -> False

    -- discard responses up to the acknowledgment of the ATTENTION
    drain = do
      ack <- readResponse (const (return ()))
      unless ack drain

    -- Read one response message packet by packet, parsing the tokens as they
    -- arrive. Returns whether an attention acknowledgment was seen.
    readResponse emit = goPacket (TokDec (newDecoder (tokenParserState ver)) False) False
      where
        newDecoder ps = Get.runGetIncremental (getTokenStream ps)
        goPacket dec ack = do
          (pt, eom, payload) <- readMessageC conn (Get.runGetIncremental getPacket)
          when (pt /= 0x04) $ throwIO $ ProtocolError $ "readResponse: unexpected packet type " <> show pt
          (dec', toks) <- feed dec payload []
          let ts = reverse toks
          unless (null ts) $ do
            trackTransaction conn (TokenStreams ts)
            emit ts
          -- strict: a lazy ack' would keep the tokens of every packet of
          -- the response until its end
          let ack' = ack || isAttentionAck (TokenStreams ts)
          ack' `seq` if not eom
            then goPacket dec' ack'
            else case dec' of
              TokDec _ False -> return ack'
              TokDec _ True -> throwIO $ ProtocolError "readResponse: the response ended in the middle of a token"
        -- push a chunk and collect the completed tokens
        feed d@(TokDec dec _) bs acc
          | B.null bs = return (d, acc)
          | otherwise = case Get.pushChunk dec bs of
              Get.Done rest _ (t, ps) -> feed (TokDec (newDecoder ps) False) rest (t : acc)
              dec'@(Get.Partial _) -> return (TokDec dec' True, acc)
              Get.Fail _ _ err -> throwIO $ ProtocolError $ "readResponse: failed to decode a token: " <> err

    cancel state dropping finished = do
      atomically $ writeTVar dropping True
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

-- | Packets buffered between the worker and the consumer.
queueSize :: Natural
queueSize = 16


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
