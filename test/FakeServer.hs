{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | A scripted TDS server on localhost for the tests of the connection
-- (login, encryption, redirects, cancellation, broken connections).
module FakeServer
  ( -- * Server
    withFakeServer
  , Peer
  , Msg (..)
  , recvMsg
  , sendMsg
  , sendMsgChunked
  , sendPartial
  , sendTokens
  , closePeer
    -- * Login
  , LoginOpts (..)
  , defaultLoginOpts
  , acceptLogin
  , acceptPrelogin
  , loginOk
  , Login7Fields (..)
  , login7Fields
  , serverParams
    -- * Tokens (TDS 7.4)
  , tokDone, tokDoneProc, tokDoneInProc
  , tokLoginAck, tokEnvPacketSize, tokRouting, tokEnvBeginTran
  , tokError, tokInfo
  , tokColMetaData, tokRow
  , tokReturnStatus, tokReturnValue
  , tokFeatureExtAckFedAuth
  , doneFinal, doneMore, doneAttn
  , int4, nvarchar
    -- * Requests
  , sqlText
  , txDescriptor
  , le16, le32
  ) where

import Control.Concurrent (forkIO, killThread, ThreadId)
import Control.Concurrent.MVar
import Control.Exception (SomeException, bracket, try, finally)
import Control.Monad (forever, unless, void, when)
import Data.Bits ((.&.), shiftR)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import Data.Binary (put, get)
import Data.Binary.Get (runGetOrFail)
import Data.Binary.Put (runPut)
import Data.IORef
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8, Word16, Word32)
import qualified Network.Socket as S
import qualified Network.Socket.ByteString as SB
import qualified Network.TLS as TLS
import Network.TLS.Extra.Cipher (ciphersuite_default)
#if !MIN_VERSION_tls(2,0,0)
import Data.Default.Class (def)
#endif

import Database.Tds.Message
import Database.Tds.Message.DataStream (putRawBytes)
import Database.Tds.Transport (newWrappedBackend)


-- | One end of a connection to the client: a socket, or TLS on it.
data Peer = Peer { pSock :: S.Socket
                 , pSend :: IORef (LB.ByteString -> IO ())
                 , pRecv :: IORef (IO B.ByteString)
                 , pBuf  :: IORef B.ByteString
                 }

newPeer :: S.Socket -> IO Peer
newPeer s = Peer s <$> newIORef (SB.sendAll s . LB.toStrict) <*> newIORef (SB.recv s 4096) <*> newIORef B.empty

useTls :: Peer -> TLS.Context -> IO ()
useTls p ctx = do
  writeIORef (pSend p) (TLS.sendData ctx)
  writeIORef (pRecv p) (TLS.recvData ctx)

usePlain :: Peer -> IO ()
usePlain p = do
  writeIORef (pSend p) (SB.sendAll (pSock p) . LB.toStrict)
  writeIORef (pRecv p) (SB.recv (pSock p) 4096)

closePeer :: Peer -> IO ()
closePeer p = S.close (pSock p)

recvBytes :: Peer -> Int -> IO B.ByteString
recvBytes p n = do
  buf <- readIORef (pBuf p)
  if B.length buf >= n
    then do let (a, b) = B.splitAt n buf
            writeIORef (pBuf p) b
            return a
    else do r <- readIORef (pRecv p)
            more <- r
            when (B.null more) $ fail "FakeServer: the client closed the connection"
            writeIORef (pBuf p) (buf <> more)
            recvBytes p n

-- | A message of the client: the packet type and the payload of its packets.
data Msg = Msg { msgType :: !Word8, msgBody :: !B.ByteString }
         deriving (Show)

recvMsg :: Peer -> IO Msg
recvMsg p = go B.empty
  where
    go acc = do
      h <- recvBytes p 8
      let ty = B.index h 0
          st = B.index h 1
          len = fromIntegral (B.index h 2) * 256 + fromIntegral (B.index h 3)
      body <- recvBytes p (len - 8)
      if st .&. 0x01 == 0x01 then return (Msg ty (acc <> body)) else go (acc <> body)

-- | Send a message in packets of at most 4096 bytes.
sendMsg :: Peer -> Word8 -> LB.ByteString -> IO ()
sendMsg p = sendMsgChunked p 4088

-- | Send a message with the given payload size per packet (to split tokens
-- across packets).
sendMsgChunked :: Peer -> Int -> Word8 -> LB.ByteString -> IO ()
sendMsgChunked p size = sendPackets p size True

-- | The first packets of a message (without the end of message), in
-- packets of the given payload size. The rest follows with 'sendMsgChunked'.
sendPartial :: Peer -> Int -> Word8 -> LB.ByteString -> IO ()
sendPartial p size = sendPackets p size False

sendPackets :: Peer -> Int -> Bool -> Word8 -> LB.ByteString -> IO ()
sendPackets p size final ty body = do
  send <- readIORef (pSend p)
  let chunks = case chunk (LB.toStrict body) of
                 [] -> [B.empty]
                 cs -> cs
      n = length chunks
  mapM_ (\(i, c) -> send $ LB.fromStrict $ header (final && i == n) i (B.length c) <> c) (zip [1 ..] chunks)
  where
    chunk b | B.null b = []
            | otherwise = let (a, r) = B.splitAt size b in a : chunk r
    header eom i len = B.pack $ [ty, if eom then 0x01 else 0x00] <> be16 (len + 8) <> [0, 0, fromIntegral (i :: Int), 0]

sendTokens :: Peer -> [LB.ByteString] -> IO ()
sendTokens p ts = sendMsg p 0x04 (mconcat ts)


-- | Accept connections on localhost and run the script for each one (in its
-- own thread). The action gets the port.
withFakeServer :: (Peer -> IO ()) -> (Int -> IO a) -> IO a
withFakeServer script act =
  bracket open S.close $ \ls -> do
    port <- fromIntegral <$> S.socketPort ls
    threads <- newIORef []
    acceptor <- forkIO $ forever $ do
      (s, _) <- S.accept ls
      t <- forkIO $ (newPeer s >>= \p -> void (try (script p) :: IO (Either SomeException ()))) `finally` S.close s
      modifyIORef threads (t :)
    act port `finally` (killThread acceptor >> readIORef threads >>= mapM_ killThread)
  where
    open = do
      s <- S.socket S.AF_INET S.Stream S.defaultProtocol
      S.setSocketOption s S.ReuseAddr 1
      S.bind s (S.SockAddrInet 0 (S.tupleToHostAddress (127, 0, 0, 1)))
      S.listen s 16
      return s


-- | How the server answers PRELOGIN and sets up TLS.
data LoginOpts = LoginOpts
  { loEncryption :: !Word8                     -- ^ ENCRYPT_OFF 0x00, ENCRYPT_ON 0x01, ENCRYPT_NOT_SUP 0x02, ENCRYPT_REQ 0x03
  , loMars :: !Word8
  , loTls :: !(Maybe TLS.ServerParams)        -- ^ for encryption
  , loStrict :: !Bool                          -- ^ TDS 8.0: TLS before PRELOGIN
  , loFedAuthRequired :: !Bool
  }

defaultLoginOpts :: LoginOpts
defaultLoginOpts = LoginOpts 0x02 0 Nothing False False

-- | Answer PRELOGIN (and set up TLS); returns the client's PRELOGIN options.
acceptPrelogin :: LoginOpts -> Peer -> IO [PreloginOption]
acceptPrelogin o p = do
  when (loStrict o) $ do
    Just params <- return (loTls o)
    ctx <- TLS.contextNew (pSock p) params
    TLS.handshake ctx
    useTls p ctx
  Msg 0x12 body <- recvMsg p
  let Prelogin opts = decodePrelogin body
  sendMsg p 0x04 $ runPut $ put $ Prelogin $
    [ PLOVersion 16 0 1000 0, PLOEncryption (loEncryption o), PLOInstopt "", PLOThreadid Nothing, PLOMars (loMars o) ]
    <> (if loFedAuthRequired o then [PLOFedAuthRequired 0x01] else [])
  return opts
  where
    decodePrelogin b = case runGetOrFail get (LB.fromStrict b) of
      Right (_, _, x) -> x
      Left (_, _, e) -> error e

-- | Answer PRELOGIN, set up TLS as negotiated and read LOGIN7. The reply to
-- LOGIN7 is up to the caller ('loginOk', an error, a route).
acceptLogin :: LoginOpts -> Peer -> IO B.ByteString
acceptLogin o p = do
  cliOpts <- acceptPrelogin o p
  let cliEnc = head ([ e | PLOEncryption e <- cliOpts ] <> [0x00])
      full = loEncryption o `elem` [0x01, 0x03] || cliEnc `elem` [0x01, 0x03]
      none = not full && (loEncryption o == 0x02 || cliEnc == 0x02)
  if loStrict o || none
    then msgBody <$> recvMsg p
    else do
      Just params <- return (loTls o)
      be <- newWrappedBackend (pSock p)
      ctx <- TLS.contextNew be params
      TLS.handshake ctx
      useTls p ctx
      Msg 0x10 l7 <- recvMsg p
      unless full $ usePlain p -- the legacy mode: only LOGIN7 is encrypted
      return l7

-- | LOGINACK (TDS 7.4), the packet size and DONE.
loginOk :: Peer -> IO ()
loginOk p = sendTokens p [tokLoginAck 0x74000004, tokEnvPacketSize 4096, tokDone 0 0 0]

-- | Fields of LOGIN7 (TDS 7.2+ layout).
data Login7Fields = Login7Fields { lfHostName, lfUserName, lfAppName, lfServerName, lfLibrary, lfDatabase :: T.Text
                                 , lfTdsVersion :: Word32, lfPacketSize :: Word32 }
                  deriving (Show)

login7Fields :: B.ByteString -> Login7Fields
login7Fields b = Login7Fields (str 0) (str 1) (str 3) (str 4) (str 6) (str 8) (w32 4) (w32 8)
  where
    w16 i = fromIntegral (B.index b i) + 256 * fromIntegral (B.index b (i + 1)) :: Int
    w32 i = sum [ fromIntegral (B.index b (i + k)) * 256 ^ k | k <- [0 .. 3] ] :: Word32
    str k = let ib = w16 (36 + 4 * k); cch = w16 (38 + 4 * k)
            in TE.decodeUtf16LE (B.take (2 * cch) (B.drop ib b))

-- | TLS server parameters with the test certificate (CN localhost); the
-- SNI the client sends is recorded.
serverParams :: IORef [Maybe String] -> IO TLS.ServerParams
serverParams sni = do
  Right cred <- TLS.credentialLoadX509 "test/data/server.pem" "test/data/server.key"
  return defaultServer
    { TLS.serverShared = (TLS.serverShared defaultServer) { TLS.sharedCredentials = TLS.Credentials [cred] }
    , TLS.serverSupported = (TLS.serverSupported defaultServer)
        { TLS.supportedVersions = [TLS.TLS13, TLS.TLS12], TLS.supportedCiphers = ciphersuite_default }
    , TLS.serverHooks = (TLS.serverHooks defaultServer)
        { TLS.onServerNameIndication = \n -> modifyIORef sni (n :) >> return mempty
        , TLS.onALPNClientSuggest = Just $ \ps -> return (if "tds/8.0" `elem` ps then "tds/8.0" else "")
        }
    }
  where
#if MIN_VERSION_tls(2,0,0)
    defaultServer = TLS.defaultParamsServer
#else
    defaultServer = def
#endif


-- Tokens ------------------------------------------------------------------

le16 :: Integral a => a -> [Word8]
le16 n = [fromIntegral n, fromIntegral (toInteger n `shiftR` 8)]

le32 :: Integral a => a -> [Word8]
le32 n = [ fromIntegral (toInteger n `shiftR` (8 * k)) | k <- [0 .. 3] ]

le64 :: Integral a => a -> [Word8]
le64 n = [ fromIntegral (toInteger n `shiftR` (8 * k)) | k <- [0 .. 7] ]

be16 :: Int -> [Word8]
be16 n = [fromIntegral (n `shiftR` 8), fromIntegral n]

utf16 :: T.Text -> [Word8]
utf16 = B.unpack . TE.encodeUtf16LE

units :: T.Text -> Int
units t = length (utf16 t) `div` 2

bVar, usVar :: T.Text -> [Word8]
bVar t = fromIntegral (units t) : utf16 t
usVar t = le16 (units t) <> utf16 t

bytes :: [Word8] -> LB.ByteString
bytes = LB.pack

withLen16 :: Word8 -> [Word8] -> LB.ByteString
withLen16 tok body = bytes $ tok : le16 (length body) <> body

-- DONE status bits
doneFinal, doneMore, doneAttn :: Word16
doneFinal = 0x00
doneMore = 0x01
doneAttn = 0x20

tokDone, tokDoneProc, tokDoneInProc :: Word16 -> Word16 -> Int -> LB.ByteString
tokDone st cmd n = bytes $ 0xfd : le16 st <> le16 cmd <> le64 n
tokDoneProc st cmd n = bytes $ 0xfe : le16 st <> le16 cmd <> le64 n
tokDoneInProc st cmd n = bytes $ 0xff : le16 st <> le16 cmd <> le64 n

tokLoginAck :: Word32 -> LB.ByteString
tokLoginAck ver = withLen16 0xad $ [0x01] <> [ fromIntegral (ver `shiftR` (8 * k)) | k <- [3, 2, 1, 0] ]
                                  <> bVar "Fake SQL Server" <> [16, 0, 3, 232]

tokEnvPacketSize :: Int -> LB.ByteString
tokEnvPacketSize n = withLen16 0xe3 $ [4] <> bVar (T.pack (show n)) <> bVar "4096"

-- | ENVCHANGE routing (type 20).
tokRouting :: T.Text -> Int -> LB.ByteString
tokRouting server port = withLen16 0xe3 $ [20] <> le16 (length val) <> val <> [0, 0]
  where val = [0] <> le16 port <> usVar server

-- | ENVCHANGE begin transaction (type 8) with the descriptor.
tokEnvBeginTran :: [Word8] -> LB.ByteString
tokEnvBeginTran desc = withLen16 0xe3 $ [8, fromIntegral (length desc)] <> desc <> [0]

tokError, tokInfo :: Int -> T.Text -> LB.ByteString
tokError n msg = withLen16 0xaa $ le32 n <> [1, 16] <> usVar msg <> bVar "fake" <> bVar "" <> le32 (1 :: Int)
tokInfo n msg = withLen16 0xab $ le32 n <> [1, 0] <> usVar msg <> bVar "fake" <> bVar "" <> le32 (1 :: Int)

tokColMetaData :: [(TypeInfo, T.Text)] -> LB.ByteString
tokColMetaData cols = bytes (0x81 : le16 (length cols)) <> mconcat (map col cols)
  where col (ti, name) = bytes (le32 (0 :: Int) <> le16 (0x0009 :: Int)) <> runPut (put ti) <> bytes (bVar name)

tokRow :: [(TypeInfo, RawBytes)] -> LB.ByteString
tokRow vals = bytes [0xd1] <> mconcat [ runPut (putRawBytes ti rb) | (ti, rb) <- vals ]

tokReturnStatus :: Int -> LB.ByteString
tokReturnStatus n = bytes (0x79 : le32 n)

tokReturnValue :: Int -> T.Text -> TypeInfo -> RawBytes -> LB.ByteString
tokReturnValue ordinal name ti rb =
  bytes (0xac : le16 ordinal <> bVar name <> [0x01] <> le32 (0 :: Int) <> le16 (0x0009 :: Int)) <> runPut (put ti) <> runPut (putRawBytes ti rb)

-- | FEATUREEXTACK acknowledging FEDAUTH (security token: no data).
tokFeatureExtAckFedAuth :: LB.ByteString
tokFeatureExtAckFedAuth = bytes $ [0xae, 0x02] <> le32 (0 :: Int) <> [0xff]

int4 :: TypeInfo
int4 = TIIntN4

nvarchar :: TypeInfo
nvarchar = TINVarChar 8000 (Collation 0x0904d000 0x34)


-- Requests -----------------------------------------------------------------

-- | The SQL text of a SQL batch (after ALL_HEADERS).
sqlText :: B.ByteString -> T.Text
sqlText b = TE.decodeUtf16LE (B.drop (headersLength b) b)

headersLength :: B.ByteString -> Int
headersLength b = sum [ fromIntegral (B.index b k) * 256 ^ k | k <- [0 .. 3] ]

-- | The transaction descriptor of ALL_HEADERS.
txDescriptor :: B.ByteString -> [Word8]
txDescriptor b = B.unpack (B.take 8 (B.drop 10 b))
