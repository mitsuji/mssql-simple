{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- SQL Server client library implemented in Haskell
--
-- [Usage Example](https://github.com/mitsuji/mssql-simple-example/blob/master/app/Main.hs)


module Database.MSSQLServer.Connection
  (
    -- * Connect with the SQL Server
    -- $use

      ConnectInfo(..)
    , defaultConnectInfo
    , Connection
    , connect
    , connectWithoutEncryption
    , close
    , ProtocolError(..)
    , AuthError(..)

    -- * Connect with settings
    -- $connectWith
    , ConnectSettings(..)
    , defaultConnectSettings
    , fromConnectInfo
    , Encrypt(..)
    , Authentication(..)
    , ApplicationIntent(..)
    , connectWith
    , ConnectTimeout(..)
    , ResponseTimeout(..)
    , connectionTdsVersion
    , isBroken
    , setMessageHandler
    , isTransientError
    ) where

import qualified Network.Socket as Socket
import Network.Socket (AddrInfo(..),Socket)
import Network.Socket.ByteString.Lazy (sendAll)

import Data.Monoid ((<>),mempty)

import qualified Data.ByteString as B

import qualified Data.Text as T
import qualified Data.Text.IO as T
import qualified Data.Text.Encoding as T

import qualified Data.Binary.Put as Put
import qualified Data.Binary.Get as Get

import Control.Monad (when)
import Control.Exception (Exception(..),SomeException,IOException,throwIO,try,bracketOnError)
import Control.Concurrent (threadDelay)
import Data.List (isInfixOf)
import Data.Char (isDigit)

import qualified Network.TLS as TLS
import Network.HostName (getHostName)

import Database.Tds.Message
import Database.Tds.Transport (contextNewWith, contextNewStrict, clientParamsTrustServerCertificate, clientParamsValidating, clientParamsValidatingWithCA)
import Database.MSSQLServer.Internal.Socket ( ProtocolError(..), readMessage, readMessageS
                                            , Stream(..), plainStream, tlsStream
                                            , Connection(..), newConnection, ResponseTimeout(..) )

import Data.IORef (readIORef, writeIORef)
import Data.Maybe (listToMaybe, isJust)
import System.Timeout (timeout)
import qualified Data.ByteString.Char8 as BC

import Data.Word (Word8,Word16,Word32)
import Data.Bits ((.|.))
import Data.Int (Int32)
import Data.Typeable(Typeable)

data AuthError = AuthError !Info
               deriving (Show,Typeable)
instance Exception AuthError




data ConnectInfo = ConnectInfo { connectHost :: !String
                               , connectPort :: !String
                               , connectDatabase :: !String
                               , connectUser :: !String
                               , connectPassword :: !String
                               , connectEncryption :: !Word8
                               , connectPacketSize :: !Word32
                               , connectOptionFlags1 :: !Word8
                               , connectOptionFlags2 :: !Word8
                               , connectOptionFlags3 :: !Word8
                               , connectTypeFlags :: !Word8
                               , connectTimeZone :: !Int32
                               , connectCollation :: !Collation32
                               , connectLanguage :: !String
                               , connectAppName :: !String
                               , connectServerName :: !String
                               }

defaultConnectInfo :: ConnectInfo
defaultConnectInfo =
  let
    l7 = defaultLogin7
  in ConnectInfo { connectHost = mempty
                 , connectPort = mempty
                 , connectDatabase = T.unpack $ l7Database l7
                 , connectUser = T.unpack $ l7UserName l7
                 , connectPassword = T.unpack $ l7Password l7
                 , connectEncryption = 0x00 -- 0x00: ENCRYPT_OFF (Encrypt login packet only), 0x02: ENCRYPT_NOT_SUP (No encryption)
                 , connectPacketSize = l7PacketSize l7
                 , connectOptionFlags1 = l7OptionFlags1 l7
                 , connectOptionFlags2 = l7OptionFlags2 l7
                 , connectOptionFlags3 = l7OptionFlags3 l7
                 , connectTypeFlags = l7TypeFlags l7
                 , connectTimeZone = l7TimeZone l7
                 , connectCollation = l7Collation l7
                 , connectLanguage = T.unpack $ l7Language l7
                 , connectAppName = T.unpack $ l7AppName l7
                 , connectServerName = T.unpack $ l7ServerName l7
                 }

                   
{-# DEPRECATED connect "connect encrypts only the login packet and does not validate the server certificate; use connectWith (fromConnectInfo info)" #-}
connect :: ConnectInfo -> IO Connection
connect ci@(ConnectInfo host port _ _ _ _ _ _ _ _ _ _ _ _ _ _) = do
  addrs <- resolve host port
  bracketOnError (connectAny addrs) Socket.close $ \sock ->
    connectOnSocket ci (return $ clientParamsTrustServerCertificate host) sock


-- | How the session is protected, decided from the PRELOGIN exchange.
data EncryptionMode = EncryptNone      -- ^ nothing is encrypted
                    | EncryptLoginOnly -- ^ only the LOGIN7 packet is encrypted
                    | EncryptFull      -- ^ the whole session is encrypted
                    deriving (Eq,Show)

-- | Decide the encryption mode from the client request and the server response.
--
-- [MS-TDS 2.2.6.5] The client must not downgrade: a server that answers
-- ENCRYPT_NOT_SUP to a client that asked for encryption is an error.
negotiateEncryption :: Word8 -> Word8 -> Either String EncryptionMode
negotiateEncryption client server = case (client, server) of
  (_   , 0x01) -> Right EncryptFull
  (_   , 0x03) -> Right EncryptFull
  (0x02, 0x02) -> Right EncryptNone
  (0x00, 0x00) -> Right EncryptLoginOnly
  (0x02, 0x00) -> Right EncryptNone
  (_   , 0x02) -> Left "connect: the server does not support encryption"
  (_   , 0x00) -> Left "connect: the server does not support full encryption"
  _            -> Left $ "connect: unknown encryption mode reported by the server: " <> show server


connectOnSocket :: ConnectInfo -> IO TLS.ClientParams -> Socket -> IO Connection
connectOnSocket ci@(ConnectInfo _ _ _ _ _ encrypt ps _ _ _ _ _ _ _ _ _) mkParams sock = do
  when (encrypt `notElem` [0x00,0x01,0x02,0x03]) $
    throwIO $ ProtocolError "connect: unsupported encryption mode (use 0x00, 0x01, 0x02 or 0x03)"

  Prelogin plResOpts <- performPrelogin sock ps encrypt

  PLOEncryption modeEnc:_  <- case filter isPLOEncryption plResOpts of
                                [] -> throwIO $ ProtocolError "connect: PLOEncryption is necessary"
                                xs -> return xs
  case filter isPLOMars plResOpts of
    PLOMars modeMars:_ | modeMars /= 0 -> throwIO $ ProtocolError "connect: Server reported unsupported mars mode"
    _ -> return ()
  mode <- either (throwIO . ProtocolError) return $ negotiateEncryption encrypt modeEnc

  login7 <- newLogin7 ci
  let loginMsg = Put.runPut $ putClientMessage ps $ CMLogin7 login7

  (st, tss) <- case mode of
    EncryptNone -> do
      let st = plainStream sock
      streamSend st loginMsg
      tss <- readMessageS st $ Get.runGetIncremental getServerMessage
      return (st, tss)
    EncryptLoginOnly -> do
      tlsContext <- contextNewWith sock =<< mkParams
      TLS.handshake tlsContext
      TLS.sendData tlsContext loginMsg
      -- the server switches back to plain packets after the LOGIN7 packet
      let st = plainStream sock
      tss <- readMessageS st $ Get.runGetIncremental getServerMessage
      return (st, tss)
    EncryptFull -> do
      tlsContext <- contextNewWith sock =<< mkParams
      TLS.handshake tlsContext
      let st = tlsStream sock tlsContext
      streamSend st loginMsg
      tss <- readMessageS st $ Get.runGetIncremental getServerMessage
      return (st, tss)

  tdsVer <- validLoginAck login7 tss

  newConnection st ps tdsVer Nothing tss



{-# DEPRECATED connectWithoutEncryption "use connectWith with csEncrypt = EncryptOff" #-}
connectWithoutEncryption :: ConnectInfo -> IO Connection
connectWithoutEncryption ci = connect $ ci {connectEncryption = 0x02}


close :: Connection -> IO ()
close conn = streamClose (connStream conn)




performPrelogin :: Socket -> Word32 -> Word8 -> IO Prelogin
performPrelogin sock ps enc = do
  -- https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/60f56408-0188-4cd5-8b90-25c6f2423868
  --
  -- Prelogin
  --
  -- [TODO] Threadid support
  -- [TODO] Mars support
  let clientPrelogin = Prelogin [ PLOVersion 8 0 341 0
                                , PLOEncryption enc
                                , PLOInstopt "MSSQLServer"
                                , PLOThreadid (Just 1000) -- [TODO]
                                , PLOMars 0 -- [TODO]
                                ]
  sendAll sock $ Put.runPut $ putClientMessage ps $ CMPrelogin clientPrelogin
  serverPrelogin <- readMessage sock $ Get.runGetIncremental getServerMessage
  
  return serverPrelogin


  
newLogin7 :: ConnectInfo -> IO Login7
newLogin7 (ConnectInfo _ _ database user pass _ _ optf1 optf2 optf3 typef tz coll lang app serv) = do
  ---
  --- Login7
  ---
  -- [TODO] process ID support
  -- [TODO] MAC address support
  hostname <- getHostName
  let login7 = defaultLogin7 { l7ClientProgVer = 1
                             , l7OptionFlags1 = optf1
                             , l7OptionFlags2 = optf2
                             , l7OptionFlags3 = optf3
                             , l7TypeFlags = typef
                             , l7TimeZone = tz
                             , l7Collation = coll
                             , l7CltIntName = T.pack "mssql-simple"
                             , l7Language = T.pack lang
                             , l7ClientPID = 1 -- [TODO]
                             , l7ClientMacAddr = B.pack [0x00,0x00,0x00,0x00,0x00,0x00] -- [TODO]
                             , l7ClientHostName = T.pack hostname
                             , l7AppName = T.pack app
                             , l7ServerName = T.pack serv
                             , l7UserName = T.pack user
                             , l7Password = T.pack pass
                             , l7Database = T.pack database
                             }
  return login7



validLoginAck :: Login7 -> TokenStreams -> IO Word32
validLoginAck login7 (TokenStreams loginResTokenStreams) = do

  let loginAcks   = filter isTSLoginAck loginResTokenStreams
  when (null loginAcks) $ do
    TSError info:_ <- case filter isTSError loginResTokenStreams of
                        [] -> throwIO $ ProtocolError "validLoginAck: TSError is necessary"
                        xs -> return xs
    throwIO $ AuthError info

  let (TSLoginAck _ tdsVersion' _ _):_ = loginAcks
  when (tdsVersion /= tdsVersion') $ throwIO $ ProtocolError "validLoginAck: Server reported unsupported tds version"

  return tdsVersion'
  where

    isTSLoginAck :: TokenStream -> Bool
    isTSLoginAck (TSLoginAck{}) = True
    isTSLoginAck _ = False

    isTSError :: TokenStream -> Bool
    isTSError (TSError{}) = True
    isTSError _ = False

    printEnvChange :: TokenStream -> IO ()
    printEnvChange (TSEnvChange t o n) = do
      putStr "TSEnvChange: "
      case t of
        1 -> T.putStr $ "Database: "   <> T.decodeUtf16LE o <> " -> " <> T.decodeUtf16LE n
        2 -> T.putStr $ "Language: "   <> T.decodeUtf16LE o <> " -> " <> T.decodeUtf16LE n
        3 -> T.putStr $ "Charset: "    <> T.decodeUtf16LE o <> " -> " <> T.decodeUtf16LE n
        4 -> T.putStr $ "PacketSize: " <> T.decodeUtf16LE o <> " -> " <> T.decodeUtf16LE n
        5 -> T.putStr $ "DSLID:      " <> T.decodeUtf16LE n
        6 -> T.putStr $ "DSCFlags: "   <> T.decodeUtf16LE n
        7 -> putStr $ "Collaction: " <> show o <> " -> " <> show n
        8 -> putStr $ "BeginTran: " <> show n
        9 -> putStr $ "CommitTran: " <> show o
        10 -> putStr $ "RollbackTran: " <> show o
        11 -> putStr $ "EnlistDTCTran: " <> show o
        12 -> putStr $ "DefactTran: " <> show n
        13 -> T.putStr $ "MirrorPartner: " <> T.decodeUtf16LE n
        15 -> putStr $ "PromoteTran: " <> show n
        16 -> putStr $ "TranManAddr: " <> show n
        17 -> putStr $ "TranEndedr: " <> show o
        18 -> putStr $ "ResetAck: "
        19 -> T.putStr $ "SendsBackInfo: " <> T.decodeUtf16LE n
        20 -> putStr $ "Routing: " <> show n
      putStrLn mempty



isPLOEncryption :: PreloginOption -> Bool
isPLOEncryption (PLOEncryption{}) = True
isPLOEncryption _ = False

isPLOMars :: PreloginOption -> Bool
isPLOMars (PLOMars{}) = True
isPLOMars _ = False

resolve :: String -> String -> IO [AddrInfo]
resolve host port = do
  let hints = Socket.defaultHints { addrSocketType = Socket.Stream }
  addrs <- Socket.getAddrInfo (Just hints) (Just host) (Just port)
  case addrs of
    [] -> throwIO $ ProtocolError $ "connect: could not resolve " <> host
    _  -> return addrs

-- | Try the addresses in order and return the first connected socket.
connectAny :: [AddrInfo] -> IO Socket
connectAny [] = throwIO $ ProtocolError "connect: no address to connect"
connectAny (addr:rest) = do
  r <- try $ bracketOnError (Socket.socket (addrFamily addr) (addrSocketType addr) (addrProtocol addr)) Socket.close $ \sock -> do
    Socket.connect sock $ addrAddress addr
    return sock
  case r of
    Right sock -> return sock
    Left e | null rest -> throwIO (e :: SomeException)
           | otherwise -> connectAny rest




-- | TDS version negotiated with the server (from LOGINACK)
connectionTdsVersion :: Connection -> Word32
connectionTdsVersion = connTdsVersion

-- | True when the connection can not be used any more: an I/O or protocol
-- error, or a cancelled request (timeout or asynchronous exception) that the
-- server did not acknowledge in time. A cancelled request alone does not
-- break the connection.
isBroken :: Connection -> IO Bool
isBroken = readIORef . connBroken



-- | Receive the INFO messages of the server (@PRINT@, @RAISERROR@ with a
-- severity of 10 or less, ...) on this connection. The handler runs in the
-- thread that made the request, while the response is read.
setMessageHandler :: Connection -> (Info -> IO ()) -> IO ()
setMessageHandler conn = writeIORef (connMsgHandler conn)


-- | How the connection is encrypted.
data Encrypt = -- | TDS 8.0: TLS (1.2 or 1.3) is established before anything else
               -- (SQL Server 2022 or later, Azure SQL)
               EncryptStrict
               -- | The whole session is encrypted (TLS 1.2). Fails if the server
               -- does not support encryption.
             | EncryptMandatory
               -- | Encrypt the whole session if the server requires it,
               -- otherwise encrypt the login packet only (the server certificate
               -- is not validated in the latter case). Fails if the server does
               -- not support encryption at all (unlike Microsoft.Data.SqlClient,
               -- the login is never sent unencrypted); use 'EncryptOff' for such
               -- a server.
             | EncryptOptional
               -- | No encryption at all (unless the server requires it).
             | EncryptOff
             deriving (Show,Eq)

data Authentication = -- | SQL Server authentication: user name and password
                      SqlPassword !String !String
                      -- | Microsoft Entra ID access token for
                      -- @https://database.windows.net/@. The action is run on
                      -- every connection attempt, so it can refresh the token.
                    | AccessToken (IO T.Text)

instance Show Authentication where
  show (SqlPassword u _) = "SqlPassword " <> show u <> " <hidden>"
  show (AccessToken _) = "AccessToken <action>"

data ApplicationIntent = ReadWrite | ReadOnly
                       deriving (Show,Eq)

-- | Settings for 'connectWith'. The names follow the connection string
-- keywords of Microsoft.Data.SqlClient.
data ConnectSettings = ConnectSettings { csHost :: !String
                                       , csPort :: !Int
                                       , csDatabase :: !String
                                       , csAuthentication :: !Authentication
                                       , csEncrypt :: !Encrypt
                                         -- | Do not validate the server certificate (development only)
                                       , csTrustServerCertificate :: !Bool
                                         -- | Server name for TLS: sent as SNI and expected in the server
                                         -- certificate (defaults to 'csHost'). Use it to validate the
                                         -- certificate when connecting with an IP address, an alias or
                                         -- through a tunnel. It applies to 'csHost' only: after a redirect
                                         -- (Azure SQL) the certificate is checked against the new host.
                                         -- SNI is not sent when the name is an IP address.
                                       , csHostNameInCertificate :: !(Maybe String)
                                         -- | PEM file with additional trusted CA certificates (e.g. a private CA)
                                       , csCAFile :: !(Maybe FilePath)
                                       , csApplicationName :: !String
                                       , csApplicationIntent :: !ApplicationIntent
                                         -- | Seconds to wait for the login to complete (including redirects)
                                       , csConnectTimeout :: !(Maybe Int)
                                         -- | Seconds to wait for each response. On a timeout the
                                         -- request is cancelled ('ResponseTimeout') and the
                                         -- connection stays usable
                                       , csCommandTimeout :: !(Maybe Int)
                                         -- | TDS version to request ('tdsVersion74' by default)
                                       , csTdsVersion :: !Word32
                                       , csPacketSize :: !Word32
                                       , csLanguage :: !String
                                         -- | Maximum number of routing redirects to follow (Azure SQL redirect / read-only routing)
                                       , csMaxRedirects :: !Int
                                         -- | Retries of the login on transient errors (Azure SQL failover, throttling, network)
                                       , csConnectRetryCount :: !Int
                                         -- | Seconds between the retries
                                       , csConnectRetryInterval :: !Int
                                         -- | INFO messages of the server ('setMessageHandler')
                                       , csOnMessage :: !(Info -> IO ())
                                       , csLogin7 :: !(Login7 -> Login7) -- ^ last chance to change LOGIN7 (option flags, collation, ...)
                                       }

defaultConnectSettings :: ConnectSettings
defaultConnectSettings =
  ConnectSettings { csHost = "localhost"
                  , csPort = 1433
                  , csDatabase = mempty
                  , csAuthentication = SqlPassword mempty mempty
                  , csEncrypt = EncryptMandatory
                  , csTrustServerCertificate = False
                  , csHostNameInCertificate = Nothing
                  , csCAFile = Nothing
                  , csApplicationName = mempty
                  , csApplicationIntent = ReadWrite
                  , csConnectTimeout = Just 15
                  , csCommandTimeout = Nothing
                  , csTdsVersion = tdsVersion74
                  , csPacketSize = 4096
                  , csLanguage = mempty
                  , csMaxRedirects = 5
                  , csConnectRetryCount = 2
                  , csConnectRetryInterval = 5
                  , csOnMessage = const (return ())
                  , csLogin7 = id
                  }

-- | Settings equivalent to the 'ConnectInfo' (but secure by default:
-- 'EncryptMandatory', certificate validation and TDS 7.4).
fromConnectInfo :: ConnectInfo -> ConnectSettings
fromConnectInfo ci =
  defaultConnectSettings { csHost = connectHost ci
                         , csPort = maybe 1433 id $ readPort $ connectPort ci
                         , csDatabase = connectDatabase ci
                         , csAuthentication = SqlPassword (connectUser ci) (connectPassword ci)
                         , csApplicationName = connectAppName ci
                         , csPacketSize = connectPacketSize ci
                         , csLanguage = connectLanguage ci
                         , csLogin7 = \l7 -> l7 { l7OptionFlags1 = connectOptionFlags1 ci
                                                , l7OptionFlags2 = connectOptionFlags2 ci .|. 0x02 -- fODBC: (max) values are not cut at TEXTSIZE 4096
                                                , l7OptionFlags3 = connectOptionFlags3 ci
                                                , l7TypeFlags = connectTypeFlags ci .|. l7TypeFlags l7
                                                , l7TimeZone = connectTimeZone ci
                                                , l7Collation = connectCollation ci
                                                , l7ServerName = T.pack $ connectServerName ci
                                                }
                         }
  where
    readPort p = case reads p of
      [(n,"")] -> Just n
      _ -> Nothing


-- | The login did not complete within 'csConnectTimeout'.
data ConnectTimeout = ConnectTimeout
                    deriving (Show,Typeable)
instance Exception ConnectTimeout


-- | Connect to the server.
--
-- Unlike 'connect', the defaults are secure: the whole session is encrypted,
-- the server certificate is validated against the system certificate store
-- and TDS 7.4 is requested. Azure SQL Database (including Microsoft Entra ID
-- access tokens and the Redirect connection policy) is supported.
connectWith :: ConnectSettings -> IO Connection
connectWith cs = retry (csConnectRetryCount cs)
  where
    retry n = do
      r <- try (connectWithOnce cs)
      case r of
        Right conn -> return conn
        Left e | n > 0 && isTransientError e -> do
                   threadDelay (csConnectRetryInterval cs * 1000000)
                   retry (n - 1)
               | otherwise -> throwIO e

-- | Errors worth retrying: Azure SQL transient errors (failover, throttling,
-- database not available yet), timeouts and network errors.
isTransientError :: SomeException -> Bool
isTransientError e
  | Just (AuthError (Info n _ _ _ _ _ _)) <- fromException e = n `elem` transientErrorNumbers
  | Just (ConnectTimeout) <- fromException e = True
  | Just (_ :: IOException) <- fromException e = True
  | Just (ProtocolError msg) <- fromException e = "closed" `isInfixOf` msg
  | Just (_ :: TLS.TLSException) <- fromException e = False -- certificate errors etc.
  | otherwise = False
  where
    transientErrorNumbers = [4060, 4221, 10928, 10929, 40197, 40501, 40613, 42108, 42109, 49918, 49919, 49920, 233, 64, 10053, 10054, 10060]

connectWithOnce :: ConnectSettings -> IO Connection
connectWithOnce cs = case csConnectTimeout cs of
  Nothing -> first
  Just sec -> timeout (sec * 1000000) first >>= maybe (throwIO ConnectTimeout) return
  where
    first = go (csMaxRedirects cs) (csHostNameInCertificate cs) (csHost cs) (csPort cs)
    -- the server name for TLS: csHostNameInCertificate for csHost, the host itself after a redirect
    go redirects mServerName host port = do
      addrs <- resolve host (show port)
      r <- bracketOnError (connectAny addrs) Socket.close $ \sock -> do
        r <- loginWith cs host (maybe host id mServerName) sock
        case r of
          Left _ -> Socket.close sock -- routed elsewhere
          Right _ -> return ()
        return r
      case r of
        Right conn -> return conn
        Left (host', port')
          | redirects <= 0 -> throwIO $ ProtocolError "connect: too many redirects"
          | otherwise -> go (redirects - 1) Nothing (T.unpack host') (fromIntegral port')


-- | An IPv4 or IPv6 address (as opposed to a host name).
isIpAddress :: String -> Bool
isIpAddress s = ':' `elem` s || (not (null s) && all (\c -> isDigit c || c == '.') s)


-- | Log in on a connected socket. The arguments are the host and the server
-- name for TLS (SNI and the name in the certificate). Left: the server routes the
-- client to another server.
loginWith :: ConnectSettings -> String -> String -> Socket -> IO (Either (T.Text, Word16) Connection)
loginWith cs host serverName sock = do
  let ps = csPacketSize cs
      useToken = case csAuthentication cs of
        AccessToken _ -> True
        _ -> False
      encReq = case csEncrypt cs of
        EncryptStrict -> 0x01
        EncryptMandatory -> 0x01
        EncryptOptional -> 0x00
        EncryptOff -> 0x02
      tlsParams strict
        | csTrustServerCertificate cs = return $ adjust strict $ clientParamsTrustServerCertificate serverName
        | otherwise = adjust strict <$> case csCAFile cs of
            Nothing -> clientParamsValidating serverName Nothing
            Just f -> clientParamsValidatingWithCA [f] serverName Nothing
      adjust strict = noSniForIpAddress . alpn strict
      -- RFC 6066: SNI is a host name, not an IP address
      noSniForIpAddress p
        | isIpAddress (fst $ TLS.clientServerIdentification p) = p { TLS.clientUseServerNameIndication = False }
        | otherwise = p
      alpn strict p
        | strict = p { TLS.clientHooks = (TLS.clientHooks p) { TLS.onSuggestALPN = return (Just [BC.pack "tds/8.0"]) } }
        | otherwise = p

  -- TDS 8.0: TLS first
  preStream <- if csEncrypt cs == EncryptStrict
               then do ctx <- tlsParams True >>= contextNewStrict sock
                       TLS.handshake ctx
                       return $ tlsStream sock ctx
               else return $ plainStream sock

  let preOpts = [ PLOVersion 8 0 341 0
                , PLOEncryption encReq
                , PLOInstopt "MSSQLServer"
                , PLOMars 0
                ] <> (if useToken then [PLOFedAuthRequired 0x01] else [])
  streamSend preStream $ Put.runPut $ putClientMessage ps $ CMPrelogin $ Prelogin preOpts
  Prelogin resOpts <- readMessageS preStream $ Get.runGetIncremental getServerMessage

  mode <- if csEncrypt cs == EncryptStrict
          then return Nothing -- already encrypted
          else do
            modeEnc <- case [ e | PLOEncryption e <- resOpts ] of
              e:_ -> return e
              [] -> throwIO $ ProtocolError "connect: PLOEncryption is necessary"
            m <- either (throwIO . ProtocolError) return $ negotiateEncryption encReq modeEnc
            when (csEncrypt cs == EncryptMandatory && m /= EncryptFull) $
              throwIO $ ProtocolError "connect: the server did not agree to encrypt the session"
            return $ Just m
  case [ m | PLOMars m <- resOpts ] of
    m:_ | m /= 0 -> throwIO $ ProtocolError "connect: Server reported unsupported mars mode"
    _ -> return ()

  -- LOGIN7
  hostname <- getHostName
  (user, pass, features) <- case csAuthentication cs of
    SqlPassword u p -> return (u, p, [])
    AccessToken getToken -> do
      token <- getToken
      let echo = [ v | PLOFedAuthRequired v <- resOpts ] == [0x01]
          nonce = listToMaybe [ n | PLONonceOpt n <- resOpts ]
      return (mempty, mempty, [FeatureExtFedAuth (FedAuthSecurityToken (T.encodeUtf16LE token) nonce) echo])
  let readOnly = csApplicationIntent cs == ReadOnly
      login7 = csLogin7 cs $
               defaultLogin7 { l7TdsVersion = csTdsVersion cs
                             , l7PacketSize = ps
                             , l7ClientProgVer = 1
                             , l7OptionFlags2 = 0x03 -- fLanguage | fODBC (ANSI defaults, TEXTSIZE unlimited, like SqlClient)
                             , l7TypeFlags = if readOnly then 0x20 else 0x00
                             , l7CltIntName = T.pack "mssql-simple"
                             , l7Language = T.pack $ csLanguage cs
                             , l7ClientHostName = T.pack hostname
                             , l7AppName = T.pack $ csApplicationName cs
                             , l7ServerName = T.pack host
                             , l7UserName = T.pack user
                             , l7Password = T.pack pass
                             , l7Database = T.pack $ csDatabase cs
                             , l7FeatureExt = features
                             }
      loginMsg = Put.runPut $ putClientMessage ps $ CMLogin7 login7
      readLoginResponse st = readMessageS st $ Get.runGetIncremental $ getServerTokenStreams (csTdsVersion cs)

  (st, tss) <- case mode of
    Nothing -> do -- strict
      streamSend preStream loginMsg
      tss <- readLoginResponse preStream
      return (preStream, tss)
    Just EncryptNone -> do
      let st = plainStream sock
      streamSend st loginMsg
      tss <- readLoginResponse st
      return (st, tss)
    Just EncryptLoginOnly -> do
      -- the legacy mode: the certificate is not validated
      ctx <- contextNewWith sock (adjust False $ clientParamsTrustServerCertificate serverName)
      TLS.handshake ctx
      TLS.sendData ctx loginMsg
      let st = plainStream sock
      tss <- readLoginResponse st
      return (st, tss)
    Just EncryptFull -> do
      ctx <- contextNewWith sock =<< tlsParams False
      TLS.handshake ctx
      let st = tlsStream sock ctx
      streamSend st loginMsg
      tss <- readLoginResponse st
      return (st, tss)

  let TokenStreams ts = tss
      loginAcks = [ v | TSLoginAck _ v _ _ <- ts ]
      routes = [ r | TSEnvChange 20 new _ <- ts, Just r <- [routingInfo new] ]
      packetSize = listToMaybe [ n | TSEnvChange 4 new _ <- ts, [(n,"")] <- [reads (T.unpack (T.decodeUtf16LE new))] ]
  case (loginAcks, routes) of
    (_, (port, server):_) -> do
      -- [MS-TDS 2.2.7.9] the server name may be followed by an instance name
      let server' = T.takeWhile (/= '\\') server
      return $ Left (server', port)
    (ver:_, _) -> do
      when (useToken && null [ () | TSFeatureExtAck acks <- ts, (0x02, _) <- acks ]) $
        throwIO $ ProtocolError "connect: the server did not acknowledge the access token (FEDAUTH)"
      let tmo = (* 1000000) <$> csCommandTimeout cs
      conn <- newConnection st (maybe ps id packetSize) ver tmo tss
      setMessageHandler conn (csOnMessage cs)
      return (Right conn)
    ([], _) -> case [ info | TSError info <- ts ] of
      info:_ -> throwIO $ AuthError info
      [] -> throwIO $ ProtocolError "connect: no LOGINACK in the login response"



-- $connectWith
-- 'connectWith' is the recommended way to connect. It encrypts the whole
-- session and validates the server certificate by default.
--
-- > let settings = defaultConnectSettings { csHost = "myserver.database.windows.net"
-- >                                       , csDatabase = "mydb"
-- >                                       , csAuthentication = SqlPassword "user" "password"
-- >                                       }
-- > bracket (connectWith settings) close $ \conn -> ...
--
-- With a Microsoft Entra ID access token (e.g. from a managed identity, see
-- the mssql-simple-entra package):
--
-- > settings { csAuthentication = AccessToken getToken }



-- $use
-- 'connect' and 'close' function could be used as follows.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- > module Main where
-- >
-- > import Network.Socket (withSocketsDo)
-- > import Control.Exception (bracket)
-- >
-- > import Database.MSSQLServer.Connection
-- > import Database.MSSQLServer.Query
-- >
-- > main :: IO ()
-- > main = do
-- >   let info = defaultConnectInfo { connectHost = "192.168.0.1"
-- >                                 , connectPort = "1433"
-- >                                 , connectDatabase = "some_database"
-- >                                 , connectUser = "some_user"
-- >                                 , connectPassword = "some_password"
-- >                                 }
-- >   withSocketsDo $
-- >     bracket (connect info) close $ \conn -> do
-- >     rs <- sql conn "SELECT 2 + 2" :: IO [Only Int]
-- >     print rs
