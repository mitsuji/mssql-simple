{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The connection against a scripted server ("FakeServer"): login,
-- encryption, redirects, requests, cancellation and broken connections.
module ConnectionSpec (spec, settingsFor, echoServer, serveRequests, echoTokens) where

import Test.Hspec

import Control.Concurrent (threadDelay, forkIO)
import Control.Concurrent.MVar
import Control.Exception (SomeException, try, throwIO, fromException)
import Control.Monad (forever, forM, when)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import Data.IORef
import Data.List (isInfixOf)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time (getCurrentTime, diffUTCTime)
import qualified Network.TLS as TLS
import System.Timeout (timeout)

import Database.Tds.Message
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query

import FakeServer


settingsFor :: Int -> ConnectSettings
settingsFor port = defaultConnectSettings
  { csHost = "127.0.0.1", csPort = port, csEncrypt = EncryptOff
  , csAuthentication = SqlPassword "user" "pass", csDatabase = "db", csApplicationName = "app"
  , csConnectTimeout = Just 5, csConnectRetryCount = 0, csConnectRetryInterval = 0 }

-- | Handle the requests of a logged in client.
serveRequests :: Peer -> (Msg -> IO ()) -> IO ()
serveRequests p h = forever (recvMsg p >>= h)

-- | One row with one nvarchar column.
echoTokens :: T.Text -> [LB.ByteString]
echoTokens t = [tokColMetaData [(nvarchar, "")], tokRow [(nvarchar, toRawBytes nvarchar t)], tokDone 0x10 0xc1 1]

-- | Log in and answer every SQL batch with one row: its text.
echoServer :: LoginOpts -> Peer -> IO ()
echoServer o p = do
  _ <- acceptLogin o p
  loginOk p
  serveRequests p $ \m -> when (msgType m == 0x01) $ sendTokens p (echoTokens (sqlText (msgBody m)))

query1 :: Connection -> T.Text -> IO T.Text
query1 conn q = do
  [Only t] <- sql conn q
  return t

intRow :: Int -> LB.ByteString
intRow i = tokRow [(int4, toRawBytes int4 i)]

-- | The exception of an action, or a failure.
exceptionOf :: IO a -> IO SomeException
exceptionOf act = try act >>= either return (const (expectationFailure "no exception" >> fail "no exception"))

protocolErrorWith :: String -> SomeException -> Expectation
protocolErrorWith s e = case fromException e of
  Just (ProtocolError msg) -> msg `shouldSatisfy` (s `isInfixOf`)
  Nothing -> expectationFailure $ "not a ProtocolError: " <> show e

authErrorNumber :: SomeException -> Maybe Int
authErrorNumber e = case fromException e of
  Just (AuthError (Info n _ _ _ _ _ _)) -> Just (fromIntegral n)
  Nothing -> Nothing

isTlsError :: SomeException -> Bool
isTlsError e = case fromException e of
  Just (_ :: TLS.TLSException) -> True
  Nothing -> False

tlsOpts :: IORef [Maybe String] -> IO LoginOpts
tlsOpts sni = do
  params <- serverParams sni
  return defaultLoginOpts { loEncryption = 0x01, loTls = Just params }

-- | Settings that validate the test certificate with the test CA.
validating :: Int -> ConnectSettings
validating port = (settingsFor port) { csHost = "localhost", csEncrypt = EncryptMandatory, csCAFile = Just "test/data/ca.pem" }

counting :: IORef Int -> (Peer -> IO ()) -> Peer -> IO ()
counting n script p = atomicModifyIORef' n (\x -> (x + 1, ())) >> script p


spec :: Spec
spec = do
  describe "login" $ do
    it "logs in and sends the settings in LOGIN7" $ do
      got <- newEmptyMVar
      let script p = do
            l7 <- acceptLogin defaultLoginOpts p
            putMVar got (login7Fields l7)
            loginOk p
            serveRequests p $ \m -> sendTokens p (echoTokens (sqlText (msgBody m)))
      withFakeServer script $ \port -> do
        conn <- connectWith (settingsFor port)
        connectionTdsVersion conn `shouldBe` 0x74000004
        query1 conn "SELECT 'x'" `shouldReturn` "SELECT 'x'"
        close conn
        f <- takeMVar got
        (lfUserName f, lfAppName f, lfDatabase f, lfServerName f, lfLibrary f) `shouldBe` ("user", "app", "db", "127.0.0.1", "mssql-simple")
        (lfTdsVersion f, lfPacketSize f) `shouldBe` (0x74000004, 4096)

    it "asks for read-only routing with ApplicationIntent ReadOnly" $ do
      got <- newEmptyMVar
      let script p = do
            l7 <- acceptLogin defaultLoginOpts p
            putMVar got (B.index l7 26) -- TypeFlags
            loginOk p
      withFakeServer script $ \port -> do
        connectWith (settingsFor port) { csApplicationIntent = ReadOnly } >>= close
        flags <- takeMVar got
        (flags `div` 0x20) `mod` 2 `shouldBe` 1

    it "reports a login error as AuthError without retrying" $ do
      n <- newIORef 0
      let script p = acceptLogin defaultLoginOpts p >> sendTokens p [tokError 18456 "Login failed for user 'user'.", tokDone 0x02 0 0]
      withFakeServer (counting n script) $ \port -> do
        e <- exceptionOf $ connectWith (settingsFor port) { csConnectRetryCount = 2 }
        authErrorNumber e `shouldBe` Just 18456
        isTransientError e `shouldBe` False
      readIORef n `shouldReturn` 1

    it "retries transient errors (Azure SQL)" $ do
      n <- newIORef 0
      let script p = do
            k <- readIORef n
            _ <- acceptLogin defaultLoginOpts p
            if k < 3 then sendTokens p [tokError 40613 "Database is not currently available.", tokDone 0x02 0 0]
                     else loginOk p
      withFakeServer (counting n script) $ \port -> do
        e <- exceptionOf $ connectWith (settingsFor port) { csConnectRetryCount = 1 }
        authErrorNumber e `shouldBe` Just 40613
        isTransientError e `shouldBe` True
        readIORef n `shouldReturn` 2
        connectWith (settingsFor port) { csConnectRetryCount = 1 } >>= close
        readIORef n `shouldReturn` 3

    it "fails without LOGINACK" $
      withFakeServer (\p -> acceptLogin defaultLoginOpts p >> sendTokens p [tokDone 0 0 0]) $ \port ->
        exceptionOf (connectWith (settingsFor port)) >>= protocolErrorWith "no LOGINACK"

    it "treats a connection closed during the login as transient" $ do
      n <- newIORef 0
      withFakeServer (counting n (\p -> acceptPrelogin defaultLoginOpts p >> closePeer p)) $ \port -> do
        e <- exceptionOf $ connectWith (settingsFor port) { csConnectRetryCount = 1 }
        isTransientError e `shouldBe` True
      readIORef n `shouldReturn` 2

    it "gives up after csConnectTimeout" $
      withFakeServer (\_ -> threadDelay 10000000) $ \port -> do
        t0 <- getCurrentTime
        e <- exceptionOf $ connectWith (settingsFor port) { csConnectTimeout = Just 1 }
        t1 <- getCurrentTime
        show e `shouldContain` "ConnectTimeout"
        isTransientError e `shouldBe` True
        diffUTCTime t1 t0 `shouldSatisfy` (< 3)

    it "rejects MARS" $
      withFakeServer (\p -> acceptLogin defaultLoginOpts { loMars = 1 } p >> loginOk p) $ \port ->
        exceptionOf (connectWith (settingsFor port)) >>= protocolErrorWith "mars"

    it "sends an access token (FEDAUTH) and requires its acknowledgment" $ do
      got <- newEmptyMVar
      ack <- newIORef True
      let script p = do
            l7 <- acceptLogin defaultLoginOpts { loFedAuthRequired = True } p
            putMVar got l7
            a <- readIORef ack
            sendTokens p ([tokLoginAck 0x74000004] <> [ tokFeatureExtAckFedAuth | a ] <> [tokDone 0 0 0])
          s port = (settingsFor port) { csAuthentication = AccessToken (return "token-123") }
      withFakeServer script $ \port -> do
        connectWith (s port) >>= close
        l7 <- takeMVar got
        TE.encodeUtf16LE "token-123" `B.isInfixOf` l7 `shouldBe` True
        lfUserName (login7Fields l7) `shouldBe` ""
        writeIORef ack False
        exceptionOf (connectWith (s port)) >>= protocolErrorWith "FEDAUTH"
        _ <- takeMVar got
        return ()

  describe "redirects" $ do
    it "follows a route to another server" $ do
      got <- newEmptyMVar
      withFakeServer (\p -> do { l7 <- acceptLogin defaultLoginOpts p; putMVar got (login7Fields l7); loginOk p
                               ; serveRequests p $ \_ -> sendTokens p (echoTokens "B") }) $ \portB ->
        withFakeServer (\p -> acceptLogin defaultLoginOpts p >> sendTokens p [tokRouting "127.0.0.1\\instance" portB, tokDone 0 0 0]) $ \portA -> do
          conn <- connectWith (settingsFor portA)
          query1 conn "SELECT 1" `shouldReturn` "B"
          close conn
          lfServerName <$> takeMVar got `shouldReturn` "127.0.0.1"

    it "stops after csMaxRedirects" $ do
      n <- newIORef 0
      portRef <- newIORef 0
      withFakeServer (counting n (\p -> acceptLogin defaultLoginOpts p >> readIORef portRef >>= \port -> sendTokens p [tokRouting "127.0.0.1" port, tokDone 0 0 0])) $ \port -> do
        writeIORef portRef port
        exceptionOf (connectWith (settingsFor port) { csMaxRedirects = 2 }) >>= protocolErrorWith "too many redirects"
        readIORef n `shouldReturn` 3
        writeIORef n 0
        exceptionOf (connectWith (settingsFor port) { csMaxRedirects = 0 }) >>= protocolErrorWith "too many redirects"
        readIORef n `shouldReturn` 1

  describe "encryption" $ do
    it "encrypts the whole session and validates the certificate" $ do
      sni <- newIORef []
      o <- tlsOpts sni
      withFakeServer (echoServer o) $ \port -> do
        conn <- connectWith (validating port)
        query1 conn "SELECT 1" `shouldReturn` "SELECT 1"
        query1 conn (T.replicate 3000 "x") `shouldReturn` T.replicate 3000 "x" -- several TLS records
        close conn
      readIORef sni `shouldReturn` [Just "localhost"]

    it "fails when the server does not support encryption (EncryptMandatory)" $
      withFakeServer (echoServer defaultLoginOpts) $ \port ->
        exceptionOf (connectWith (validating port)) >>= protocolErrorWith "does not support encryption"

    it "rejects a certificate from an unknown CA" $ do
      sni <- newIORef []
      o <- tlsOpts sni
      n <- newIORef 0
      withFakeServer (counting n (echoServer o)) $ \port -> do
        e <- exceptionOf $ connectWith (validating port) { csCAFile = Nothing, csConnectRetryCount = 2 }
        isTlsError e `shouldBe` True
        isTransientError e `shouldBe` False
      readIORef n `shouldReturn` 1

    it "rejects a certificate for another name (an IP address), without SNI" $ do
      sni <- newIORef []
      o <- tlsOpts sni
      withFakeServer (echoServer o) $ \port -> do
        e <- exceptionOf $ connectWith (validating port) { csHost = "127.0.0.1" }
        isTlsError e `shouldBe` True
      readIORef sni >>= (`shouldSatisfy` all (== Nothing))

    it "validates the name of csHostNameInCertificate and sends it as SNI" $ do
      sni <- newIORef []
      o <- tlsOpts sni
      withFakeServer (echoServer o) $ \port -> do
        conn <- connectWith (validating port) { csHost = "127.0.0.1", csHostNameInCertificate = Just "localhost" }
        query1 conn "SELECT 1" `shouldReturn` "SELECT 1"
        close conn
      readIORef sni `shouldReturn` [Just "localhost"]

    it "trusts any certificate with csTrustServerCertificate" $ do
      sni <- newIORef []
      o <- tlsOpts sni
      withFakeServer (echoServer o) $ \port -> do
        conn <- connectWith (validating port) { csHost = "127.0.0.1", csCAFile = Nothing, csTrustServerCertificate = True }
        query1 conn "SELECT 1" `shouldReturn` "SELECT 1"
        close conn

    it "checks the certificate against the new host after a redirect" $ do
      sni <- newIORef []
      o <- tlsOpts sni
      target <- newIORef ("localhost" :: T.Text)
      withFakeServer (echoServer o) $ \portB ->
        withFakeServer (\p -> acceptLogin o p >> readIORef target >>= \h -> sendTokens p [tokRouting h portB, tokDone 0 0 0]) $ \portA -> do
          let s = (validating portA) { csHost = "127.0.0.1", csHostNameInCertificate = Just "localhost" }
          conn <- connectWith s
          query1 conn "SELECT 1" `shouldReturn` "SELECT 1"
          close conn
          readIORef sni `shouldReturn` [Just "localhost", Just "localhost"]
          -- csHostNameInCertificate is for csHost only
          writeIORef target "127.0.0.1"
          e <- exceptionOf (connectWith s)
          isTlsError e `shouldBe` True

    it "encrypts only the login with EncryptOptional when the server does not require more" $ do
      sni <- newIORef []
      o <- tlsOpts sni
      withFakeServer (echoServer o { loEncryption = 0x00 }) $ \port -> do
        conn <- connectWith (settingsFor port) { csEncrypt = EncryptOptional }
        query1 conn "SELECT 1" `shouldReturn` "SELECT 1"
        close conn

    -- unlike Microsoft.Data.SqlClient (Encrypt=Optional), which then logs in unencrypted
    it "fails with EncryptOptional when the server does not support encryption" $
      withFakeServer (echoServer defaultLoginOpts) $ \port ->
        exceptionOf (connectWith (settingsFor port) { csEncrypt = EncryptOptional }) >>= protocolErrorWith "does not support encryption"

    it "does not encrypt with EncryptOff when the server does not support encryption" $
      withFakeServer (echoServer defaultLoginOpts) $ \port -> do
        conn <- connectWith (settingsFor port) { csEncrypt = EncryptOff }
        query1 conn "SELECT 1" `shouldReturn` "SELECT 1"
        close conn

    it "encrypts the session when the server requires it, even with EncryptOff" $ do
      sni <- newIORef []
      o <- tlsOpts sni
      withFakeServer (echoServer o { loEncryption = 0x03 }) $ \port -> do
        conn <- connectWith (validating port) { csEncrypt = EncryptOff }
        query1 conn "SELECT 1" `shouldReturn` "SELECT 1"
        close conn
      readIORef sni `shouldReturn` [Just "localhost"]

    it "uses TLS before PRELOGIN with EncryptStrict (TDS 8.0)" $ do
      sni <- newIORef []
      o <- tlsOpts sni
      withFakeServer (echoServer o { loStrict = True }) $ \port -> do
        conn <- connectWith (validating port) { csEncrypt = EncryptStrict }
        query1 conn "SELECT 1" `shouldReturn` "SELECT 1"
        close conn
      readIORef sni `shouldReturn` [Just "localhost"]

  describe "requests" $ do
    it "reads tokens split across packets" $ do
      let script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            serveRequests p $ \_ -> sendMsgChunked p 3 0x04 $ mconcat $
              [tokColMetaData [(int4, "a"), (nvarchar, "b")]] <> [ tokRow [(int4, toRawBytes int4 i), (nvarchar, toRawBytes nvarchar (T.pack (show i)))] | i <- [1 .. 300 :: Int] ] <> [tokDone 0x10 0xc1 300]
      withFakeServer script $ \port -> do
        conn <- connectWith (settingsFor port)
        rs <- sql conn "SELECT" :: IO [(Int, T.Text)]
        rs `shouldBe` [ (i, T.pack (show i)) | i <- [1 .. 300] ]
        n <- foldSql conn "SELECT" (0 :: Int) $ \acc (i :: Int, _ :: T.Text) -> return (acc + i)
        n `shouldBe` sum [1 .. 300]
        close conn

    it "passes INFO messages to the message handler" $ do
      msgs <- newIORef []
      let script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            serveRequests p $ \_ -> sendTokens p [tokInfo 5701 "Changed database context to 'db'.", tokDone 0 0 0]
      withFakeServer script $ \port -> do
        conn <- connectWith (settingsFor port) { csOnMessage = \(Info n _ _ m _ _ _) -> modifyIORef msgs ((n, m) :) }
        sql conn "USE db" :: IO ()
        close conn
      readIORef msgs `shouldReturn` [(5701, "Changed database context to 'db'.")]

    it "sends the transaction descriptor of the server" $ do
      descs <- newIORef []
      let script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            serveRequests p $ \m -> do
              modifyIORef descs (txDescriptor (msgBody m) :)
              sendTokens p ([ tokEnvBeginTran [1 .. 8] | sqlText (msgBody m) == "BEGIN TRANSACTION" ] <> [tokDone 0 0 0])
      withFakeServer script $ \port -> do
        conn <- connectWith (settingsFor port)
        sql conn "BEGIN TRANSACTION" :: IO ()
        sql conn "SELECT 1" :: IO ()
        close conn
      reverse <$> readIORef descs `shouldReturn` [replicate 8 0, [1 .. 8]]

    it "serializes requests of several threads" $ do
      let script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            serveRequests p $ \m -> threadDelay 20000 >> sendTokens p (echoTokens (sqlText (msgBody m)))
      withFakeServer script $ \port -> do
        conn <- connectWith (settingsFor port)
        vars <- forM [1 .. 10 :: Int] $ \i -> do
          v <- newEmptyMVar
          _ <- forkIO $ (try (query1 conn (T.pack (show i))) :: IO (Either SomeException T.Text)) >>= putMVar v
          return v
        rs <- mapM takeMVar vars
        [ r | Right r <- rs ] `shouldBe` map (T.pack . show) [1 .. 10 :: Int]
        close conn

  describe "cancellation" $ do
    it "cancels a request on a command timeout and keeps the connection usable" $ do
      attn <- newEmptyMVar
      let script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            serveRequests p $ \m -> case msgType m of
              0x06 -> putMVar attn () >> sendTokens p [tokDone doneAttn 0 0]
              _ | sqlText (msgBody m) == "slow" -> return () -- no answer
                | otherwise -> sendTokens p (echoTokens (sqlText (msgBody m)))
      withFakeServer script $ \port -> do
        conn <- connectWith (settingsFor port) { csCommandTimeout = Just 1 }
        e <- exceptionOf (query1 conn "slow")
        show e `shouldContain` "ResponseTimeout"
        takeMVar attn
        query1 conn "fast" `shouldReturn` "fast"
        isBroken conn `shouldReturn` False
        close conn

    it "discards the rest of a response after the acknowledgment" $ do
      let script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            serveRequests p $ \m -> case msgType m of
              -- the response goes on before the acknowledgment
              0x06 -> sendTokens p [tokDone doneAttn 0 0]
              _ | sqlText (msgBody m) == "rows" -> sendPartial p 100 0x04 (mconcat ([tokColMetaData [(int4, "a")]] <> map intRow [1 .. 50]))
                                                  >> threadDelay 200000
                                                  >> sendMsgChunked p 100 0x04 (mconcat (map intRow [51 .. 100] <> [tokDone 0x10 0xc1 100]))
                | otherwise -> sendTokens p (echoTokens (sqlText (msgBody m)))
      withFakeServer script $ \port -> do
        conn <- connectWith (settingsFor port)
        r <- try $ foldSql conn "rows" (0 :: Int) $ \acc (Only (i :: Int)) -> if i == 3 then throwIO (userError "stop") else return (acc + i)
        either (\(e :: IOError) -> show e) show r `shouldContain` "stop"
        query1 conn "next" `shouldReturn` "next"
        isBroken conn `shouldReturn` False
        close conn

    it "marks the connection broken when the ATTENTION is not acknowledged" $ do
      let script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            serveRequests p $ \_ -> return () -- never answers
      withFakeServer script $ \port -> do
        conn <- connectWith (settingsFor port) { csCommandTimeout = Just 1 }
        _ <- exceptionOf (query1 conn "slow")
        r <- timeout 15000000 $ let wait = isBroken conn >>= \b -> if b then return () else threadDelay 200000 >> wait in wait
        r `shouldBe` Just ()
        exceptionOf (query1 conn "next") >>= protocolErrorWith "broken"

  describe "bulk load" $ do
    -- SELECT TOP 0 (the column types), INSERT BULK, then the data (0x07)
    let bulkServer recv onInsert onData p = do
          _ <- acceptLogin defaultLoginOpts p
          loginOk p
          serveRequests p $ \m -> do
            modifyIORef recv (msgType m :)
            case msgType m of
              0x06 -> sendTokens p [tokDone doneAttn 0 0]
              0x07 -> onData m
              _ | "SELECT TOP 0" `T.isPrefixOf` sqlText (msgBody m) -> sendTokens p [tokColMetaData [(int4, "a")], tokDone 0x10 0xc1 0]
                | "INSERT BULK" `T.isPrefixOf` sqlText (msgBody m) -> onInsert
                | otherwise -> sendTokens p (echoTokens (sqlText (msgBody m)))
        rows = [ Only i | i <- [1 .. 3 :: Int] ]
    it "sends INSERT BULK and then the data, and returns the row count" $ do
      recv <- newIORef []
      body <- newEmptyMVar
      withFakeServer (\p -> bulkServer recv (sendTokens p [tokDone 0 0 0]) (\m -> putMVar body (msgBody m) >> sendTokens p [tokDone 0x10 0 3]) p) $ \port -> do
        conn <- connectWith (settingsFor port)
        bulkInsert conn "t" ["a"] rows `shouldReturn` 3
        b <- takeMVar body
        B.take 1 b `shouldBe` B.pack [0x81]
        B.length (B.filter (== 0xd1) b) `shouldSatisfy` (>= 3)
        query1 conn "next" `shouldReturn` "next"
        close conn
      reverse <$> readIORef recv `shouldReturn` [0x01, 0x01, 0x07, 0x01]

    it "does not send the data when INSERT BULK fails" $ do
      recv <- newIORef []
      withFakeServer (\p -> bulkServer recv (sendTokens p [tokError 4022 "no bulk", tokDone 0x02 0 0]) (\_ -> sendTokens p [tokDone 0 0 0]) p) $ \port -> do
        conn <- connectWith (settingsFor port)
        e <- exceptionOf (bulkInsert conn "t" ["a"] rows)
        show e `shouldContain` "4022"
        query1 conn "next" `shouldReturn` "next"
        isBroken conn `shouldReturn` False
        close conn
      reverse <$> readIORef recv `shouldReturn` [0x01, 0x01, 0x01]

    it "cancels on a command timeout while waiting for the response to the data" $ do
      recv <- newIORef []
      withFakeServer (\p -> bulkServer recv (sendTokens p [tokDone 0 0 0]) (\_ -> return ()) p) $ \port -> do
        conn <- connectWith (settingsFor port) { csCommandTimeout = Just 1 }
        e <- exceptionOf (bulkInsert conn "t" ["a"] rows)
        show e `shouldContain` "ResponseTimeout"
        query1 conn "next" `shouldReturn` "next"
        isBroken conn `shouldReturn` False
        close conn
      reverse <$> readIORef recv `shouldReturn` [0x01, 0x01, 0x07, 0x06, 0x01]

    it "does not send the data when cancelled while waiting for INSERT BULK" $ do
      recv <- newIORef []
      withFakeServer (\p -> bulkServer recv (return ()) (\_ -> sendTokens p [tokDone 0 0 0]) p) $ \port -> do
        conn <- connectWith (settingsFor port) { csCommandTimeout = Just 1 }
        e <- exceptionOf (bulkInsert conn "t" ["a"] rows)
        show e `shouldContain` "ResponseTimeout"
        query1 conn "next" `shouldReturn` "next"
        isBroken conn `shouldReturn` False
        close conn
      reverse <$> readIORef recv `shouldReturn` [0x01, 0x01, 0x06, 0x01]

    it "is cancelled by an asynchronous exception (System.Timeout.timeout)" $ do
      recv <- newIORef []
      withFakeServer (\p -> bulkServer recv (sendTokens p [tokDone 0 0 0]) (\_ -> return ()) p) $ \port -> do
        conn <- connectWith (settingsFor port)
        timeout 500000 (bulkInsert conn "t" ["a"] rows) `shouldReturn` Nothing
        query1 conn "next" `shouldReturn` "next"
        isBroken conn `shouldReturn` False
        close conn
      reverse <$> readIORef recv `shouldReturn` [0x01, 0x01, 0x07, 0x06, 0x01]

  describe "broken connections" $ do
    it "raises ProtocolError when the server closes the connection in a response" $ do
      let script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            _ <- recvMsg p
            sendPartial p 100 0x04 (mconcat [tokColMetaData [(int4, "a")], intRow 1])
            closePeer p
      withFakeServer script $ \port -> do
        conn <- connectWith (settingsFor port)
        e <- exceptionOf (sql conn "SELECT" :: IO [Only Int])
        protocolErrorWith "closed" e
        isBroken conn `shouldReturn` True
        exceptionOf (sql conn "SELECT" :: IO ()) >>= protocolErrorWith "broken"

    it "raises ProtocolError for an undecodable token" $ do
      let script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            _ <- recvMsg p
            sendMsg p 0x04 (LB.pack [0x01, 0x02, 0x03])
      withFakeServer script $ \port -> do
        conn <- connectWith (settingsFor port)
        exceptionOf (sql conn "SELECT" :: IO ()) >>= protocolErrorWith "decode"
        isBroken conn `shouldReturn` True

    it "closes the socket" $ do
      closed <- newEmptyMVar
      let script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            r <- try (recvMsg p)
            putMVar closed (either (\(_ :: SomeException) -> True) (const False) r)
      withFakeServer script $ \port -> do
        connectWith (settingsFor port) >>= close
        takeMVar closed `shouldReturn` True
