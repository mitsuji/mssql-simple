{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
-- | Integration tests against a real SQL Server.
--
-- Skipped unless MSSQL_HOST is set. Other variables:
--   MSSQL_PORT (1433), MSSQL_USER (sa), MSSQL_PASSWORD, MSSQL_DATABASE (master)
--   MSSQL_CA_FILE: CA (PEM) that issued the server certificate; enables the certificate validation tests
module Main (main) where

import Test.Hspec

import Control.Exception (ErrorCall(..), throwIO, try, SomeException)
import Control.Monad (forM, forM_)
import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Data.Fixed (Fixed(..))
import Data.Maybe (fromMaybe)
import qualified Data.ByteString as B
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Data.Time (UTCTime(..), Day, TimeOfDay(..), LocalTime(..), ZonedTime, fromGregorian, secondsToDiffTime)
import qualified Data.UUID.Types as UUID
import System.Environment (lookupEnv)
import System.Exit (exitSuccess)
import System.Timeout (timeout)
import Data.Time (getCurrentTime, diffUTCTime)

import Database.Tds.Message
import Database.Tds.Primitives.Fixed
import qualified Network.Socket as Socket
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query
import GHC.Generics (Generic)
import Data.IORef (newIORef, modifyIORef, readIORef)
import Data.Int (Int32, Int64)
import Data.Fixed (E0, E2, E3)
import Data.Time (ZonedTime(..), TimeZone(..), zonedTimeToUTC)


main :: IO ()
main = do
  mhost <- lookupEnv "MSSQL_HOST"
  case mhost of
    Nothing -> putStrLn "MSSQL_HOST is not set; skipping integration tests" >> exitSuccess
    Just host -> do
      port <- fromMaybe "1433" <$> lookupEnv "MSSQL_PORT"
      user <- fromMaybe "sa" <$> lookupEnv "MSSQL_USER"
      pass <- fromMaybe "" <$> lookupEnv "MSSQL_PASSWORD"
      db   <- fromMaybe "master" <$> lookupEnv "MSSQL_DATABASE"
      let info = defaultConnectInfo { connectHost = host
                                    , connectPort = port
                                    , connectUser = user
                                    , connectPassword = pass
                                    , connectDatabase = db
                                    }
      caFile <- lookupEnv "MSSQL_CA_FILE"
      let settings = (fromConnectInfo info) { csTrustServerCertificate = True }
      hspec $ do
        describe "connect (TDS 7.1, legacy)" $ do
          spec (connect info) info
          describe "query API" $ querySpec71 (connect info)
          describe "bulk load" $ bulkSpec71 (connect info)
        describe "connectWith (TDS 7.4)" $ do
          spec (connectWith settings) info
          spec74 settings
          describe "query API" $ querySpec (connectWith settings)
          describe "bulk load" $ bulkSpec (connectWith settings)
          describe "certificate validation" $ certSpec settings caFile


withConnIO :: IO Connection -> (Connection -> IO a) -> IO a
withConnIO open act = do
  conn <- open
  r <- act conn
  close conn
  return r

withConn :: ConnectInfo -> (Connection -> IO a) -> IO a
withConn info = withConnIO (connect info)

spec :: IO Connection -> ConnectInfo -> Spec
spec open info = do
  describe "connect" $ do
    it "logs in with the login packet encrypted (TLS 1.2)" $
      withConn info $ \conn -> do
        rs <- sql conn "SELECT 2 + 2" :: IO [Only Int]
        map fromOnly rs `shouldBe` [4]
    it "logs in without encryption" $ do
      r <- try $ withConn info { connectEncryption = 0x02 } $ \conn ->
             sql conn "SELECT 1" :: IO [Only Int]
      case r of
        Right rs -> map fromOnly rs `shouldBe` [1]
        -- a server that forces encryption refuses ENCRYPT_NOT_SUP
        Left e -> pendingWith ("server refused an unencrypted login: " <> show (e :: SomeException))
    it "encrypts the whole session when asked (ENCRYPT_ON)" $
      withConn info { connectEncryption = 0x01 } $ \conn -> do
        rs <- sql conn "SELECT encrypt_option FROM sys.dm_exec_connections WHERE session_id = @@SPID" :: IO [Only T.Text]
        map fromOnly rs `shouldBe` ["TRUE"]
        many <- sql conn "SELECT TOP 5000 REPLICATE(N'x', 100) FROM sys.all_objects a CROSS JOIN sys.all_objects b" :: IO [Only T.Text]
        length many `shouldBe` 5000
    it "reports a wrong password as AuthError" $ do
      r <- try $ connect info { connectPassword = "wrong password" }
      case r of
        Left (AuthError _) -> return ()
        Right _ -> expectationFailure "connected with a wrong password"

  describe "sql" $ do
    it "reads basic types" $ withConnIO open $ \conn -> do
      [(b,i1,i2,i4,i8)] <- sql conn "SELECT CAST(1 AS bit), CAST(255 AS tinyint), CAST(-32768 AS smallint), CAST(-2147483648 AS int), CAST(-9223372036854775808 AS bigint)"
                           :: IO [(Bool,Int,Int,Int,Integer)]
      (b,i1,i2,i4,i8) `shouldBe` (True,255,-32768,-2147483648,-9223372036854775808)

    it "reads money whose low word has the top bit set" $ withConnIO open $ \conn -> do
      [Only (Money (MkFixed m))] <- sql conn "SELECT CAST(214748.3648 AS money)" :: IO [Only Money]
      m `shouldBe` 2147483648

    it "reads NULL as Nothing" $ withConnIO open $ \conn -> do
      rs <- sql conn "SELECT CAST(NULL AS int), CAST(NULL AS nvarchar(10))" :: IO [(Maybe Int, Maybe T.Text)]
      rs `shouldBe` [(Nothing, Nothing)]

    it "reads nvarchar including surrogate pairs" $ withConnIO open $ \conn -> do
      rs <- sql conn "SELECT N'\x20BB7\x91CE\x5BB6'" :: IO [Only T.Text]
      map fromOnly rs `shouldBe` ["\x20BB7\x91CE\x5BB6"]

    it "reads columns by name (fieldNamed, genericFromRowByName)" $ withConnIO open $ \conn -> do
      rs <- query_ conn "SELECT 1 AS id, N'a' AS name, 2 AS extra UNION ALL SELECT 2, N'b', 3 ORDER BY id"
      rs `shouldBe` [NamedCustomer "a" 1, NamedCustomer "b" 2]
      rs' <- query_ conn "SELECT 1 AS id, 9 AS extra"
      rs' `shouldBe` [Mixed 9 1]
    it "reads unnamed and non-ASCII columns, and a missing name throws" $ withConnIO open $ \conn -> do
      rs <- query_ conn "SELECT COUNT(*), 7 AS [\x6570\x91CF] FROM (VALUES (1), (2)) AS t(x)"
      rs `shouldBe` [Unnamed 2 7]
      r <- try (query_ conn "SELECT 1 AS id, N'a' AS nm" :: IO [NamedCustomer])
      case r of
        Left e -> (convColumn e, convColumnName e, convMessage e) `shouldBe` (0, "Name", "no such column")
        Right v -> expectationFailure ("expected ConversionError, got " ++ show v)
    it "reads varchar, char and text as Text, in the code page of the collation" $ withConnIO open $ \conn -> do
      rs <- sql conn (T.concat
              [ "SELECT CAST(N'\x65E5\x672C\x8A9E' COLLATE Japanese_CI_AS AS varchar(20))"
              , ", CAST(N'caf\xe9 \x20AC' COLLATE SQL_Latin1_General_CP1_CI_AS AS varchar(20))"
              , ", CAST(N'\x0416' COLLATE Cyrillic_General_CI_AS AS char(3))"
              , ", CAST(REPLICATE(CAST(N'\x3042' COLLATE Japanese_CI_AS AS varchar(max)), 1500) AS varchar(max))" -- under TEXTSIZE (4096 bytes) of connect
              , ", CAST(CAST(N'\x30C6\x30AD\x30B9\x30C8' COLLATE Japanese_CI_AS AS varchar(20)) AS text)"
              , ", CAST(NULL AS varchar(10))" ]) :: IO [(T.Text, T.Text, String, LT.Text, T.Text, Maybe T.Text)]
      rs `shouldBe` [("\x65E5\x672C\x8A9E", "caf\xe9 \x20AC", "\x0416  ", LT.replicate 1500 "\x3042", "\x30C6\x30AD\x30B9\x30C8", Nothing)]

    it "reads a column whose name is longer than 127 characters" $ withConnIO open $ \conn -> do
      let name = T.replicate 128 "c"
      rs <- sql conn ("SELECT 1 AS " <> name) :: IO [Only Int]
      map fromOnly rs `shouldBe` [1]

    it "reads datetime" $ withConnIO open $ \conn -> do
      rs <- sql conn "SELECT CAST('2024-02-29T12:34:56.500' AS datetime)" :: IO [Only UTCTime]
      map fromOnly rs `shouldBe` [UTCTime (fromGregorian 2024 2 29) (secondsToDiffTime 45296 + 0.5)]

    it "reads uniqueidentifier" $ withConnIO open $ \conn -> do
      rs <- sql conn "SELECT CAST('6F9619FF-8B86-D011-B42D-00C04FC964FF' AS uniqueidentifier)" :: IO [Only UUID.UUID]
      map fromOnly rs `shouldBe` [read "6f9619ff-8b86-d011-b42d-00c04fc964ff"]

    it "sends a request larger than one packet" $ withConnIO open $ \conn -> do
      rs <- sql conn ("SELECT LEN('" <> T.replicate 20000 "x" <> "')") :: IO [Only Int]
      map fromOnly rs `shouldBe` [20000]

    it "reads text / ntext / image columns" $ withConnIO open $ \conn -> do
      sql conn "IF OBJECT_ID('tempdb..#lob') IS NOT NULL DROP TABLE #lob; CREATE TABLE #lob (t text, n ntext, i image, z ntext NULL); INSERT INTO #lob VALUES ('abc', N'\x3042', 0x0102, NULL)" :: IO ()
      rs <- sql conn "SELECT t, n, i, z FROM #lob" :: IO [(B.ByteString, T.Text, B.ByteString, Maybe T.Text)]
      rs `shouldBe` [("abc", "\x3042", B.pack [1,2], Nothing)]

    it "reads many rows" $ withConnIO open $ \conn -> do
      rs <- sql conn "SELECT TOP 20000 ROW_NUMBER() OVER (ORDER BY (SELECT NULL)) FROM sys.all_objects a CROSS JOIN sys.all_objects b" :: IO [Only Integer]
      length rs `shouldBe` 20000

    it "reads multiple result sets" $ withConnIO open $ \conn -> do
      (a, b) <- sql conn "SELECT 1; SELECT N'x', 2" :: IO ([Only Int], [(T.Text, Int)])
      (map fromOnly a, b) `shouldBe` ([1], [("x", 2)])

    it "throws QueryError on an SQL error" $ withConnIO open $ \conn -> do
      r <- try (sql conn "SELECT * FROM no_such_table" :: IO ())
      case r of
        Left (QueryError (Info n _ _ _ _ _ _)) -> n `shouldBe` 208
        Right _ -> expectationFailure "no error"

    it "throws QueryError for an error followed by another statement" $ withConnIO open $ \conn -> do
      r <- try (sql conn "RAISERROR('x', 16, 1); SELECT 2" :: IO ((), [Only Int]))
      case r of
        Left (QueryError (Info n _ _ _ _ _ _)) -> n `shouldBe` 50000
        Right _ -> expectationFailure "no error"
      rs <- sql conn "SELECT 3" :: IO [Only Int]
      map fromOnly rs `shouldBe` [3]

    it "keeps the connection usable after an SQL error" $ withConnIO open $ \conn -> do
      _ <- try (sql conn "SELECT 1/0" :: IO [Only Int]) :: IO (Either QueryError [Only Int])
      rs <- sql conn "SELECT 3" :: IO [Only Int]
      map fromOnly rs `shouldBe` [3]

  describe "Connection" $ do
    it "passes INFO messages to the message handler" $ withConnIO open $ \conn -> do
      v <- newEmptyMVar
      setMessageHandler conn (putMVar v)
      sql conn "PRINT 'hello'" :: IO ()
      Info _ _ _ msg _ _ _ <- takeMVar v
      msg `shouldBe` "hello"
    it "serializes requests from several threads" $ withConnIO open $ \conn -> do
      vars <- forM [1..8 :: Int] $ \i -> do
        v <- newEmptyMVar
        _ <- forkIO $ (try (forM [1..20 :: Int] $ \j ->
                 sql conn (T.pack ("SELECT " <> show (i * 1000 + j))) :: IO [Only Int])) >>= putMVar v
        return (i, v)
      forM_ vars $ \(i, v) -> do
        r <- takeMVar v
        case r of
          Left e -> expectationFailure (show (e :: SomeException))
          Right rss -> map (map fromOnly) rss `shouldBe` [ [i * 1000 + j] | j <- [1..20] ]

  describe "rpc" $ do
    it "sends decimal parameters with the right scale" $ withConnIO open $ \conn -> do
      forM_ [ ("1.234", decimalVal "@p" 10 (Right (MkFixed 1234 :: Fixed3)))
            ] $ \(expected, p) -> do
        r <- rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT CAST(@p AS nvarchar(40))")
                                               , nvarcharVal "" (Just "@p decimal(10,3)")
                                               , p ))
        case r of
          RpcResponse _ () [Only (t :: T.Text)] -> t `shouldBe` expected
          RpcResponseError e -> expectationFailure (show e)

    it "sends nvarchar parameters containing surrogate pairs" $ withConnIO open $ \conn -> do
      let s = "a\x20BB7z" :: T.Text
      r <- rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT @s, DATALENGTH(@s)")
                                             , nvarcharVal "" (Just "@s nvarchar(10)")
                                             , nvarcharVal "@s" (Just s) ))
      case r of
        -- 'a' (2 bytes) + a surrogate pair (4 bytes) + 'z' (2 bytes)
        RpcResponse _ () [(t :: T.Text, n :: Int)] -> (t, n) `shouldBe` (s, 8)
        RpcResponseError e -> expectationFailure (show e)

    it "sends money parameters" $ withConnIO open $ \conn -> do
      r <- rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT CAST(@m AS nvarchar(40))")
                                             , nvarcharVal "" (Just "@m money")
                                             , moneyVal "@m" (Just (Money (MkFixed 2147483648))) ))
      case r of
        RpcResponse _ () [Only (t :: T.Text)] -> t `shouldBe` "214748.36"
        RpcResponseError e -> expectationFailure (show e)

    it "returns RpcResponseError for a failed RPC followed by another" $ withConnIO open $ \conn -> do
      r <- rpc conn ( RpcQuery ("no_such_proc" :: T.Text) ()
                    , RpcQuery SP_ExecuteSql (nvarcharVal "" (Just "SELECT 1")) )
             :: IO (RpcResponse () (), RpcResponse () [Only Int])
      case r of
        (RpcResponseError (Info n _ _ _ _ _ _), RpcResponse _ () [Only (i :: Int)]) -> (n, i) `shouldBe` (2812, 1)
        (RpcResponse{}, _) -> expectationFailure "no error"
        (_, RpcResponseError e) -> expectationFailure (show e)
        _ -> expectationFailure "unexpected rows"

    it "keeps the connection usable after a parameter is rejected" $ withConnIO open $ \conn -> do
      -- the rejected value comes after more than a packet of valid data
      r <- try (rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT 1")
                                                 , nvarcharVal "" (Just "@a nvarchar(4000), @b nvarchar(4000)")
                                                 , nvarcharVal "@a" (Just (T.replicate 3000 "x"))
                                                 , nvarcharVal "@b" (Just (T.replicate 5000 "x")) )) :: IO (RpcResponse () ()))
      case r of
        Left (ErrorCall _) -> return ()
        Right _ -> expectationFailure "the parameter was accepted"
      rs <- sql conn "SELECT 1" :: IO [Only Int]
      map fromOnly rs `shouldBe` [1]

  describe "cancellation (ATTENTION)" $ do
    it "cancels a query interrupted by System.Timeout.timeout" $ withConnIO open $ \conn -> do
      t0 <- getCurrentTime
      r <- timeout 1000000 (sql conn "WAITFOR DELAY '00:00:05'; SELECT 1" :: IO [Only Int])
      t1 <- getCurrentTime
      fmap (map fromOnly) r `shouldBe` Nothing
      diffUTCTime t1 t0 `shouldSatisfy` (< 3)
      rs <- sql conn "SELECT 2" :: IO [Only Int]
      map fromOnly rs `shouldBe` [2]
      isBroken conn `shouldReturn` False
    it "cancels a query in the middle of a large result" $ withConnIO open $ \conn -> do
      r <- timeout 200000 (sql conn "SELECT TOP 3000000 a.object_id, REPLICATE('x', 100) FROM sys.all_objects a CROSS JOIN sys.all_objects b" :: IO [(Int, T.Text)])
      case r of
        Nothing -> return ()
        Just rows -> length rows `shouldSatisfy` (> 0) -- finished before the timeout: nothing to cancel
      rs <- sql conn "SELECT 3" :: IO [Only Int]
      map fromOnly rs `shouldBe` [3]
    it "keeps working after many cancellations" $ withConnIO open $ \conn -> do
      forM_ [1 :: Int .. 10] $ \i -> do
        _ <- timeout (50000 * i) (sql conn "WAITFOR DELAY '00:00:01'; SELECT 1" :: IO [Only Int])
        rs <- sql conn ("SELECT " <> T.pack (show i)) :: IO [Only Int]
        map fromOnly rs `shouldBe` [i]
    it "serializes a request issued while a cancelled one is drained" $ withConnIO open $ \conn -> do
      _ <- timeout 300000 (sql conn "WAITFOR DELAY '00:00:02'; SELECT 1" :: IO [Only Int])
      rs <- sql conn "SELECT @@TRANCOUNT" :: IO [Only Int]
      map fromOnly rs `shouldBe` [0]

  describe "streaming (foldSql / foldRpc)" $ do
    let bigQuery n = "SELECT TOP " <> T.pack (show (n :: Int)) <> " CAST(ROW_NUMBER() OVER (ORDER BY (SELECT NULL)) AS int), REPLICATE(N'x', 50) FROM sys.all_objects a CROSS JOIN sys.all_objects b"
    it "folds over a large result" $ withConnIO open $ \conn -> do
      let n = 300000
      (cnt, total) <- foldSql conn (bigQuery n) (0 :: Int, 0 :: Integer) $ \(c, t) (i, s) ->
        return (c + 1, t + fromIntegral (i :: Int) + fromIntegral (T.length (s :: T.Text)) - 50)
      cnt `shouldBe` n
      total `shouldBe` fromIntegral n * fromIntegral (n + 1) `div` 2
    it "folds over several result sets" $ withConnIO open $ \conn -> do
      xs <- foldSql conn "SELECT 1; SELECT 2 UNION ALL SELECT 3" [] $ \acc (Only i) -> return ((i :: Int) : acc)
      reverse xs `shouldBe` [1, 2, 3]
    it "stops early when the folding function throws, keeping the connection usable" $ withConnIO open $ \conn -> do
      r <- try $ foldSql conn (bigQuery 300000) (0 :: Int) $ \c (_ :: Int, _ :: T.Text) ->
        if c >= 1000 then throwIO (ErrorCall "enough") else return (c + 1)
      case r of
        Left (ErrorCall m) -> m `shouldBe` "enough"
        Right _ -> expectationFailure "no exception"
      rs <- sql conn "SELECT 4" :: IO [Only Int]
      map fromOnly rs `shouldBe` [4]
      isBroken conn `shouldReturn` False
    it "throws QueryError after the rows before the error" $ withConnIO open $ \conn -> do
      cnt <- newEmptyMVar
      r <- try $ foldSql conn "SELECT 1 UNION ALL SELECT 2; SELECT * FROM no_such_table" (0 :: Int) $ \c (Only (_ :: Int)) -> return (c + 1)
      case r of
        Left (QueryError _) -> putMVar cnt ()
        Right _ -> expectationFailure "no QueryError"
      takeMVar cnt
      rs <- sql conn "SELECT 5" :: IO [Only Int]
      map fromOnly rs `shouldBe` [5]
    it "folds over the rows of a parameterized RPC" $ withConnIO open $ \conn -> do
      xs <- foldRpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT TOP (@n) CAST(ROW_NUMBER() OVER (ORDER BY (SELECT NULL)) AS int) FROM sys.all_objects")
                                                , nvarcharVal "" (Just "@n int")
                                                , intVal "@n" (Just (5 :: Int)) )) [] $ \acc (Only i) -> return ((i :: Int) : acc)
      reverse xs `shouldBe` [1 .. 5]

  describe "withTransaction" $ do
    it "rolls back when the action throws" $ withConnIO open $ \conn -> do
      sql conn "IF OBJECT_ID('tempdb..#t') IS NOT NULL DROP TABLE #t; CREATE TABLE #t (x int)" :: IO ()
      r <- try $ withTransaction conn $ do
        sql conn "INSERT INTO #t VALUES (1)" :: IO ()
        throwIO (ErrorCall "boom")
      case r of
        Left (ErrorCall _) -> return ()
        Right () -> expectationFailure "no exception"
      rs <- sql conn "SELECT COUNT(*) FROM #t" :: IO [Only Int]
      map fromOnly rs `shouldBe` [0]
    it "commits when the action succeeds" $ withConnIO open $ \conn -> do
      sql conn "IF OBJECT_ID('tempdb..#u') IS NOT NULL DROP TABLE #u; CREATE TABLE #u (x int)" :: IO ()
      withTransaction conn (sql conn "INSERT INTO #u VALUES (1)" :: IO ())
      rs <- sql conn "SELECT COUNT(*) FROM #u" :: IO [Only Int]
      map fromOnly rs `shouldBe` [1]

  describe "varbinary" $
    it "round-trips binary data through a parameter" $ withConnIO open $ \conn -> do
      let bs = B.pack [0..255]
      r <- rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT @b")
                                             , nvarcharVal "" (Just "@b varbinary(300)")
                                             , varbinaryVal "@b" (Just bs) ))
      case r of
        RpcResponse _ () [Only (b :: B.ByteString)] -> b `shouldBe` bs
        RpcResponseError e -> expectationFailure (show e)


spec74 :: ConnectSettings -> Spec
spec74 settings = do
  let open = connectWith settings
  describe "connectWith" $ do
    it "negotiates TDS 7.4 and encrypts the session" $ withConnIO open $ \conn -> do
      connectionTdsVersion conn `shouldBe` tdsVersion74
      rs <- sql conn "SELECT encrypt_option FROM sys.dm_exec_connections WHERE session_id = @@SPID" :: IO [Only T.Text]
      map fromOnly rs `shouldBe` ["TRUE"]
    it "validates the server certificate by default" $ do
      r <- try $ connectWith settings { csTrustServerCertificate = False }
      case r of
        Left (_ :: SomeException) -> return ()
        Right conn -> close conn >> pendingWith "the server certificate is trusted by this machine"
    it "reports a wrong password as AuthError" $ do
      r <- try $ connectWith settings { csAuthentication = SqlPassword "sa" "wrong password" }
      case r of
        Left (AuthError _) -> return ()
        Right _ -> expectationFailure "connected with a wrong password"
    it "connects with TDS 8.0 strict encryption" $ do
      r <- try $ connectWith settings { csEncrypt = EncryptStrict }
      case r of
        Right conn -> do
          rs <- sql conn "SELECT 1" :: IO [Only Int]
          close conn
          map fromOnly rs `shouldBe` [1]
        Left e -> pendingWith ("strict encryption is not available: " <> show (e :: SomeException))
    it "cancels a query on the command timeout and keeps the connection usable" $ do
      conn <- connectWith settings { csCommandTimeout = Just 1 }
      t0 <- getCurrentTime
      r <- try (sql conn "WAITFOR DELAY '00:00:05'" :: IO ())
      t1 <- getCurrentTime
      case r of
        Left ResponseTimeout -> return ()
        Right () -> expectationFailure "no timeout"
      diffUTCTime t1 t0 `shouldSatisfy` (< 3)
      isBroken conn `shouldReturn` False
      rs <- sql conn "SELECT 42" :: IO [Only Int]
      map fromOnly rs `shouldBe` [42]
      close conn

  describe "TDS 7.3 / 7.4 data types" $ do
    it "reads date, time, datetime2 and datetimeoffset" $ withConnIO open $ \conn -> do
      [(d, t, dt2, dto)] <- sql conn "SELECT CAST('2024-02-29' AS date), CAST('12:34:56.1234567' AS time(7)), CAST('2024-02-29T12:34:56.1234567' AS datetime2(7)), CAST('2024-02-29T12:34:56.123+09:00' AS datetimeoffset(3))"
                            :: IO [(Day, TimeOfDay, LocalTime, ZonedTime)]
      d `shouldBe` fromGregorian 2024 2 29
      t `shouldBe` TimeOfDay 12 34 56.1234567
      dt2 `shouldBe` LocalTime (fromGregorian 2024 2 29) (TimeOfDay 12 34 56.1234567)
      show dto `shouldBe` "2024-02-29 12:34:56.123 +0900"
    it "reads NULL dates" $ withConnIO open $ \conn -> do
      rs <- sql conn "SELECT CAST(NULL AS date), CAST(NULL AS datetime2)" :: IO [(Maybe Day, Maybe LocalTime)]
      rs `shouldBe` [(Nothing, Nothing)]
    it "reads nvarchar(max) / varbinary(max) larger than a packet" $ withConnIO open $ \conn -> do
      [(t, b)] <- sql conn "SELECT REPLICATE(CAST(N'\x3042' AS nvarchar(max)), 100000), CAST(REPLICATE(CAST('x' AS varchar(max)), 70000) AS varbinary(max))"
                  :: IO [(T.Text, B.ByteString)]
      (T.length t, B.length b) `shouldBe` (100000, 70000)
    it "reads NULL (max) values" $ withConnIO open $ \conn -> do
      rs <- sql conn "SELECT CAST(NULL AS nvarchar(max)), CAST(NULL AS varbinary(max))" :: IO [(Maybe T.Text, Maybe B.ByteString)]
      rs `shouldBe` [(Nothing, Nothing)]
    it "reads xml" $ withConnIO open $ \conn -> do
      rs <- sql conn "SELECT CAST('<a>1</a>' AS xml)" :: IO [Only T.Text]
      map fromOnly rs `shouldBe` ["<a>1</a>"]
    it "reads sql_variant" $ withConnIO open $ \conn -> do
      [(i, s, n)] <- sql conn "SELECT CAST(CAST(42 AS int) AS sql_variant), CAST(N'abc' AS sql_variant), CAST(NULL AS sql_variant)"
                     :: IO [(Int, T.Text, Maybe Int)]
      (i, s, n) `shouldBe` (42, "abc", Nothing)
    it "reads rows with many NULL columns (NBCROW)" $ withConnIO open $ \conn -> do
      let cols = T.intercalate ", " [ "CAST(NULL AS int) AS c" <> T.pack (show k) | k <- [1..29 :: Int] ]
      rs <- sql conn ("SELECT 1 AS c0, " <> cols) :: IO [(Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int, Maybe Int)]
      length rs `shouldBe` 1
    it "sends nvarchar(max) parameters" $ withConnIO open $ \conn -> do
      let s = T.replicate 10000 "\x3042"
      r <- rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT LEN(@s)")
                                             , nvarcharVal "" (Just "@s nvarchar(max)")
                                             , nvarcharMaxVal "@s" (Just s) ))
      case r of
        RpcResponse _ () [Only (n :: Int)] -> n `shouldBe` 10000
        RpcResponseError e -> expectationFailure (show e)

  describe "transactions (TDS 7.2+ transaction descriptor)" $
    it "runs several statements in an explicit transaction" $ withConnIO open $ \conn -> do
      sql conn "IF OBJECT_ID('tempdb..#v') IS NOT NULL DROP TABLE #v; CREATE TABLE #v (x int)" :: IO ()
      withTransaction conn $ do
        sql conn "INSERT INTO #v VALUES (1)" :: IO ()
        sql conn "INSERT INTO #v VALUES (2)" :: IO ()
        rs <- sql conn "SELECT @@TRANCOUNT" :: IO [Only Int]
        map fromOnly rs `shouldBe` [1]
      rs <- sql conn "SELECT COUNT(*), @@TRANCOUNT FROM #v" :: IO [(Int, Int)]
      rs `shouldBe` [(2, 0)]


-- | Needs a server whose certificate is issued for MSSQL_HOST by the CA in MSSQL_CA_FILE.
data Customer = Customer { cId :: Int, cName :: T.Text, cEmail :: Maybe T.Text, cCreated :: LocalTime }
  deriving (Show, Eq, Generic, FromRow)

-- a row of the table type dbo.mss_test_items, and of the result
-- | Read by the names of its fields (columns in another order, and more).
data NamedCustomer = NamedCustomer { ncName :: T.Text, ncId :: Int }
  deriving (Show, Eq, Generic)
instance FromRow NamedCustomer where
  fromRow = genericFromRowByNameWith (drop 2)

-- | An unnamed column by position, a non-ASCII name by name.
data Unnamed = Unnamed Int Int deriving (Show, Eq)
instance FromRow Unnamed where
  fromRow = Unnamed <$> field <*> fieldNamed "\x6570\x91CF"

-- | A column by name, then the first column by position.
data Mixed = Mixed Int Int deriving (Show, Eq)
instance FromRow Mixed where
  fromRow = Mixed <$> fieldNamed "extra" <*> field

data Item = Item { itemId :: Int32, itemName :: T.Text, itemAmount :: Maybe (Fixed E2) }
  deriving (Show, Eq, Generic, ToRow, FromRow)

-- | The query API on TDS 7.1: types without the TDS 7.2+ ones.
querySpec71 :: IO Connection -> Spec
querySpec71 open = do
  it "runs queries with parameters" $ withConnIO open $ \conn -> do
    rs <- query conn "SELECT @a + 1, @b, @c" ["@a" =: (41 :: Int), "@b" =: ("x" :: T.Text), "@c" =: (Nothing :: Maybe Int32)]
    rs `shouldBe` [(42 :: Int, "x" :: T.Text, Nothing :: Maybe Int32)]
  it "executes statements with parameters" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE #t (id int, name nvarchar(50))"
    n <- execute conn "INSERT INTO #t VALUES (@id, @name)" ["@id" =: (1 :: Int), "@name" =: ("a" :: T.Text)]
    n `shouldBe` 1
    rs <- query_ conn "SELECT id, name FROM #t"
    rs `shouldBe` [(1 :: Int, "a" :: T.Text)]

bulkSpec71 :: IO Connection -> Spec
bulkSpec71 open = do
  it "loads rows (TDS 7.1)" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE #b (id int NOT NULL, name nvarchar(20) NULL, v varchar(10) NULL, d datetime NULL)"
    let t = LocalTime (fromGregorian 2024 1 2) (TimeOfDay 3 4 5)
    n <- bulkInsert conn "#b" ["id", "name", "v", "d"] [(1 :: Int, Just ("a" :: T.Text), Just ("x" :: T.Text), Just t), (2, Nothing, Nothing, Nothing)]
    n `shouldBe` 2
    rs <- query_ conn "SELECT id, name, v, d FROM #b ORDER BY id"
    rs `shouldBe` [(1 :: Int, Just ("a" :: T.Text), Just ("x" :: T.Text), Just t), (2, Nothing, Nothing, Nothing)]
  it "loads text, ntext and image columns (TDS 7.1)" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE #b (id int NOT NULL, t text NULL, nt ntext NULL, im image NULL)"
    n <- bulkInsert conn "#b" ["id", "t", "nt", "im"] [(1 :: Int, Just ("abc" :: T.Text), Just ("\x3042" :: T.Text), Just (B.pack [1,2])), (2, Nothing, Nothing, Nothing)]
    n `shouldBe` 2
    rs <- query_ conn "SELECT id, CAST(t AS varchar(10)), CAST(nt AS nvarchar(10)), CAST(im AS varbinary(10)) FROM #b ORDER BY id"
    rs `shouldBe` [(1 :: Int, Just ("abc" :: T.Text), Just ("\x3042" :: T.Text), Just (B.pack [1,2])), (2, Nothing, Nothing, Nothing)]

bulkSpec :: IO Connection -> Spec
bulkSpec open = do
  it "loads rows and converts the values to the types of the columns" $ withConnIO open $ \conn -> do
    _ <- execute_ conn $ T.unwords
      [ "CREATE TABLE #b (id int IDENTITY PRIMARY KEY, i8 tinyint NOT NULL, i16 smallint NULL, i32 int NOT NULL, i64 bigint NULL,"
      , "bt bit NOT NULL, r real NULL, f float NULL, dc decimal(10,2) NULL, nm numeric(5,0) NULL, m money NULL, sm smallmoney NULL,"
      , "ch char(3) NULL, vc varchar(20) COLLATE Japanese_CI_AS NULL, nc nchar(3) NULL, nv nvarchar(20) NULL,"
      , "bn binary(2) NULL, vb varbinary(10) NULL, g uniqueidentifier NULL,"
      , "dt date NULL, tm time(3) NULL, d2 datetime2(3) NULL, d8 datetime NULL, d4 smalldatetime NULL, dto datetimeoffset NULL)" ]
    let t = LocalTime (fromGregorian 2024 1 2) (TimeOfDay 3 4 5.25)
        tz = ZonedTime t (TimeZone 540 False "")
        u = fromMaybe UUID.nil (UUID.fromString "0f5e4a7a-1b2c-4d3e-8f9a-0b1c2d3e4f50")
    n <- bulkInsert conn "#b" ["i8", "i16", "i32", "i64", "bt", "r", "f", "dc", "nm", "m", "sm", "ch", "vc", "nc", "nv", "bn", "vb", "g", "dt", "tm", "d2", "d8", "d4", "dto"]
      [ ( 1 :: Int, Just (2 :: Int), 3 :: Int, Just (4 :: Int), True, Just (1 :: Int), Just (2.5 :: Double), Just (1.005 :: Fixed E3), Just (12345 :: Int), Just (1.25 :: Double)
        , Just (2 :: Int), Just ("ab" :: T.Text), Just ("日本語" :: T.Text), Just ("x" :: T.Text), Just ("\x1F600" :: T.Text), Just (B.pack [1]), Just (B.pack [1,2,3]), Just u
        , Just (fromGregorian 2024 1 2), Just (TimeOfDay 3 4 5.25), Just t, Just t, Just t, Just tz ) ]
    n `shouldBe` 1
    [(i8, i16, i32, i64, bt, r, f, dc, nm, m)] <- query_ conn "SELECT i8, i16, i32, i64, bt, r, f, dc, nm, m FROM #b"
    (i8, i16, i32, i64, bt, r, f, dc, nm, m) `shouldBe`
      (1 :: Int, Just (2 :: Int), 3 :: Int, Just (4 :: Int), True, Just (1 :: Float), Just (2.5 :: Double), Just (1.01 :: Fixed E2), Just (12345 :: Fixed E0), Just (1.25 :: Money))
    [(sm, ch, vc, nc, nv, bn, vb, g)] <- query_ conn "SELECT sm, ch, vc, nc, nv, bn, vb, g FROM #b"
    (sm, ch, vc, nc, nv, bn, vb, g) `shouldBe`
      (Just (2 :: Money), Just ("ab " :: T.Text), Just ("日本語" :: T.Text), Just ("x  " :: T.Text), Just ("\x1F600" :: T.Text), Just (B.pack [1, 0]), Just (B.pack [1,2,3]), Just u)
    [(dt, tm, d2, d8, d4, dto)] <- query_ conn "SELECT dt, tm, d2, d8, d4, dto FROM #b"
    (dt, tm, d2, d8) `shouldBe` (Just (fromGregorian 2024 1 2), Just (TimeOfDay 3 4 5.25), Just t, Just t)
    d4 `shouldBe` Just (LocalTime (fromGregorian 2024 1 2) (TimeOfDay 3 4 0))
    fmap zonedTimeToUTC dto `shouldBe` Just (zonedTimeToUTC tz)

  it "loads NULL, (max) values and many rows" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE #b (id int NOT NULL, nv nvarchar(max) NULL, vc varchar(max) NULL, vb varbinary(max) NULL)"
    let big = T.replicate 10000 "\x3042"
    n1 <- bulkInsert conn "#b" ["id", "nv", "vc", "vb"] [(1 :: Int, Just big, Just (T.replicate 9000 "a"), Just (B.replicate 9000 7)), (2, Nothing, Nothing, Nothing)]
    n1 `shouldBe` 2
    rs <- query_ conn "SELECT id, nv, LEN(vc), DATALENGTH(vb) FROM #b ORDER BY id"
    rs `shouldBe` [(1 :: Int, Just big, Just (9000 :: Int), Just (9000 :: Int)), (2, Nothing, Nothing, Nothing)]
    n2 <- bulkInsert conn "#b" ["id", "nv"] [ (i, Just (T.pack (show i))) | i <- [3 .. 50002 :: Int] ]
    n2 `shouldBe` 50000
    [Only s] <- query_ conn "SELECT SUM(CAST(id AS bigint)) FROM #b"
    s `shouldBe` (sum [1 .. 50002] :: Int)
    n3 <- bulkInsert conn "#b" ["id"] ([] :: [Only Int])
    n3 `shouldBe` 0

  it "loads empty strings and text in a UTF-8 collation" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE #b (id int, nv nvarchar(max), vm varchar(max), v varchar(10), vb varbinary(max))"
    n <- bulkInsert conn "#b" ["id", "nv", "vm", "v", "vb"] [(1 :: Int, "" :: T.Text, "" :: T.Text, "" :: T.Text, B.empty)]
    n `shouldBe` 1
    rs <- query_ conn "SELECT nv, vm, v, DATALENGTH(vb) FROM #b"
    rs `shouldBe` [("" :: T.Text, "" :: T.Text, "" :: T.Text, 0 :: Int)]
    -- UTF-8 collations: SQL Server 2019 (15) and later
    [Only major] <- query_ conn "SELECT CAST(SERVERPROPERTY('ProductMajorVersion') AS int)"
    if (major :: Int) < 15
      then pendingWith "UTF-8 collations need SQL Server 2019 or later"
      else do
        _ <- execute_ conn "CREATE TABLE #u (u varchar(20) COLLATE Latin1_General_100_CI_AS_SC_UTF8)"
        m <- bulkInsert conn "#u" ["u"] [Only ("\x3042\x1F600" :: T.Text)]
        m `shouldBe` 1
        us <- query_ conn "SELECT u, DATALENGTH(u) FROM #u"
        us `shouldBe` [("\x3042\x1F600" :: T.Text, 7 :: Int)]

  it "loads text, ntext and image columns" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE #b (id int, t text COLLATE Japanese_CI_AS NULL, nt ntext NULL, im image NULL)"
    n <- bulkInsert conn "#b" ["id", "t", "nt", "im"]
           [ (1 :: Int, Just ("日本語" :: T.Text), Just (T.replicate 5000 "\x3042"), Just (B.replicate 10000 9))
           , (2, Nothing, Nothing, Nothing) ]
    n `shouldBe` 2
    rs <- query_ conn "SELECT id, CAST(t AS varchar(max)), CAST(nt AS nvarchar(max)), DATALENGTH(im) FROM #b ORDER BY id"
    rs `shouldBe` [ (1 :: Int, Just ("日本語" :: T.Text), Just (T.replicate 5000 "\x3042"), Just (10000 :: Int))
                  , (2, Nothing, Nothing, Nothing) ]

  it "rejects values that do not fit, before sending anything" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE #b (i8 tinyint NULL, nv nvarchar(3) NULL, vc varchar(5) COLLATE Latin1_General_CI_AS NULL, dc decimal(3,1) NULL, i int NOT NULL DEFAULT 0)"
    let bulkError :: IO Int64 -> IO String
        bulkError act = do
          r <- try act
          case r of
            Left (BulkError e) -> return e
            Right x -> expectationFailure ("loaded " <> show x) >> return ""
    bulkError (bulkInsert conn "#b" ["i8"] [Only (256 :: Int)]) >>= (`shouldContain` "out of the range")
    bulkError (bulkInsert conn "#b" ["nv"] [Only ("abcd" :: T.Text)]) >>= (`shouldContain` "too long")
    bulkError (bulkInsert conn "#b" ["vc"] [Only ("\x3042" :: T.Text)]) >>= (`shouldContain` "code page")
    bulkError (bulkInsert conn "#b" ["dc"] [Only (100 :: Int)]) >>= (`shouldContain` "out of the range")
    bulkError (bulkInsert conn "#b" ["i"] [Only (Nothing :: Maybe Int)]) >>= (`shouldContain` "NOT NULL")
    bulkError (bulkInsert conn "#b" ["i8", "nv"] [Only (1 :: Int)]) >>= (`shouldContain` "2 columns")
    bulkError (bulkInsert conn "#b" ["i8"] [Only ("x" :: T.Text)]) >>= (`shouldContain` "cannot be stored")
    [Only c] <- query_ conn "SELECT COUNT(*) FROM #b"
    c `shouldBe` (0 :: Int)

  it "throws SqlError from the server and the connection stays usable" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE #b (id int PRIMARY KEY)"
    r1 <- try (bulkInsert conn "#nope" ["id"] [Only (1 :: Int)])
    fmap sqlErrorNumber (either Just (const Nothing) r1) `shouldBe` Just 208
    r2 <- try (bulkInsert conn "#b" ["nope"] [Only (1 :: Int)])
    fmap sqlErrorNumber (either Just (const Nothing) r2) `shouldBe` Just 207
    r3 <- try (bulkInsert conn "#b" ["id"] [Only (1 :: Int), Only 1])
    fmap sqlErrorNumber (either Just (const Nothing) r3) `shouldBe` Just 2627
    n <- bulkInsert conn "#b" ["id"] [Only (1 :: Int), Only 2]
    n `shouldBe` 2

  it "takes the options of INSERT BULK" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE dbo.mss_test_bulk (id int NOT NULL, x int NULL DEFAULT 7, CONSTRAINT mss_test_bulk_ck CHECK (id > 0))"
    _ <- execute_ conn "CREATE TABLE #log (id int)"
    _ <- execute_ conn "CREATE TRIGGER dbo.mss_test_bulk_tr ON dbo.mss_test_bulk AFTER INSERT AS INSERT INTO #log SELECT id FROM inserted"
    -- by default: no constraint check, no trigger, defaults for NULL
    n1 <- bulkInsert conn "dbo.mss_test_bulk" ["id", "x"] [(-1 :: Int, Nothing :: Maybe Int)]
    n1 `shouldBe` 1
    rs1 <- query_ conn "SELECT id, x FROM dbo.mss_test_bulk"
    rs1 `shouldBe` [(-1 :: Int, Just (7 :: Int))]
    [Only l1] <- query_ conn "SELECT COUNT(*) FROM #log"
    l1 `shouldBe` (0 :: Int)
    let opts = defaultBulkOptions { bulkCheckConstraints = True, bulkFireTriggers = True, bulkKeepNulls = True
                                  , bulkTabLock = True, bulkRowsPerBatch = Just 2, bulkOrder = ["id ASC"] }
    r <- try (bulkInsertWith opts conn "dbo.mss_test_bulk" ["id", "x"] [(-2 :: Int, Nothing :: Maybe Int)])
    fmap sqlErrorNumber (either Just (const Nothing) r) `shouldBe` Just 547
    n2 <- bulkInsertWith opts conn "dbo.mss_test_bulk" ["id", "x"] [(1 :: Int, Nothing :: Maybe Int), (2, Just 3)]
    n2 `shouldBe` 2
    rs2 <- query_ conn "SELECT id, x FROM dbo.mss_test_bulk WHERE id > 0 ORDER BY id"
    rs2 `shouldBe` [(1 :: Int, Nothing :: Maybe Int), (2, Just 3)]
    [Only l2] <- query_ conn "SELECT COUNT(*) FROM #log"
    l2 `shouldBe` (2 :: Int)
    _ <- execute_ conn "DROP TABLE dbo.mss_test_bulk"
    return ()

  it "is rolled back with the transaction" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE #b (id int)"
    r <- try $ withTransaction conn $ do
      _ <- bulkInsert conn "#b" ["id"] [Only (1 :: Int)]
      throwIO (ErrorCall "rollback")
    either (\(ErrorCall e) -> e) (const "") r `shouldBe` "rollback"
    [Only c] <- query_ conn "SELECT COUNT(*) FROM #b"
    c `shouldBe` (0 :: Int)

querySpec :: IO Connection -> Spec
querySpec open = do
  it "inserts with execute and reads records with query" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "CREATE TABLE #c (id int, name nvarchar(50), email nvarchar(50) NULL, created datetime2)"
    let t = LocalTime (fromGregorian 2024 1 2) (TimeOfDay 3 4 5.5)
    n1 <- execute conn "INSERT INTO #c VALUES (@id, @name, @email, @created)"
            ["@id" =: (1 :: Int), "@name" =: ("Alice" :: T.Text), "@email" =: Just ("a@example.com" :: T.Text), "@created" =: t]
    n2 <- execute conn "INSERT INTO #c VALUES (@id, @name, @email, @created)"
            ["@id" =: (2 :: Int), "@name" =: ("Bob" :: T.Text), "@email" =: (Nothing :: Maybe T.Text), "@created" =: t]
    (n1, n2) `shouldBe` (1, 1)
    cs <- query conn "SELECT id, name, email, created FROM #c WHERE name LIKE @p ORDER BY id" ["@p" =: ("%" :: T.Text)]
    cs `shouldBe` [Customer 1 "Alice" (Just "a@example.com") t, Customer 2 "Bob" Nothing t]
    n3 <- execute_ conn "UPDATE #c SET name = name + '!'; UPDATE #c SET email = 'x' WHERE id = 2"
    n3 `shouldBe` 3

  it "round-trips parameters of many types" $ withConnIO open $ \conn -> do
    let long = T.replicate 5000 "\x3042"
        day = fromGregorian 2024 2 29
        tod = TimeOfDay 12 34 56.1234567
        lt = LocalTime day tod
        zt = ZonedTime lt (TimeZone 540 False "")
        uuid = UUID.fromWords 1 2 3 4
    [(a, b, c, d, e, f, g, h, i, j)] <- query conn "SELECT @a, @b, @c, @d, @e, @f, @g, @h, @i, @j"
      [ "@a" =: (2 ^ (40 :: Int) :: Int), "@b" =: (7 :: Int32), "@c" =: True, "@d" =: (1.5 :: Double)
      , "@e" =: long, "@f" =: B.pack [0, 1, 255], "@g" =: day, "@h" =: tod, "@i" =: lt, "@j" =: zt ]
    (a, b, c, d) `shouldBe` (2 ^ (40 :: Int) :: Int, 7 :: Int32, True, 1.5 :: Double)
    (e, f, g, h, i) `shouldBe` (long, B.pack [0, 1, 255], day, tod, lt)
    zonedTimeToUTC j `shouldBe` zonedTimeToUTC zt
    [(k, l, m, nul)] <- query conn "SELECT @k, @l, @m, @n"
      [ "@k" =: (12.34 :: Fixed E2), "@l" =: uuid, "@m" =: ("plain string" :: String), "@n" =: (Nothing :: Maybe Int) ]
    (k, l, m, nul) `shouldBe` (12.34 :: Fixed E2, uuid, "plain string" :: String, Nothing :: Maybe Int)

  it "calls a stored procedure with output parameters and a return status" $ withConnIO open $ \conn -> do
    _ <- execute_ conn $ "CREATE OR ALTER PROCEDURE dbo.mss_test_out @a int, @b int OUTPUT, @s nvarchar(50) OUTPUT, @n int OUTPUT AS "
                      <> "BEGIN SET @b = @a + @b; SET @s = @s + N'!'; SET @n = NULL; SELECT @a AS a; RETURN 7 END"
    (rows, out) <- callProc conn "dbo.mss_test_out"
                     [ "@a" =: (2 :: Int32), output "@b" (40 :: Int32), output "@s" ("hi" :: T.Text)
                     , output "@n" (Just (1 :: Int32)) ] nextResult
    map fromOnly (rows :: [Only Int32]) `shouldBe` [2]
    b <- outputValue out "@b"
    b `shouldBe` (42 :: Int32)
    sv <- outputValue out "s"   -- without the @
    sv `shouldBe` ("hi!" :: T.Text)
    nv <- outputValue out "@n"
    nv `shouldBe` (Nothing :: Maybe Int32)
    returnStatus out `shouldBe` Just 7
    r <- try (outputValue out "@missing" :: IO Int)
    case r of
      Left (_ :: ConversionError) -> return ()
      Right _ -> expectationFailure "no error"
    -- Int (bigint) for an int parameter
    out2 <- callProc_ conn "dbo.mss_test_out" ["@a" =: (1 :: Int), output "@b" (1 :: Int), output "@s" (Nothing :: Maybe T.Text), output "@n" (0 :: Int)]
    b2 <- outputValue out2 "@b"
    b2 `shouldBe` (2 :: Int)
    _ <- execute_ conn "DROP PROCEDURE dbo.mss_test_out"
    return ()

  it "reads output parameters of sp_executesql" $ withConnIO open $ \conn -> do
    (n, out) <- executeWithOutputs conn "SELECT @x = @a * 2, @t = SYSDATETIME()" ["@a" =: (21 :: Int), output "@x" (0 :: Int), output "@t" (Nothing :: Maybe LocalTime)]
    x <- outputValue out "@x"
    x `shouldBe` (42 :: Int)
    t <- outputValue out "@t" :: IO (Maybe LocalTime)
    t `shouldSatisfy` (/= Nothing)
    n `shouldBe` 1

  it "reads output parameters with the raw results (resultsOutputs)" $ withConnIO open $ \conn -> do
    (rows, x) <- queryMultiple conn "SELECT @a AS a; SET @x = @a * 2" ["@a" =: (21 :: Int), output "@x" (0 :: Int)] $ \rs -> do
      Just _ <- nextResultSet rs
      r <- nextRow rs
      Nothing <- nextRow rs
      Nothing <- nextResultSet rs
      out <- resultsOutputs rs
      x <- outputValue out "@x"
      return (r, x)
    fmap length rows `shouldBe` Just 1
    x `shouldBe` (42 :: Int)

  it "sends table-valued parameters" $ withConnIO open $ \conn -> do
    _ <- execute_ conn "IF TYPE_ID('dbo.mss_test_items') IS NULL CREATE TYPE dbo.mss_test_items AS TABLE (id int, name nvarchar(max), amount decimal(10,2) NULL)"
    let items = [Item 1 "a" (Just 1.5), Item 2 (T.replicate 5000 "x") Nothing, Item 3 "\x3042" (Just 0)]
    rs <- query conn "SELECT id, name, amount FROM @items ORDER BY id" ["@items" =: tvp "dbo.mss_test_items" items]
    rs `shouldBe` items
    -- tuples, an empty table, [schema].[name]
    [Only c] <- query conn "SELECT COUNT(*) FROM @t" ["@t" =: tvp "[dbo].[mss_test_items]" ([] :: [(Int32, T.Text, Maybe (Fixed E2))])]
    c `shouldBe` (0 :: Int)
    [Only s] <- query conn "SELECT SUM(id) FROM @t" ["@t" =: tvp "dbo.mss_test_items" [(10 :: Int, "a" :: T.Text, Just (1 :: Fixed E2)), (20, "b", Nothing)]]
    s `shouldBe` (30 :: Int)
    -- a stored procedure, without the type name
    _ <- execute_ conn "CREATE OR ALTER PROCEDURE dbo.mss_test_tvp @items dbo.mss_test_items READONLY AS SELECT COUNT(*), SUM(amount) FROM @items"
    ([(n, total)], _) <- callProc conn "dbo.mss_test_tvp" ["@items" =: tvp "" items] nextResult
    (n, total) `shouldBe` (3 :: Int, Just (1.5 :: Fixed E2))
    _ <- execute_ conn "DROP PROCEDURE dbo.mss_test_tvp"
    return ()

  it "returns the first result set and discards the others" $ withConnIO open $ \conn -> do
    rs <- query_ conn "SELECT 1; SELECT 2" :: IO [Only Int]
    map fromOnly rs `shouldBe` [1]

  it "reads several result sets of different types with queryMultiple" $ withConnIO open $ \conn -> do
    (xs, ys, r) <- queryMultiple conn "SELECT @a; SELECT N'x', 2" ["@a" =: (1 :: Int)] $ \rs -> do
      xs <- nextResult rs :: IO [Only Int]
      ys <- nextResult rs :: IO [(T.Text, Int)]
      r <- try (nextResult rs :: IO [Only Int])
      return (xs, ys, r)
    map fromOnly xs `shouldBe` [1]
    ys `shouldBe` [("x", 2)]
    case r of
      Left NoMoreResultSets -> return ()
      Right _ -> expectationFailure "a third result set"

  it "folds over rows with fold" $ withConnIO open $ \conn -> do
    s <- fold conn "SELECT TOP (@n) CAST(ROW_NUMBER() OVER (ORDER BY (SELECT NULL)) AS int) FROM sys.all_objects" ["@n" =: (100 :: Int)] 0 $
           \acc (Only x) -> return (acc + (x :: Int))
    s `shouldBe` 5050

  it "throws SqlError with the error number" $ withConnIO open $ \conn -> do
    r <- try (query_ conn "SELECT * FROM no_such_table" :: IO [Only Int])
    case r of
      Left e -> (sqlErrorNumber e, sqlErrorSeverity e) `shouldBe` (208, 16)
      Right _ -> expectationFailure "no error"
    [Only (x :: Int)] <- query_ conn "SELECT 1"
    x `shouldBe` 1

  it "throws ConversionError for a NULL into a non-Maybe field" $ withConnIO open $ \conn -> do
    r <- try (query_ conn "SELECT 1, CAST(NULL AS int) AS b" :: IO [(Int, Int)])
    case r of
      Left e -> (convColumn e, convColumnName e) `shouldBe` (2, "b")
      Right _ -> expectationFailure "no error"
    r' <- try (query_ conn "SELECT 1, 2" :: IO [Only Int])
    case r' of
      Left (_ :: ConversionError) -> return ()
      Right _ -> expectationFailure "accepted a row with more columns"

  it "throws ConversionError for a value that is not convertible, and stays usable" $ withConnIO open $ \conn -> do
    -- a lone surrogate (nvarchar holds UCS-2)
    r <- try (query_ conn "SELECT CAST(0x3DD8 AS nvarchar(1)) AS s" :: IO [Only T.Text])
    case r of
      Left e -> (convColumnName e, "UTF-16" `T.isInfixOf` T.pack (convMessage e)) `shouldBe` ("s", True)
      Right v -> expectationFailure ("no error: " ++ show v)
    r' <- try (query_ conn "SELECT CAST(1.5 AS float) AS f" :: IO [Only Int])
    case r' of
      Left e -> ("not convertible" `T.isInfixOf` T.pack (convMessage e)) `shouldBe` True
      Right v -> expectationFailure ("no error: " ++ show v)
    map fromOnly <$> query_ conn "SELECT N'\x3042\x1F600'" `shouldReturn` ["\x3042\x1F600" :: T.Text]

  it "passes INFO messages to the message handler" $ withConnIO open $ \conn -> do
    msgs <- newIORef []
    setMessageHandler conn $ \(Info _ _ _ m _ _ _) -> modifyIORef msgs (m :)
    _ <- execute_ conn "PRINT 'hello'; RAISERROR('note', 10, 1)"
    reverse <$> readIORef msgs `shouldReturn` ["hello", "note"]

  it "runs a transaction with an isolation level and resets it" $ withConnIO open $ \conn -> do
    let level = "SELECT CAST(transaction_isolation_level AS int) FROM sys.dm_exec_sessions WHERE session_id = @@SPID"
    inside <- withTransactionLevel Serializable conn (query_ conn level :: IO [Only Int])
    map fromOnly inside `shouldBe` [4]
    after <- query_ conn level :: IO [Only Int]
    map fromOnly after `shouldBe` [2]

certSpec :: ConnectSettings -> Maybe FilePath -> Spec
certSpec settings mca = case mca of
  Nothing -> it "is skipped (MSSQL_CA_FILE is not set)" $ pendingWith "MSSQL_CA_FILE is not set"
  Just ca -> do
    let validating = settings { csTrustServerCertificate = False, csCAFile = Just ca }
    it "accepts a certificate issued by the trusted CA" $ withConnIO (connectWith validating) $ \conn -> do
      rs <- sql conn "SELECT 1" :: IO [Only Int]
      map fromOnly rs `shouldBe` [1]
    it "rejects a certificate issued by an unknown CA" $ do
      r <- try $ connectWith settings { csTrustServerCertificate = False }
      case r of
        Left (_ :: SomeException) -> return ()
        Right conn -> close conn >> expectationFailure "connected"
    it "rejects a certificate for another host name" $ do
      r <- try $ connectWith validating { csHostNameInCertificate = Just "other.example.com" }
      case r of
        Left (_ :: SomeException) -> return ()
        Right conn -> close conn >> expectationFailure "connected"
    it "validates the certificate with csHostNameInCertificate when connecting by IP address" $ do
      ip <- ipAddressOf (csHost settings)
      withConnIO (connectWith validating { csHost = ip, csHostNameInCertificate = Just (csHost settings) }) $ \conn -> do
        rs <- sql conn "SELECT 1" :: IO [Only Int]
        map fromOnly rs `shouldBe` [1]
    it "rejects the certificate when connecting by IP address without csHostNameInCertificate" $ do
      ip <- ipAddressOf (csHost settings)
      r <- try $ connectWith validating { csHost = ip }
      case r of
        Left (_ :: SomeException) -> return ()
        Right conn -> close conn >> expectationFailure "connected"
    it "connects with TDS 8.0 strict encryption and a validated certificate" $ do
      -- SQL Server in docker may refuse strict connections (error 17821) even with a valid certificate
      r <- try $ connectWith validating { csEncrypt = EncryptStrict }
      case r of
        Left (e :: SomeException) -> pendingWith ("the server refused strict encryption: " <> show e)
        Right conn -> do
          rs <- sql conn "SELECT encrypt_option FROM sys.dm_exec_connections WHERE session_id = @@SPID" :: IO [Only T.Text]
          close conn
          map fromOnly rs `shouldBe` ["TRUE"]


-- | The IPv4 address of a host, as a string.
ipAddressOf :: String -> IO String
ipAddressOf host = do
  addr:_ <- Socket.getAddrInfo (Just Socket.defaultHints { Socket.addrFamily = Socket.AF_INET }) (Just host) Nothing
  (Just ip, _) <- Socket.getNameInfo [Socket.NI_NUMERICHOST] True False (Socket.addrAddress addr)
  return ip
