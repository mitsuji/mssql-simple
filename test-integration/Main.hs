{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Integration tests against a real SQL Server.
--
-- Skipped unless MSSQL_HOST is set. Other variables:
--   MSSQL_PORT (1433), MSSQL_USER (sa), MSSQL_PASSWORD, MSSQL_DATABASE (master)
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
import Data.Time (UTCTime(..), fromGregorian, secondsToDiffTime)
import qualified Data.UUID.Types as UUID
import System.Environment (lookupEnv)
import System.Exit (exitSuccess)

import Database.Tds.Message
import Database.Tds.Primitives.Fixed
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query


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
      hspec $ spec info


withConn :: ConnectInfo -> (Connection -> IO a) -> IO a
withConn info act = do
  conn <- connect info
  r <- act conn
  close conn
  return r

spec :: ConnectInfo -> Spec
spec info = do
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
    it "reads basic types" $ withConn info $ \conn -> do
      [(b,i1,i2,i4,i8)] <- sql conn "SELECT CAST(1 AS bit), CAST(255 AS tinyint), CAST(-32768 AS smallint), CAST(-2147483648 AS int), CAST(-9223372036854775808 AS bigint)"
                           :: IO [(Bool,Int,Int,Int,Integer)]
      (b,i1,i2,i4,i8) `shouldBe` (True,255,-32768,-2147483648,-9223372036854775808)

    it "reads money whose low word has the top bit set" $ withConn info $ \conn -> do
      [Only (Money (MkFixed m))] <- sql conn "SELECT CAST(214748.3648 AS money)" :: IO [Only Money]
      m `shouldBe` 2147483648

    it "reads NULL as Nothing" $ withConn info $ \conn -> do
      rs <- sql conn "SELECT CAST(NULL AS int), CAST(NULL AS nvarchar(10))" :: IO [(Maybe Int, Maybe T.Text)]
      rs `shouldBe` [(Nothing, Nothing)]

    it "reads nvarchar including surrogate pairs" $ withConn info $ \conn -> do
      rs <- sql conn "SELECT N'\x20BB7\x91CE\x5BB6'" :: IO [Only T.Text]
      map fromOnly rs `shouldBe` ["\x20BB7\x91CE\x5BB6"]

    it "reads a column whose name is longer than 127 characters" $ withConn info $ \conn -> do
      let name = T.replicate 128 "c"
      rs <- sql conn ("SELECT 1 AS " <> name) :: IO [Only Int]
      map fromOnly rs `shouldBe` [1]

    it "reads datetime" $ withConn info $ \conn -> do
      rs <- sql conn "SELECT CAST('2024-02-29T12:34:56.500' AS datetime)" :: IO [Only UTCTime]
      map fromOnly rs `shouldBe` [UTCTime (fromGregorian 2024 2 29) (secondsToDiffTime 45296 + 0.5)]

    it "reads uniqueidentifier" $ withConn info $ \conn -> do
      rs <- sql conn "SELECT CAST('6F9619FF-8B86-D011-B42D-00C04FC964FF' AS uniqueidentifier)" :: IO [Only UUID.UUID]
      map fromOnly rs `shouldBe` [read "6f9619ff-8b86-d011-b42d-00c04fc964ff"]

    it "reads many rows" $ withConn info $ \conn -> do
      rs <- sql conn "SELECT TOP 20000 ROW_NUMBER() OVER (ORDER BY (SELECT NULL)) FROM sys.all_objects a CROSS JOIN sys.all_objects b" :: IO [Only Integer]
      length rs `shouldBe` 20000

    it "reads multiple result sets" $ withConn info $ \conn -> do
      (a, b) <- sql conn "SELECT 1; SELECT N'x', 2" :: IO ([Only Int], [(T.Text, Int)])
      (map fromOnly a, b) `shouldBe` ([1], [("x", 2)])

    it "throws QueryError on an SQL error" $ withConn info $ \conn -> do
      r <- try (sql conn "SELECT * FROM no_such_table" :: IO ())
      case r of
        Left (QueryError (Info n _ _ _ _ _ _)) -> n `shouldBe` 208
        Right _ -> expectationFailure "no error"

    it "throws QueryError for an error followed by another statement" $ withConn info $ \conn -> do
      r <- try (sql conn "RAISERROR('x', 16, 1); SELECT 2" :: IO ((), [Only Int]))
      case r of
        Left (QueryError (Info n _ _ _ _ _ _)) -> n `shouldBe` 50000
        Right _ -> expectationFailure "no error"
      rs <- sql conn "SELECT 3" :: IO [Only Int]
      map fromOnly rs `shouldBe` [3]

    it "keeps the connection usable after an SQL error" $ withConn info $ \conn -> do
      _ <- try (sql conn "SELECT 1/0" :: IO [Only Int]) :: IO (Either QueryError [Only Int])
      rs <- sql conn "SELECT 3" :: IO [Only Int]
      map fromOnly rs `shouldBe` [3]

  describe "Connection" $ do
    it "serializes requests from several threads" $ withConn info $ \conn -> do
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
    it "sends decimal parameters with the right scale" $ withConn info $ \conn -> do
      forM_ [ ("1.234", decimalVal "@p" 10 (Right (MkFixed 1234 :: Fixed3)))
            ] $ \(expected, p) -> do
        r <- rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT CAST(@p AS nvarchar(40))")
                                               , nvarcharVal "" (Just "@p decimal(10,3)")
                                               , p ))
        case r of
          RpcResponse _ () [Only (t :: T.Text)] -> t `shouldBe` expected
          RpcResponseError e -> expectationFailure (show e)

    it "sends nvarchar parameters containing surrogate pairs" $ withConn info $ \conn -> do
      let s = "a\x20BB7z" :: T.Text
      r <- rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT @s, DATALENGTH(@s)")
                                             , nvarcharVal "" (Just "@s nvarchar(10)")
                                             , nvarcharVal "@s" (Just s) ))
      case r of
        -- 'a' (2 bytes) + a surrogate pair (4 bytes) + 'z' (2 bytes)
        RpcResponse _ () [(t :: T.Text, n :: Int)] -> (t, n) `shouldBe` (s, 8)
        RpcResponseError e -> expectationFailure (show e)

    it "sends money parameters" $ withConn info $ \conn -> do
      r <- rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT CAST(@m AS nvarchar(40))")
                                             , nvarcharVal "" (Just "@m money")
                                             , moneyVal "@m" (Just (Money (MkFixed 2147483648))) ))
      case r of
        RpcResponse _ () [Only (t :: T.Text)] -> t `shouldBe` "214748.36"
        RpcResponseError e -> expectationFailure (show e)

    it "returns RpcResponseError for a failed RPC followed by another" $ withConn info $ \conn -> do
      r <- rpc conn ( RpcQuery ("no_such_proc" :: T.Text) ()
                    , RpcQuery SP_ExecuteSql (nvarcharVal "" (Just "SELECT 1")) )
             :: IO (RpcResponse () (), RpcResponse () [Only Int])
      case r of
        (RpcResponseError (Info n _ _ _ _ _ _), RpcResponse _ () [Only (i :: Int)]) -> (n, i) `shouldBe` (2812, 1)
        (RpcResponse{}, _) -> expectationFailure "no error"
        (_, RpcResponseError e) -> expectationFailure (show e)
        _ -> expectationFailure "unexpected rows"

    it "keeps the connection usable after a parameter is rejected" $ withConn info $ \conn -> do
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

  describe "withTransaction" $ do
    it "rolls back when the action throws" $ withConn info $ \conn -> do
      sql conn "IF OBJECT_ID('tempdb..#t') IS NOT NULL DROP TABLE #t; CREATE TABLE #t (x int)" :: IO ()
      r <- try $ withTransaction conn $ do
        sql conn "INSERT INTO #t VALUES (1)" :: IO ()
        throwIO (ErrorCall "boom")
      case r of
        Left (ErrorCall _) -> return ()
        Right () -> expectationFailure "no exception"
      rs <- sql conn "SELECT COUNT(*) FROM #t" :: IO [Only Int]
      map fromOnly rs `shouldBe` [0]
    it "commits when the action succeeds" $ withConn info $ \conn -> do
      sql conn "IF OBJECT_ID('tempdb..#u') IS NOT NULL DROP TABLE #u; CREATE TABLE #u (x int)" :: IO ()
      withTransaction conn (sql conn "INSERT INTO #u VALUES (1)" :: IO ())
      rs <- sql conn "SELECT COUNT(*) FROM #u" :: IO [Only Int]
      map fromOnly rs `shouldBe` [1]

  describe "varbinary" $
    it "round-trips binary data through a parameter" $ withConn info $ \conn -> do
      let bs = B.pack [0..255]
      r <- rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT @b")
                                             , nvarcharVal "" (Just "@b varbinary(300)")
                                             , varbinaryVal "@b" (Just bs) ))
      case r of
        RpcResponse _ () [Only (b :: B.ByteString)] -> b `shouldBe` bs
        RpcResponseError e -> expectationFailure (show e)
