{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Tests against a real Azure SQL Database with Microsoft Entra
-- authentication. Skipped unless MSSQL_HOST is set.
--
-- Environment:
--   MSSQL_HOST        e.g. myserver.database.windows.net
--   MSSQL_DATABASE    e.g. mydb
--   MSSQL_CREDENTIAL  "cli" (default: Azure CLI, e.g. after azure/login in
--                     GitHub Actions) or "default" (defaultCredential)
module Main (main) where

import Control.Exception (SomeException, bracket, try)
import Control.Monad (forM_)
import qualified Data.Text as T
import Data.Time (ZonedTime)
import System.Environment (lookupEnv, getEnv)
import System.Exit (exitSuccess)
import Test.Hspec

import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query
import Database.MSSQLServer.Entra


main :: IO ()
main = do
  mhost <- lookupEnv "MSSQL_HOST"
  case mhost of
    Nothing -> putStrLn "MSSQL_HOST is not set: skipping the Azure SQL tests" >> exitSuccess
    Just host -> do
      db <- getEnv "MSSQL_DATABASE"
      cred <- lookupEnv "MSSQL_CREDENTIAL"
      let source = if cred == Just "default" then defaultCredential else azureCli
      auth <- entraAuthentication source
      let base = defaultConnectSettings { csHost = host
                                        , csDatabase = db
                                        , csAuthentication = auth
                                        , csApplicationName = "mssql-simple-entra-azure-test"
                                        , csConnectTimeout = Just 30
                                          -- a serverless database may be resuming (error 40613)
                                        , csConnectRetryCount = 8
                                        , csConnectRetryInterval = 15
                                        }
      hspec (spec base)


withConn :: ConnectSettings -> (Connection -> IO a) -> IO a
withConn s = bracket (connectWith s) close


spec :: ConnectSettings -> Spec
spec base = do
  describe "Entra access token (FedAuth)" $ do
    it "logs in and reports the identity" $ withConn base $ \conn -> do
      [Only (user :: T.Text)] <- sql conn "SELECT SUSER_SNAME()"
      putStrLn $ "    logged in as " <> T.unpack user
      user `shouldNotBe` ""

    it "negotiates TDS 7.4" $ withConn base $ \conn ->
      connectionTdsVersion conn `shouldBe` 0x74000004

    it "encrypts the whole session" $ withConn base $ \conn -> do
      -- Azure SQL Database returns NULL here (it always encrypts); only a
      -- FALSE would be a failure.
      [Only (e :: Maybe T.Text)] <- sql conn "SELECT CAST(CONNECTIONPROPERTY('encrypt_option') AS nvarchar(10))"
      e `shouldNotBe` Just "FALSE"

    it "reuses the cached token for several logins" $
      forM_ [1 :: Int .. 3] $ \_ -> withConn base $ \conn -> do
        [Only (n :: Int)] <- sql conn "SELECT 1"
        n `shouldBe` 1

    it "rejects an invalid token with AuthError" $ do
      r <- try $ withConn base { csAuthentication = AccessToken (return "invalid-token") } (const (return ()))
      case r of
        Left (_ :: AuthError) -> return ()
        Right () -> expectationFailure "logged in with an invalid token"

  describe "certificate validation" $ do
    it "validates the public certificate of the server by default" $
      withConn base { csTrustServerCertificate = False } $ \_ -> return ()

    it "rejects the certificate for another host name" $ do
      r <- try $ withConn base { csHostNameInCertificate = Just "wrong.example.com", csConnectRetryCount = 0 } (const (return ()))
      case r of
        Left (_ :: SomeException) -> return ()
        Right () -> expectationFailure "accepted a certificate for another host name"

  describe "TDS 8.0 strict encryption" $
    it "logs in with EncryptStrict" $ withConn base { csEncrypt = EncryptStrict } $ \conn -> do
      -- Azure SQL Database returns NULL here (it always encrypts); only a
      -- FALSE would be a failure.
      [Only (e :: Maybe T.Text)] <- sql conn "SELECT CAST(CONNECTIONPROPERTY('encrypt_option') AS nvarchar(10))"
      e `shouldNotBe` Just "FALSE"

  describe "queries" $ do
    it "reads TDS 7.4 types" $ withConn base $ \conn -> do
      [(_ :: ZonedTime, n :: T.Text)] <- sql conn "SELECT SYSDATETIMEOFFSET(), CAST(REPLICATE(CAST(N'x' AS nvarchar(max)), 10000) AS nvarchar(max))"
      T.length n `shouldBe` 10000

    it "sends nvarchar(max) parameters" $ withConn base $ \conn -> do
      let s = T.replicate 10000 "\x3042"
      r <- rpc conn (RpcQuery SP_ExecuteSql ( nvarcharVal "" (Just "SELECT LEN(@s)")
                                             , nvarcharVal "" (Just "@s nvarchar(max)")
                                             , nvarcharMaxVal "@s" (Just s) ))
      case r of
        RpcResponse _ () [Only (n :: Int)] -> n `shouldBe` 10000
        RpcResponseError e -> expectationFailure (show e)

    it "commits and rolls back transactions" $ withConn base $ \conn -> do
      sql conn "CREATE TABLE #t (x int)" :: IO ()
      withTransaction conn (sql conn "INSERT INTO #t VALUES (1)" :: IO ())
      _ <- try (withTransaction conn (sql conn "INSERT INTO #t VALUES (2); SELECT 1/0" :: IO [Only Int])) :: IO (Either SomeException [Only Int])
      rs <- sql conn "SELECT x FROM #t" :: IO [Only Int]
      map fromOnly rs `shouldBe` [1]

    it "throws QueryError and keeps the connection usable" $ withConn base $ \conn -> do
      r <- try (sql conn "SELECT * FROM no_such_table" :: IO [Only Int])
      case r of
        Left (_ :: QueryError) -> return ()
        Right _ -> expectationFailure "no error"
      [Only (n :: Int)] <- sql conn "SELECT 2"
      n `shouldBe` 2

    it "opens a ReadOnly-intent connection" $ withConn base { csApplicationIntent = ReadOnly } $ \conn -> do
      [Only (n :: Int)] <- sql conn "SELECT 1"
      n `shouldBe` 1
