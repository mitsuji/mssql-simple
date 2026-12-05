{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Connect to Azure SQL with the credential of the environment and print who
-- we are. Used as a smoke test in an Azure Container Apps job
-- (.github/workflows/azure.yml, docs/azure-container-apps-testing.md).
--
-- Environment:
--   MSSQL_HOST, MSSQL_DATABASE
--   AZURE_CLIENT_ID        client ID of a user-assigned managed identity
--                          (unset: the system-assigned identity)
--   CHECK_START_DELAY      seconds to wait before starting (for log streaming)
--   MSSQL_EXPECT_REDIRECT  "1": fail unless the gateway redirects the
--                          connection (connection policy Redirect)
--
-- Exits with 1 when a check fails.
module Main (main) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, bracket, try, fromException)
import Control.Monad (forM_, unless, when)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Numeric (showHex)
import qualified Data.Time
import System.Environment (getEnv, lookupEnv)
import System.Exit (exitFailure)
import System.IO (hFlush, stdout, hSetBuffering, BufferMode(LineBuffering))

import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query
import Database.MSSQLServer.Entra

main :: IO ()
main = do
  -- stdout is a pipe in a container: flush every line so that the log stream
  -- shows the progress (and nothing is lost when the replica stops)
  hSetBuffering stdout LineBuffering
  -- CHECK_START_DELAY: seconds to wait first, so that a log stream started
  -- with the job (az containerapp job logs show --follow) is attached in time
  delay <- maybe 0 read <$> lookupEnv "CHECK_START_DELAY"
  threadDelay (delay * 1000000)
  host <- getEnv "MSSQL_HOST"
  db <- getEnv "MSSQL_DATABASE"
  mi <- lookupEnv "AZURE_CLIENT_ID"
  expectRedirect <- (== Just "1") <$> lookupEnv "MSSQL_EXPECT_REDIRECT"
  putStrLn $ "identity: " <> maybe "system-assigned (or other credential)" ("user-assigned " <>) mi
  auth <- entraAuthentication defaultCredential
  let settings = defaultConnectSettings { csHost = host
                                        , csDatabase = db
                                        , csAuthentication = auth
                                        , csApplicationName = "mssql-simple-entra-check"
                                        , csConnectTimeout = Just 60
                                        , csConnectRetryCount = 8
                                        , csConnectRetryInterval = 15
                                        }

  forM_ [("mandatory", EncryptMandatory), ("strict", EncryptStrict)] $ \(name, enc) ->
    -- twice: the second login reuses the cached token
    forM_ [1 :: Int, 2] $ \i -> do
      putStr (name <> " #" <> show i <> ": ") >> hFlush stdout
      bracket (connectWith settings { csEncrypt = enc }) close $ \conn -> do
        [(user, ver, enc')] <- sql conn "SELECT SUSER_SNAME(), CAST(SERVERPROPERTY('ProductVersion') AS nvarchar(128)), CAST(CONNECTIONPROPERTY('encrypt_option') AS nvarchar(10))"
                               :: IO [(T.Text, T.Text, Maybe T.Text)]
        T.putStrLn $ T.intercalate "\t" [ user, ver, maybe "encrypt_option: NULL" id enc'
                                        , T.pack ("TDS 0x" <> showHex (connectionTdsVersion conn) "") ]
        -- Azure SQL Database returns NULL (it always encrypts)
        when (enc' == Just "FALSE") $ putStrLn "FAIL: the connection is not encrypted" >> exitFailure
        -- a few TDS 7.4 types round trip
        [(d, n)] <- sql conn "SELECT SYSDATETIMEOFFSET(), CAST(REPLICATE(CAST(N'x' AS nvarchar(max)), 10000) AS nvarchar(max))"
                    :: IO [(Data.Time.ZonedTime, T.Text)]
        unless (T.length n == 10000) $ putStrLn "FAIL: nvarchar(max) was cut" >> exitFailure
        putStrLn $ "  " <> show d
  -- Does the gateway redirect us? (after the logins above, so that a paused
  -- serverless database has resumed) With no redirects allowed, a redirect makes
  -- the login fail with "too many redirects".
  r <- try $ bracket (connectWith settings { csMaxRedirects = 0, csConnectRetryCount = 0 }) close (const (return ()))
  redirected <- case r of
    Right () -> return False
    Left (e :: SomeException)
      | Just (ProtocolError m) <- fromException e, "too many redirects" `T.isInfixOf` T.pack m -> return True
      | otherwise -> putStrLn ("login without redirects failed: " <> show e) >> exitFailure
  putStrLn $ "redirected by the gateway: " <> show redirected
  when (expectRedirect && not redirected) $ putStrLn "FAIL: expected a redirect" >> exitFailure

  putStrLn "OK"
