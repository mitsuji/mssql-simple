{-# LANGUAGE OverloadedStrings #-}
-- | Microsoft Entra ID authentication with mssql-simple-entra. CI builds
-- this program but does not run it (it needs Azure SQL): set
-- MSSQL_ENTRA_HOST and MSSQL_ENTRA_DATABASE to run it, with a credential
-- of the environment (az login, a managed identity, ...).
-- The parts between "-- snippet:NAME" and "-- end" are shown on the site.
module Main (main) where

import Control.Exception (bracket, catch, throwIO)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Logger (runNoLoggingT)
import qualified Data.Text as T
import System.Environment (lookupEnv)

import qualified Database.HDBC as HDBC
import qualified Database.HDBC.MSSQL as HDBC
import qualified Database.Persist.MSSQL as Persist
import Database.Persist.Sql (Single (..), rawSql, runSqlPool)

-- snippet:imports
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Entra
import Database.MSSQLServer.Query
-- end

-- snippet:quickstart
-- entraAuthentication gets a token from the credential and caches it; a
-- new token is requested 5 minutes before it expires. Make it once, and
-- use it for every connection (a pool included).
azureSettings :: String -> String -> IO ConnectSettings
azureSettings host database = do
  auth <- entraAuthentication defaultCredential
  return defaultConnectSettings
    { csHost = host                -- "myserver.database.windows.net"
    , csDatabase = database
    , csAuthentication = auth
    }

whoAmI :: ConnectSettings -> IO T.Text
whoAmI settings =
  bracket (connectWith settings) close $ \conn -> do
    [Only name] <- query_ conn "SELECT SUSER_SNAME()"
    return name
-- end

-- snippet:sources
-- A credential of its own, instead of trying them in turn:
userAssigned, development, servicePrincipal, mine :: TokenSource
-- the user-assigned managed identity of this client ID
userAssigned = managedIdentity (Just "00000000-0000-0000-0000-000000000000")
-- the account of az login
development = azureCli
-- an app registration with a secret: tenant ID, client ID, secret
servicePrincipal = clientSecret "<tenant id>" "<client id>" "<secret>"
-- the managed identity on Azure, else az login
mine = chain
  [ ("managed identity", return (Just (managedIdentity Nothing)))
  , ("azure cli", return (Just azureCli))
  ]
-- end

-- snippet:settings
-- Settings for Azure SQL: the serverless tier may be resuming at the first
-- login (error 40613), so retry the login longer.
productionSettings :: Authentication -> ConnectSettings
productionSettings auth = defaultConnectSettings
  { csHost = "myserver.database.windows.net"
  , csDatabase = "mydb"
  , csAuthentication = auth
  , csApplicationName = "my-app"     -- shown in sys.dm_exec_sessions
  , csConnectRetryCount = 8          -- default 2
  , csConnectRetryInterval = 15      -- seconds, default 5
  }
-- end

-- snippet:other-libraries
-- HDBC-mssql and persistent-mssql take the same ConnectSettings.
withHdbc :: ConnectSettings -> IO [[HDBC.SqlValue]]
withHdbc settings =
  bracket (HDBC.connectMSSQL settings) HDBC.disconnect $ \conn ->
    HDBC.quickQuery' conn "SELECT SUSER_SNAME()" []

withPersistent :: ConnectSettings -> IO [Single T.Text]
withPersistent settings =
  runNoLoggingT $ Persist.withMSSQLPool settings 4 $ \pool ->
    liftIO $ runSqlPool (rawSql "SELECT SUSER_SNAME()" []) pool
-- end

-- snippet:errors
-- EntraError: no token (every credential of the chain failed, with the
-- reason of each). AuthError: the server refused the login (18456: the
-- identity has no user in the database).
reportErrors :: IO a -> IO a
reportErrors act =
  act `catch` (\(EntraError msg) -> putStrLn ("no token:\n" ++ msg) >> throwIO (EntraError msg))
      `catch` (\e@(AuthError info) -> putStrLn ("login failed: " ++ show info) >> throwIO e)
-- end

main :: IO ()
main = do
  mhost <- lookupEnv "MSSQL_ENTRA_HOST"
  mdb <- lookupEnv "MSSQL_ENTRA_DATABASE"
  case (,) <$> mhost <*> mdb of
    Nothing -> putStrLn "entra-example: MSSQL_ENTRA_HOST / MSSQL_ENTRA_DATABASE are not set; skipped"
    Just (host, db) -> reportErrors $ do
      s <- azureSettings host db
      name <- whoAmI s
      putStrLn ("mssql-simple: " ++ T.unpack name)
      h <- withHdbc s
      putStrLn ("HDBC-mssql: " ++ show h)
      p <- withPersistent s
      putStrLn ("persistent-mssql: " ++ show (map unSingle p))
      -- the other credentials and settings are only shown
      let _ = (userAssigned, development, servicePrincipal, mine, productionSettings)
      putStrLn "entra-example: OK"
