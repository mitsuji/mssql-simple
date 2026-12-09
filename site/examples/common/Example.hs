{-# LANGUAGE OverloadedStrings #-}
-- | What the examples share and the site does not show: the connection
-- settings of the environment (CI) and the example table.
module Example (fromEnvironment, prepareDatabase, check) where

import Control.Exception (bracket)
import Control.Monad (unless)
import Data.Maybe (isNothing)
import qualified Data.Text as T
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query

-- | The settings of an example, with the server of MSSQL_HOST, MSSQL_PORT,
-- MSSQL_USER, MSSQL_PASSWORD and MSSQL_CA_FILE when they are set.
fromEnvironment :: ConnectSettings -> IO ConnectSettings
fromEnvironment s = do
  host <- lookupEnv "MSSQL_HOST"
  port <- lookupEnv "MSSQL_PORT"
  user <- lookupEnv "MSSQL_USER"
  pass <- lookupEnv "MSSQL_PASSWORD"
  ca   <- lookupEnv "MSSQL_CA_FILE"
  let (u0, p0) = case csAuthentication s of
        SqlPassword u p -> (u, p)
        _ -> ("sa", "")
  return s { csHost = maybe (csHost s) id host
           , csPort = maybe (csPort s) read port
           , csAuthentication = SqlPassword (maybe u0 id user) (maybe p0 id pass)
           , csCAFile = maybe (csCAFile s) Just ca
           , csTrustServerCertificate = csTrustServerCertificate s && isNothing ca
           }

-- | Create the database of the settings (in master) when it does not exist,
-- and the example table, empty.
prepareDatabase :: ConnectSettings -> IO ()
prepareDatabase s = do
  let db = T.pack (csDatabase s)
  bracket (connectWith s { csDatabase = "master" }) close $ \conn ->
    execute_ conn ("IF DB_ID(N'" <> db <> "') IS NULL CREATE DATABASE [" <> db <> "]") >> return ()
  bracket (connectWith s) close $ \conn -> do
    -- dbo.notes is made by the persistent example (by migration).
    _ <- execute_ conn "DROP TABLE IF EXISTS dbo.notes"
    _ <- execute_ conn "DROP TABLE IF EXISTS dbo.customers"
    _ <- execute_ conn (T.unlines
      [ "CREATE TABLE dbo.customers ("
      , "  id         int IDENTITY(1,1) PRIMARY KEY,"
      , "  name       nvarchar(100) NOT NULL,"
      , "  email      nvarchar(200) NULL,"
      , "  created_at datetime2 NOT NULL DEFAULT SYSUTCDATETIME()"
      , ")" ])
    return ()

-- | Fail the example when a result is not the expected one.
check :: (Eq a, Show a) => String -> a -> a -> IO ()
check what expected actual = unless (expected == actual) $ do
  putStrLn (what ++ ": expected " ++ show expected ++ ", got " ++ show actual)
  exitFailure
