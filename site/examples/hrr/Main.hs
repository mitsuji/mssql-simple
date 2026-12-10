{-# LANGUAGE OverloadedStrings #-}
-- | HRR (relational-query) on HDBC-mssql: typed queries, insert, update,
-- delete. The parts between "-- snippet:NAME" and "-- end" are shown on the
-- site.
module Main (main) where

import Control.Exception (bracket)
import Data.Text (Text)

-- snippet:imports
import Data.Int (Int32)
import Database.HDBC (commit, disconnect)
import Database.HDBC.MSSQL
import Database.HDBC.Record (runDelete, runInsert, runQuery', runUpdate)
import Database.Relational
import Database.Relational.Type (unsafeTypedDelete)

import Customers (Customers (..), customers)
import qualified Customers as C
-- end

import Example

-- snippet:connect
-- optLastInsertId: HRR's INSERT returns no id; lastInsertId gives it.
withConnection :: ConnectSettings -> (Connection -> IO a) -> IO a
withConnection settings =
  bracket (connectMSSQLWith defaultOptions { optLastInsertId = True } settings) disconnect
-- end

-- snippet:select
-- A relation with a placeholder (the prefix), run with runQuery'.
byPrefix :: Relation Text Customers
byPrefix = relation' $ placeholder $ \prefix -> do
  c <- query customers
  wheres $ c ! C.name' `like'` prefix
  asc $ c ! C.id'
  return c

searchCustomers :: Connection -> Text -> IO [Customers]
searchCustomers conn prefix =
  runQuery' conn (relationalQuery byPrefix) (prefix <> "%")
-- end

-- snippet:select-one
byId :: Relation Int32 Customers
byId = relation' $ placeholder $ \i -> do
  c <- query customers
  wheres $ c ! C.id' .=. i
  return c

findCustomer :: Connection -> Int32 -> IO (Maybe Customers)
findCustomer conn i = do
  rows <- runQuery' conn (relationalQuery byId) i
  return $ case rows of
    [c] -> Just c
    _   -> Nothing
-- end

-- snippet:project
-- Select only some columns: the result is a tuple.
namesAndEmails :: Relation () (Text, Maybe Text)
namesAndEmails = relation $ do
  c <- query customers
  wheres $ isJust (c ! C.email')
  asc $ c ! C.id'
  return (c ! C.name' >< c ! C.email')
-- end

-- snippet:insert
-- Insert the columns name and email (id and created_at are set by the
-- table), then read the IDENTITY value.
addCustomer :: Connection -> Text -> Maybe Text -> IO (Maybe Integer)
addCustomer conn name email = do
  _ <- runInsert conn (insert (C.name' >< C.email')) (name, email)
  lastInsertId conn
-- end

-- snippet:tsql
-- SQL Server does not accept HRR's UPDATE tbl T0 SET ... and
-- DELETE FROM tbl T0 ...: declare the alias in FROM instead.
tsqlUpdate :: Update p -> Update p
tsqlUpdate u = unsafeTypedUpdate $ case words (untypeUpdate u) of
  "UPDATE" : tbl : alias : "SET" : rest ->
    let (sets, cond) = break (== "WHERE") rest
     in unwords (["UPDATE", alias, "SET"] ++ sets ++ ["FROM", tbl, alias] ++ cond)
  _ -> untypeUpdate u

tsqlDelete :: Delete p -> Delete p
tsqlDelete d = unsafeTypedDelete $ case words (untypeDelete d) of
  "DELETE" : "FROM" : tbl : alias : rest -> unwords (["DELETE", alias, "FROM", tbl, alias] ++ rest)
  _ -> untypeDelete d
-- end

-- snippet:update
-- The placeholder is a pair: (new email, id).
changeEmail :: Update (Maybe Text, Int32)
changeEmail = tsqlUpdate . update $ \c -> do
  (ph, ()) <- placeholder $ \v -> do
    C.email' <-# v ! fst'
    wheres $ c ! C.id' .=. v ! snd'
  return ph
-- end

-- snippet:delete
removeCustomer :: Delete Int32
removeCustomer = tsqlDelete . delete $ \c -> do
  (ph, ()) <- placeholder $ \i -> wheres $ c ! C.id' .=. i
  return ph
-- end

main :: IO ()
main = do
  s <- fromEnvironment settings
  prepareDatabase s
  withConnection s $ \conn -> do
    -- snippet:run
    alice <- addCustomer conn "Alice" (Just "alice@example.com")
    bob <- addCustomer conn "Bob" Nothing
    n <- runUpdate conn changeEmail (Just "bob@example.com", 2)
    d <- runDelete conn removeCustomer 1
    commit conn
    -- end
    check "ids" (Just 1, Just 2) (alice, bob)
    check "updated, deleted" (1, 1) (n, d)
    Just b <- findCustomer conn 2
    check "found" ("Bob", Just "bob@example.com") (name b, email b)
    none <- findCustomer conn 1
    check "deleted" Nothing (fmap name none)
    _ <- addCustomer conn "Carol" (Just "carol@example.com")
    cs <- searchCustomers conn "C"
    check "search" ["Carol"] (map name cs)
    ps <- runQuery' conn (relationalQuery namesAndEmails) ()
    commit conn
    check "project" [("Bob", Just "bob@example.com"), ("Carol", Just "carol@example.com")] ps
  putStrLn "hrr-example: OK"
  where
    settings = defaultConnectSettings
      { csHost = "localhost"
      , csDatabase = "example"
      , csAuthentication = SqlPassword "sa" "<YourStrong@Passw0rd>"
      , csTrustServerCertificate = True
      }
