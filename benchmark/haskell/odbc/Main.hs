{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The benchmarks of the odbc package (Database.ODBC.SQLServer), over the
-- Microsoft ODBC Driver for SQL Server (or BENCH_ODBC_DRIVER).
--
--   odbc-bench select  N  read dbo.employees on N connections at once
--   odbc-bench insert  N  insert 1000 rows on each, one statement a row (the
--                         package sends text as parameters and writes the
--                         other values into the SQL text)
--
-- The inserts run in a transaction and commit at the end.
module Main (main) where

import Control.Monad (forM_, unless)
import Data.Int (Int32)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day)
import System.Environment (getArgs)
import System.Exit (die)

import Database.ODBC.SQLServer

import Bench

-- | select: every column of every row is converted to a Haskell value.
selectWork :: Int -> Connection -> IO ()
selectWork _ conn = do
  n <- stream conn "SELECT * FROM dbo.employees"
    (\acc (_ :: (Int, Day, Text, Text, Text, Day)) -> return (Continue (acc + 1))) (0 :: Int)
  unless (n == 300024) $ die "select: wrong number of rows"

insertWork :: Int -> Connection -> IO ()
insertWork t conn = do
  exec conn "BEGIN TRANSACTION"
  forM_ [0 .. insertRows - 1] $ \i -> do
    let v = insertValues t i
    exec conn $
      "INSERT INTO dbo.inserts (c01, c02, c03, c04, c05, c06, c07, c08, c09, c10, c11, c12) VALUES ("
      <> toSql (v01 v) <> ", " <> toSql (fromIntegral (v02 v) :: Int) <> ", "
      <> toSql (v03 v) <> ", " <> toSql (v04 v) <> ", " <> toSql (v05 v) <> ", "
      <> toSql (fromRational (v06 v) :: Double) <> ", " <> toSql (v07 v) <> ", "
      <> toSql (v08 v) <> ", " <> toSql (v09 v) <> ", " <> toSql (v10 v) <> ", "
      <> toSql (Datetime2 (v11 v)) <> ", " <> toSql (v12 v :: Maybe Int32) <> ")"
  exec conn "COMMIT"

main :: IO ()
main = do
  args <- getArgs
  (work, n) <- case args of
    [b, n] | Just w <- lookup b benchmarks -> return (w, read n)
    _ -> die "usage: odbc-bench select|insert THREADS"
  driver <- envOr "BENCH_ODBC_DRIVER" "ODBC Driver 18 for SQL Server"
  host <- envOr "MSSQL_HOST" "localhost"
  port <- envOr "MSSQL_PORT" "1433"
  user <- envOr "MSSQL_USER" "sa"
  pass <- envOr "MSSQL_PASSWORD" ""
  tls <- benchTls
  let connStr = T.pack $ concat
        [ "Driver={", driver, "};Server=", host, ",", port, ";Database=bench;UID=", user
        , ";PWD=", pass, ";Encrypt=", if tls then "yes" else "no", ";TrustServerCertificate=yes" ]
  run n (connect connStr) close work
  where
    benchmarks = [("select", selectWork), ("insert", insertWork)]
