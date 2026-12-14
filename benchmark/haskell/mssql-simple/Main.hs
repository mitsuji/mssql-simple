{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The mssql-simple benchmarks.
--
--   mssql-simple-bench select      N  read dbo.employees on N connections
--   mssql-simple-bench insert      N  insert 1000 rows on each, one statement
--                                     a row (execute: sp_executesql)
--   mssql-simple-bench insert-tvp  N  the 1000 rows in one statement, as a
--                                     table-valued parameter
--   mssql-simple-bench bulk        N  the 1000 rows with bulkInsert (Bulk Load)
--
-- The inserts run in a transaction and commit at the end.
module Main (main) where

import Control.Monad (forM_, unless, void)
import Data.Fixed (Fixed, HasResolution (..))
import Data.Int (Int16, Int32, Int64)
import Data.Text (Text)
import qualified Data.Text.Encoding as T
import Data.Time (Day, LocalTime)
import GHC.Generics (Generic)
import System.Environment (getArgs)
import System.Exit (die)

import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query

import Bench

-- | Four decimal places, the scale of the decimal(18,4) column.
data E4

instance HasResolution E4 where
  resolution _ = 10000

-- | A row of dbo.inserts (and of the table type dbo.insert_row).
data InsertRow = InsertRow
  { c01 :: !Int32, c02 :: !Int64, c03 :: !Int16, c04 :: !Bool, c05 :: !Double
  , c06 :: !(Fixed E4), c07 :: !Text, c08 :: !(Maybe Text), c09 :: !Varchar
  , c10 :: !Day, c11 :: !LocalTime, c12 :: !(Maybe Int32)
  } deriving (Generic)

instance ToRow InsertRow

insertRow :: Int -> Int -> InsertRow
insertRow t i = InsertRow
  { c01 = v01 v, c02 = v02 v, c03 = v03 v, c04 = v04 v, c05 = v05 v
  , c06 = fromRational (v06 v), c07 = v07 v, c08 = v08 v
  , c09 = Varchar (T.encodeUtf8 (v09 v)), c10 = v10 v, c11 = v11 v, c12 = v12 v
  }
  where v = insertValues t i

columns :: [Text]
columns = ["c01", "c02", "c03", "c04", "c05", "c06", "c07", "c08", "c09", "c10", "c11", "c12"]

-- | select: every column of every row is converted to a Haskell value.
selectWork :: Int -> Connection -> IO ()
selectWork _ conn = do
  n <- fold_ conn "SELECT * FROM dbo.employees" (0 :: Int) $
    \acc (_ :: (Int32, Day, Text, Text, Text, Day)) -> return $! acc + 1
  unless (n == 300024) $ die "select: wrong number of rows"

selectRawWork :: Int -> Connection -> IO ()
selectRawWork _ conn = do
  n <- queryMultiple conn "SELECT * FROM dbo.employees" [] $ \rs -> do
    _ <- nextResultSet rs
    let go !k = nextRow rs >>= maybe (return k) (\_ -> go (k + 1))
    go (0 :: Int)
  unless (n == 300024) $ die "select: wrong number of rows"

insertWork :: Int -> Connection -> IO ()
insertWork t conn = withTransaction conn $
  forM_ [0 .. insertRows - 1] $ \i -> do
    let r = insertRow t i
    void $ execute conn
      "INSERT INTO dbo.inserts (c01, c02, c03, c04, c05, c06, c07, c08, c09, c10, c11, c12) \
      \VALUES (@c01, @c02, @c03, @c04, @c05, @c06, @c07, @c08, @c09, @c10, @c11, @c12)"
      [ "@c01" =: c01 r, "@c02" =: c02 r, "@c03" =: c03 r, "@c04" =: c04 r
      , "@c05" =: c05 r, "@c06" =: c06 r, "@c07" =: c07 r, "@c08" =: c08 r
      , "@c09" =: c09 r, "@c10" =: c10 r, "@c11" =: c11 r, "@c12" =: c12 r ]

insertTvpWork :: Int -> Connection -> IO ()
insertTvpWork t conn = withTransaction conn $
  void $ execute conn "INSERT INTO dbo.inserts SELECT * FROM @rows"
    ["@rows" =: tvp "dbo.insert_row" (map (insertRow t) [0 .. insertRows - 1])]

bulkWork :: Int -> Connection -> IO ()
bulkWork t conn = withTransaction conn $ do
  n <- bulkInsert conn "dbo.inserts" columns (map (insertRow t) [0 .. insertRows - 1])
  unless (n == fromIntegral insertRows) $ die "bulk: wrong number of rows"

main :: IO ()
main = do
  args <- getArgs
  (work, n) <- case args of
    [b, n] | Just w <- lookup b benchmarks -> return (w, read n)
    _ -> die "usage: mssql-simple-bench select|insert|insert-tvp|bulk THREADS"
  host <- envOr "MSSQL_HOST" "localhost"
  port <- envOr "MSSQL_PORT" "1433"
  user <- envOr "MSSQL_USER" "sa"
  pass <- envOr "MSSQL_PASSWORD" ""
  tls <- benchTls
  let settings = defaultConnectSettings
        { csHost = host
        , csPort = read port
        , csDatabase = "bench"
        , csAuthentication = SqlPassword user pass
        , csEncrypt = if tls then EncryptMandatory else EncryptOptional
        , csTrustServerCertificate = True
        }
  run n (connectWith settings) close work
  where
    benchmarks =
      [ ("select", selectWork)
      , ("select-raw", selectRawWork)
      , ("insert", insertWork)
      , ("insert-tvp", insertTvpWork)
      , ("bulk", bulkWork) ]
