{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}

-- |
-- SQL Server client library implemented in Haskell
--
-- * 'query', 'execute', 'fold' and 'queryMultiple' run statements with named
--   parameters and convert the rows to records or tuples ('FromRow'). This is
--   the recommended API (since 0.7.1).
-- * 'sql' runs plain SQL text and 'rpc' calls stored procedures with
--   input / output parameters (the original API, unchanged).
--
-- [Usage Example (query API)](https://github.com/mitsuji/mssql-simple-example/blob/master/query/Main.hs),
-- [Usage Example (sql / rpc)](https://github.com/mitsuji/mssql-simple-example/blob/master/app/Main.hs)


module Database.MSSQLServer.Query (
                                  -- * Queries with parameters
                                  -- $use_query
                                    query
                                  , query_
                                  , execute
                                  , execute_
                                  , fold
                                  , fold_
                                  , queryMultiple
                                  , Results
                                  , nextResult
                                  , foldResult
                                  -- *** Raw results
                                  , nextResultSet
                                  , nextRow
                                  , rowsAffected
                                  , resultsOutputs
                                  -- ** Parameters
                                  , Param
                                  , (=:)
                                  , ToParam (..)
                                  , ParamValue
                                  , Varchar (..)
                                  -- ** Stored procedures and output parameters
                                  -- $use_proc
                                  , callProc
                                  , callProc_
                                  , executeWithOutputs
                                  , output
                                  , Outputs
                                  , returnStatus
                                  , outputValue
                                  -- ** Table-valued parameters
                                  -- $use_tvp
                                  , tvp
                                  , Table
                                  , ToRow (..)

                                  -- * Bulk load
                                  , bulkInsert
                                  , bulkInsertWith
                                  , BulkOptions (..)
                                  , defaultBulkOptions
                                  , BulkError (..)
                                  -- ** Rows
                                  , FromRow (..)
                                  , FromField (..)
                                  , RowParser
                                  , field
                                  , fieldNamed
                                  , genericFromRowByName
                                  , genericFromRowByNameWith
                                  , GFromRowByName
                                  , dataField
                                  -- ** Errors
                                  , SqlError (..)
                                  , ConversionError (..)
                                  , NoMoreResultSets (..)
                                  -- ** Transactions
                                  , IsolationLevel (..)
                                  , withTransactionLevel

                                  -- * SQL Text Query
                                  -- $use_sql
                                  , sql
                                    
                                  -- ** ResultSet
                                  , ResultSet (..)
                                  , Result (..)
                                  , Row (..)
                                  , Only (..)
                                  , RowCount (..)
                                  , ReturnStatus (..)

                                  -- * Streaming
                                  -- $use_proc
-- 'callProc' calls a stored procedure by name (an RPC, without
-- @sp_executesql@). Output parameters are declared with 'output' and an
-- initial value, and read from the 'Outputs' with 'outputValue':
--
-- > -- CREATE PROCEDURE dbo.AddCustomer @name nvarchar(50), @id int OUTPUT AS ...
-- > out <- callProc_ conn "dbo.AddCustomer" ["@name" =: name, output "@id" (0 :: Int32)]
-- > i <- outputValue out "@id" :: IO Int32
-- > print (returnStatus out)
--
-- The result sets of the procedure are read in the action of 'callProc'
-- with 'nextResult' / 'foldResult'.


-- $use_tvp
-- A table-valued parameter sends rows (tuples, 'Only', or records with
-- @deriving (Generic, ToRow)@) as a table of a user-defined table type:
--
-- > -- CREATE TYPE dbo.IdList AS TABLE (id int)
-- > rs <- query conn "SELECT c.* FROM customers c JOIN @ids i ON c.id = i.id"
-- >         ["@ids" =: tvp "dbo.IdList" (map Only ids)]


-- $streaming
                                  , foldSql
                                  , foldRpc

                                  -- * RPC Query
                                  -- $use_rpc
                                  , rpc
                                  
                                  -- ** RpcResponseSet
                                  , RpcResponseSet (..)
                                  , RpcResponse (..)
                                  , RpcOutputSet (..)
                                  
                                  -- ** RpcResultSet
                                  , RpcResultSet (..)
                                  , RpcResult (..)

                                  -- ** RpcQuerySet
                                  , RpcQuerySet (..)
                                  , RpcQuery (..)
                                  , RpcQueryId (..)
                                  , StoredProcedure (..)
                                  , RpcParamSet (..)
                                  , RpcParam (..)
                                  , RpcParamName

                                  -- ** Helpers for passing parameters
                                  , bitVal
                                  , tinyintVal
                                  , smallintVal
                                  , intVal
                                  , bigintVal
                                  , smallmoneyVal
                                  , moneyVal
                                  , smalldatetimeVal
                                  , datetimeVal
                                  , float24Val
                                  , realVal
                                  , float53Val
                                  , doubleVal
                                  , uniqueidentifierVal
                                  , decimalVal
                                  , numericVal
                                  , charVal
                                  , varcharVal
                                  , textVal
                                  , ncharVal
                                  , nvarcharVal
                                  , ntextVal
                                  , binaryVal
                                  , varbinaryVal
                                  , varcharMaxVal
                                  , nvarcharMaxVal
                                  , varbinaryMaxVal
                                  , imageVal

                                  , bitRef
                                  , tinyintRef
                                  , smallintRef
                                  , intRef
                                  , bigintRef
                                  , smallmoneyRef
                                  , moneyRef
                                  , smalldatetimeRef
                                  , datetimeRef
                                  , float24Ref
                                  , realRef
                                  , float53Ref
                                  , doubleRef
                                  , uniqueidentifierRef
                                  , decimalRef
                                  , numericRef
                                  , charRef
                                  , varcharRef
                                  , textRef
                                  , ncharRef
                                  , nvarcharRef
                                  , ntextRef
                                  , binaryRef
                                  , varbinaryRef
                                  , imageRef

                                  , bitDefRef
                                  , tinyintDefRef
                                  , smallintDefRef
                                  , intDefRef
                                  , bigintDefRef
                                  , smallmoneyDefRef
                                  , moneyDefRef
                                  , smalldatetimeDefRef
                                  , datetimeDefRef
                                  , float24DefRef
                                  , realDefRef
                                  , float53DefRef
                                  , doubleDefRef
                                  , uniqueidentifierDefRef
                                  , decimalDefRef
                                  , numericDefRef
                                  , charDefRef
                                  , varcharDefRef
                                  , textDefRef
                                  , ncharDefRef
                                  , nvarcharDefRef
                                  , ntextDefRef
                                  , binaryDefRef
                                  , varbinaryDefRef
                                  , imageDefRef
                                  -- * Exceptions
                                  , withTransaction
                                  , QueryError (..)
                                  ) where

import Data.Typeable(Typeable)


import qualified Data.Text as T


import Control.Exception (Exception(..),SomeException,throwIO,onException,mask,catch,evaluate)

import Database.Tds.Message

import Database.MSSQLServer.Connection (Connection)
import Database.MSSQLServer.Internal.Socket (exchange, exchangeWith, Request(..))
import Database.MSSQLServer.Query.Only
import Database.MSSQLServer.Query.Row
import Database.MSSQLServer.Query.ResultSet
import Database.MSSQLServer.Query.RpcResponseSet
import Database.MSSQLServer.Query.RpcQuerySet
import Database.MSSQLServer.Query.TokenStreamParser
import Database.MSSQLServer.Query.Param
import Database.MSSQLServer.Query.FromRow
import Database.MSSQLServer.Query.ToRow
import Database.MSSQLServer.Query.Simple

#if MIN_VERSION_mtl(2,2,1)
import Control.Monad.Except
#else
import Control.Monad.Error
runExceptT = runErrorT
#endif

data QueryError = QueryError !Info
                deriving (Show,Typeable)

instance Exception QueryError


sql :: ResultSet a => Connection -> T.Text -> IO a
sql conn query = do
  TokenStreams tss <- exchange conn $ ReqSqlBatch $ SqlBatch query

  case parse responseParser tss of
    [] -> fail "sql: failed to parse token streams"
    (Left info,_):_ -> throwIO $ QueryError info
    (Right x,_):_ -> return x

  where
    responseParser :: (ResultSet a) => Parser (Either Info a)
    responseParser = runExceptT $ resultSetParser



rpc :: (RpcQuerySet a, RpcResponseSet b) => Connection -> a -> IO b
rpc conn queries = do
  TokenStreams tss <- exchange conn $ ReqRpc $ toRpcRequest queries

  case parse rpcResponseSetParser tss of
    [] -> fail "rpc: failed to parse token streams"
    (x,_):_ -> return x



-- | Run a SQL batch and fold over the rows of its result sets as they arrive,
-- without holding the whole result in memory (at most a few packets are
-- buffered). Every result set must have the row type @r@.
--
-- An error in the batch is thrown as 'QueryError' after the end of the
-- response (rows before it have been folded). When the folding function
-- throws, or the fold is interrupted by an asynchronous exception, the
-- request is cancelled and the connection stays usable.
--
-- > total <- foldSql conn "SELECT amount FROM orders" 0 $ \acc (Only x) -> return (acc + x)
foldSql :: Row r => Connection -> T.Text -> a -> (a -> r -> IO a) -> IO a
foldSql conn query = foldResponse conn $ ReqSqlBatch $ SqlBatch query

-- | Like 'foldSql' for an RPC request, e.g. a parameterized query with
-- 'SP_ExecuteSql'. Output parameters and return values are ignored.
foldRpc :: (RpcQuerySet q, Row r) => Connection -> q -> a -> (a -> r -> IO a) -> IO a
foldRpc conn queries = foldResponse conn $ ReqRpc $ toRpcRequest queries

foldResponse :: Row r => Connection -> Request -> a -> (a -> r -> IO a) -> IO a
foldResponse conn req z f = exchangeWith conn req $ \next -> go next Nothing Nothing z
  where
    go next mcd err !acc = do
      m <- next
      case m of
        Nothing -> maybe (return acc) (throwIO . QueryError) err
        Just ts -> do
          (mcd', err', acc') <- steps ts mcd err acc
          go next mcd' err' acc'

    steps [] mcd err acc = return (mcd, err, acc)
    steps (t:ts) mcd err !acc = case t of
      TSColMetaData cmd -> steps ts ((\(ColMetaData x) -> x) <$> cmd) err acc
      TSRow rcds -> case mcd of
        Nothing -> fail "foldSql: a row without COLMETADATA"
        Just mcds -> do
          r <- evaluate $ fromListOfRawBytes mcds (rawBytes <$> rcds)
          acc' <- f acc r
          steps ts mcd err acc'
      TSError info -> steps ts mcd (maybe (Just info) Just err) acc
      _ -> steps ts mcd err acc

    rawBytes (RCDOrdinal dt) = dt
    rawBytes (RCDLarge _ _ dt) = dt


-- | Run the action in a transaction.
--
-- The transaction is committed when the action finishes, and rolled back when
-- the action (or the commit) throws an exception, including an asynchronous one.
-- The exception from the action is re-thrown; a failure of the rollback itself
-- is ignored so that it does not hide the original exception.
withTransaction :: Connection -> IO a -> IO a
withTransaction conn act = mask $ \restore -> do
  begin
  r <- restore act `onException` rollbackQuietly
  commit `onException` rollbackQuietly
  return r
    where
      begin = sql conn $ T.pack "BEGIN TRANSACTION" :: IO ()
      commit = sql conn $ T.pack "COMMIT TRANSACTION" :: IO ()
      rollback = sql conn $ T.pack "IF @@TRANCOUNT > 0 ROLLBACK TRANSACTION":: IO ()
      rollbackQuietly = rollback `catch` \e -> const (return ()) (e :: SomeException)





-- $use_query
-- Queries with named parameters, converted to records or tuples:
--
-- > {-# LANGUAGE OverloadedStrings, DeriveGeneric, DeriveAnyClass #-}
-- >
-- > data Customer = Customer { customerId :: Int, customerName :: Text, email :: Maybe Text }
-- >   deriving (Show, Generic, FromRow)
-- >
-- > findCustomers :: Connection -> Text -> IO [Customer]
-- > findCustomers conn prefix =
-- >   query conn "SELECT id, name, email FROM customers WHERE name LIKE @p + '%'" ["@p" =: prefix]
-- >
-- > rename :: Connection -> Int -> Text -> IO Int64
-- > rename conn i name =
-- >   execute conn "UPDATE customers SET name = @name WHERE id = @id" ["@id" =: i, "@name" =: name]
--
-- A request with parameters is sent as @sp_executesql@; the declarations
-- (@\\\@id bigint, \\\@name nvarchar(4000)@) come from the types of the values
-- ('ToParam'). Columns are matched to fields by position. Errors are thrown
-- as 'SqlError', values that do not convert as 'ConversionError'.
--
-- To match columns by name instead, use 'fieldNamed', or
-- 'genericFromRowByName' for a record (the names of its fields):
--
-- > instance FromRow Customer where
-- >   fromRow = genericFromRowByNameWith (\f -> if f == "email" then f else drop 8 f)


-- $streaming
-- 'sql' and 'rpc' read the whole response before converting it. For large
-- results, 'foldSql' and 'foldRpc' process the rows as they arrive:
--
-- > import qualified Data.Text as T
-- >
-- > exportCsv :: Connection -> Handle -> IO Int
-- > exportCsv conn h =
-- >   foldSql conn "SELECT id, name FROM customers" 0 $ \n (i, name) -> do
-- >     hPutStrLn h (show (i :: Int) <> "," <> T.unpack name)
-- >     return (n + 1)


-- $use_sql
-- A 'sql' function accepts valid 'Connection' and SQL text.
-- And the expression could be evaluated as a instance of 'ResultSet' type class.
--
-- A 'Row' represents a record included in a query result.
-- Also list of 'Row' is a instance of 'ResultSet'.
-- So the result of select query could be obtained as follows.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- >
-- > import Database.MSSQLServer.Connection
-- > import Database.MSSQLServer.Query
-- >
-- > sql_select1 :: Connection -> IO Int
-- > sql_select1 conn = do
-- >     [Only i] <- sql conn "SELECT 2 + 2" :: IO [Only Int]
-- >     return i
--
-- In SQL , uncomputable expression could be evaluated as NULL.
-- In that case, 'Maybe' type could be used.
--
-- > sql_select2 :: Connection -> IO (Maybe Int)
-- > sql_select2 conn = do
-- >     [Only mi] <- sql conn "SELECT 6 / 2" :: IO [Only (Maybe Int)]
-- >     return mi
--
-- > sql_select3 :: Connection -> IO (Maybe Int)
-- > sql_select3 conn = do
-- >     [Only mi] <- sql conn "SELECT 6 / 0" :: IO [Only (Maybe Int)]
-- >     return mi
--
-- The result of select query from SQL table could be obtained as follows.
-- A member of tuple must be a instance of 'Data' type class
-- and convertible with the SQL data type of a SQL table column.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- >
-- > import Database.MSSQLServer.Connection
-- > import Database.MSSQLServer.Query
-- >
-- > import qualified Data.Text.Lazy as LT
-- > import Database.Tds.Message
-- > import Data.Time (UTCTime(..))
-- >
-- > sql_select4 :: Connection -> IO [(Int,String,LT.Text,Money,UTCTime,Maybe UTCTime,Maybe UTCTime)]
-- > sql_select4 conn = sql conn "SELECT * FROM TSome ORDER BY somePrice"
--
-- Any type could be a instance of 'Row' and used as the result of select query as follows.
--
-- > {-# LANGUAGE BangPatterns #-}
-- >
-- > data Some = Some { someID :: Int
-- >                  , someTitle :: LT.Text
-- >                  , someContent :: LT.Text
-- >                  , somePrice :: Money
-- >                  , someCreated:: UTCTime
-- >                  , someModified:: Maybe UTCTime
-- >                  , someDeleted:: Maybe UTCTime
-- >                  }
-- >           deriving (Show)
-- >
-- > instance Row Some where
-- >   fromListOfRawBytes [m1,m2,m3,m4,m5,m6,m7] [b1,b2,b3,b4,b5,b6,b7] = Some d1 d2 d3 d4 d5 d6 d7
-- >     where
-- >       !d1 = fromRawBytes (mcdTypeInfo m1) b1
-- >       !d2 = fromRawBytes (mcdTypeInfo m2) b2
-- >       !d3 = fromRawBytes (mcdTypeInfo m3) b3
-- >       !d4 = fromRawBytes (mcdTypeInfo m4) b4
-- >       !d5 = fromRawBytes (mcdTypeInfo m5) b5
-- >       !d6 = fromRawBytes (mcdTypeInfo m6) b6
-- >       !d7 = fromRawBytes (mcdTypeInfo m7) b7
-- >
-- >       mcdTypeInfo :: MetaColumnData -> TypeInfo
-- >       mcdTypeInfo (MetaColumnData _ _ ti _ _) = ti
-- >
-- >   fromListOfRawBytes _ _ = error "fromListOfRawBytes: List length must be 7"
-- >
-- > sql_select5 :: Connection -> IO [Some]
-- > sql_select5 conn = sql conn "SELECT TOP 10 * FROM TSome ORDER BY somePrice DESC"
--
-- 'Row' is also a instance of 'Result' and tuple of 'Result' is a instance of 'ResultSet'.
-- So the result of multiple SQL query could be obtained simultaneously as follows.
--
-- > import Data.Monoid (mconcat)
-- >
-- > sql_select6 :: Connection -> IO ([Some],[Some])
-- > sql_select6 conn =
-- >   sql conn $ mconcat ["SELECT * FROM TSome WHERE someID < 8 ORDER BY someID;",
-- >                       "SELECT * FROM TSome WHERE 8 <= someID AND someID < 12 ORDER BY someID DESC;"]
--
-- 'RowCount' is a instance of 'ResultSet'.
-- So the count of SQL table record affected with the SQL query could be obtained as follows.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- >
-- > import Database.MSSQLServer.Connection
-- > import Database.MSSQLServer.Query
-- >
-- > sql_count1 :: Connection -> IO Int
-- > sql_count1 conn = do
-- >   RowCount rc <- sql conn "UPDATE TSome SET somePrice = somePrice + 100 WHERE someID < 5"
-- >   return rc
--
-- Also () is a instance of 'ResultSet'.
-- So the result of SQL query could be discarded as follows.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- >
-- > import Database.MSSQLServer.Connection
-- > import Database.MSSQLServer.Query
-- >
-- > sql_discard1 :: Connection -> IO ()
-- > sql_discard1 conn = sql conn "UPDATE TSome SET somePrice = somePrice + 100 WHERE someID < 5"
--
-- Even DROP/CREATE TABLE statement could be executed as follows when your account has privileges.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- > {-# LANGUAGE QuasiQuotes #-}
-- >
-- > import Database.MSSQLServer.Connection
-- > import Database.MSSQLServer.Query
-- > import Text.RawString.QQ (r)
-- >
-- > sql_create_table1 :: Connection -> IO ()
-- > sql_create_table1 conn = do
-- >   sql conn "DROP TABLE TSome" :: IO ()
-- >   sql conn [r|
-- > CREATE TABLE TSome (
-- > 	someID int IDENTITY(1,1) NOT NULL,
-- > 	someTitle nvarchar(40) NOT NULL,
-- > 	someContent ntext NOT NULL,
-- > 	somePrice money NOT NULL,
-- > 	someCreated datetime NOT NULL,
-- > 	someModified datetime NULL,
-- > 	someDeleted datetime NULL,
-- >
-- > 	CONSTRAINT PK_TSome PRIMARY KEY CLUSTERED (
-- > 		someID ASC
-- > 	)
-- > 	WITH (
-- > 		PAD_INDEX  = OFF,
-- > 		STATISTICS_NORECOMPUTE  = OFF,
-- > 		IGNORE_DUP_KEY = OFF,
-- > 		ALLOW_ROW_LOCKS  = ON,
-- > 		ALLOW_PAGE_LOCKS  = ON
-- > 	) ON [PRIMARY]
-- >
-- > ) ON [PRIMARY] TEXTIMAGE_ON [PRIMARY]
-- > |]
--
-- INSERT batch could be executed within transaction as follows.
--
-- > sql_insert1 :: Connection -> IO ()
-- > sql_insert1 conn = sql conn [r|
-- > BEGIN TRAN;
-- > INSERT INTO TSome(someTitle,someContent,somePrice,someCreated) VALUES('title','content',12345.60,GETDATE());
-- > INSERT INTO TSome(someTitle,someContent,somePrice,someCreated) VALUES('title','content',12345.60,GETDATE());
-- > INSERT INTO TSome(someTitle,someContent,somePrice,someCreated) VALUES('title','content',12345.60,GETDATE());
-- > INSERT INTO TSome(someTitle,someContent,somePrice,someCreated) VALUES('title','content',12345.60,GETDATE());
-- > COMMIT TRAN;
-- > |]
-- >
--
-- 'ReturnStatus' is a instance of 'ResultSet'.
-- So when a stored procedure executed in SQL text, Return status of the execution could be obtained as follows.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- >
-- > import Database.MSSQLServer.Connection
-- > import Database.MSSQLServer.Query
-- >
-- > sql_status1 :: Connection -> IO Int
-- > sql_status1 conn = do
-- >   ReturnStatus rets <- sql conn "EXEC SP_Input1 @Val1=3"
-- >   return rets


-- $use_rpc
-- Stored procedure RPC could be executed as follows.
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- >
-- > import Database.MSSQLServer.Connection
-- > import Database.MSSQLServer.Query
-- >
-- > import qualified Data.Text as T
-- > import Data.Word (Word16)
-- >
-- > rpc_sql_select1 :: Connection -> IO (RpcResponse () [Some])
-- > rpc_sql_select1 conn = rpc conn $
-- >                        RpcQuery ("sp_executesql"::T.Text) $ nvarcharVal "" (Just "SELECT * FROM TSome")
--
-- There several ways provided for specify stored procedures.
-- See ProcID section of [\[MS-TDS\] 2.2.6.6 RPC Request](https://docs.microsoft.com/en-us/openspecs/windows_protocols/ms-tds/619c43b6-9495-4a58-9e49-a4950db245b3).
--
-- > rpc_sql_select2 :: Connection -> Int -> IO (RpcResponse () [Some])
-- > rpc_sql_select2 conn max = rpc conn $ RpcQuery SP_ExecuteSql
-- >                            ( nvarcharVal "" (Just "SELECT * FROM TSome WHERE someID < @Max")
-- >                            , nvarcharVal "" (Just "@Max Int")
-- >                            , intVal "" (Just max)
-- >                            )
--
-- > rpc_sql_select3 :: Connection -> Int -> Int -> IO (RpcResponse () [Some])
-- > rpc_sql_select3 conn min max = rpc conn $ RpcQuery (0xa::Word16)
-- >                                ( nvarcharVal "" (Just "SELECT * FROM TSome WHERE @Min < someID AND someID < @Max")
-- >                                , nvarcharVal "" (Just "@Min Int, @Max Int")
-- >                                , intVal "@Min" (Just min)
-- >                                , intVal "@Max" (Just max)
-- >                                )
