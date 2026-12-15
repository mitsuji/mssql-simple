{-# OPTIONS_HADDOCK hide #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The query API: 'query', 'execute', 'fold', 'queryMultiple'.
module Database.MSSQLServer.Query.Simple ( query
                                         , query_
                                         , execute
                                         , execute_
                                         , fold
                                         , fold_
                                         , queryMultiple
                                         , Results
                                         , nextResult
                                         , foldResult
                                         , nextResultSet
                                         , nextRow
                                         , rowsAffected
                                         , resultsOutputs
                                         , callProc
                                         , callProc_
                                         , executeWithOutputs
                                         , Outputs
                                         , returnStatus
                                         , outputValue
                                         , SqlError (..)
                                         , NoMoreResultSets (..)
                                         , IsolationLevel (..)
                                         , withTransactionLevel
                                         , bulkInsert
                                         , bulkInsertWith
                                         , BulkOptions (..)
                                         , defaultBulkOptions
                                         , BulkError (..)
                                         ) where

import Control.Exception (Exception, throwIO, mask, onException, catch, SomeException)
import Control.Monad (void, when)
import Data.List (zip4)
import Data.Bits ((.&.))
import Data.IORef
import Data.Int (Int64)
import Data.Proxy (Proxy(..))
import qualified Data.Text as T
import Data.Typeable (Typeable, typeRep)

import Database.Tds.Message

import Database.MSSQLServer.Connection (Connection)
import Database.MSSQLServer.Internal.Socket (exchangeWith, Request(..))
import Database.MSSQLServer.Query.Param
import Database.MSSQLServer.Query.FromRow
import Database.MSSQLServer.Query.ToRow (ToRow, tvp)
import Database.MSSQLServer.Query.Bulk


-- | Errors returned by the server for a request of the query API.
data SqlError = SqlError
  { sqlErrorNumber    :: !Int     -- ^ e.g. 2627 (unique constraint)
  , sqlErrorState     :: !Int
  , sqlErrorSeverity  :: !Int     -- ^ class
  , sqlErrorMessage   :: !T.Text
  , sqlErrorServer    :: !T.Text
  , sqlErrorProcedure :: !T.Text
  , sqlErrorLine      :: !Int
  , sqlErrorAll       :: ![Info]  -- ^ every ERROR of the request; the fields above are the first
  } deriving (Show, Typeable)
instance Exception SqlError

sqlError :: [Info] -> SqlError
sqlError infos@(Info n st cl msg srv pr ln : _) =
  SqlError (fromIntegral n) (fromIntegral st) (fromIntegral cl) msg srv pr (fromIntegral ln) infos
sqlError [] = SqlError 0 0 0 "" "" "" 0 []

-- | 'nextResult' or 'foldResult' was called after the last result set.
data NoMoreResultSets = NoMoreResultSets
                      deriving (Show, Typeable)
instance Exception NoMoreResultSets


-- | The response of a request, read result set by result set.
data Results = Results { rNext   :: IO (Maybe [TokenStream])
                       , rBuf    :: IORef [TokenStream]
                       , rEnded  :: IORef Bool
                       , rErrors :: IORef [Info]   -- ^ in reverse order
                       , rCount  :: IORef Int64
                       , rOutputs :: IORef [ReturnValue]  -- ^ in reverse order
                       , rStatus :: IORef (Maybe Int)
                       }

request :: T.Text -> [Param] -> Request
request stmt [] = ReqSqlBatch (SqlBatch stmt)
request stmt ps = ReqRpc (executeSqlRequest stmt ps)

-- | Run a request; when the action returns, the rest of the response is read
-- and the errors are thrown as 'SqlError'.
withResults :: Connection -> Request -> (Results -> IO a) -> IO a
withResults conn req act = exchangeWith conn req $ \next -> do
  rs <- Results next <$> newIORef [] <*> newIORef False <*> newIORef [] <*> newIORef 0
                     <*> newIORef [] <*> newIORef Nothing
  r <- act rs
  drainAll rs
  throwErrors rs
  return r

throwErrors :: Results -> IO ()
throwErrors rs = do
  errs <- readIORef (rErrors rs)
  case errs of
    [] -> return ()
    _ -> throwIO $ sqlError (reverse errs)

nextToken :: Results -> IO (Maybe TokenStream)
nextToken rs = do
  buf <- readIORef (rBuf rs)
  case buf of
    t : ts -> do
      writeIORef (rBuf rs) ts
      record t
      return (Just t)
    [] -> do
      ended <- readIORef (rEnded rs)
      if ended then return Nothing else do
        m <- rNext rs
        case m of
          Nothing -> writeIORef (rEnded rs) True >> return Nothing
          Just ts -> writeIORef (rBuf rs) ts >> nextToken rs
  where
    record (TSError i) = modifyIORef' (rErrors rs) (i :)
    record (TSDone d) = count d
    record (TSDoneInProc d) = count d
    record (TSReturnValue v) = modifyIORef' (rOutputs rs) (v :)
    record (TSReturnStatus st) = writeIORef (rStatus rs) (Just (fromIntegral st))
    record _ = return ()
    -- DONE_COUNT: the row count is valid
    count (Done st _ n) | st .&. 0x10 /= 0 = modifyIORef' (rCount rs) (+ fromIntegral n)
                        | otherwise = return ()

drainAll :: Results -> IO ()
drainAll rs = nextToken rs >>= maybe (return ()) (const (drainAll rs))

-- | Go to the next result set: its columns, or 'Nothing' at the end of the
-- response. The rest of the current result set, if any, is skipped.
-- With 'nextRow', this reads results of any shape (e.g. for a driver of a
-- generic database interface).
nextResultSet :: Results -> IO (Maybe [MetaColumnData])
nextResultSet rs = do
  m <- nextToken rs
  case m of
    Nothing -> return Nothing
    Just (TSColMetaData (Just (ColMetaData mcds))) -> return (Just mcds)
    Just _ -> nextResultSet rs

-- | The values of the next row of the current result set, or 'Nothing' at
-- its end (after 'nextResultSet').
nextRow :: Results -> IO (Maybe [RawBytes])
nextRow rs = do
  m <- nextToken rs
  case m of
    Nothing -> return Nothing
    Just t -> case t of
      TSRow rcds -> return (Just (map rowValue rcds))
      TSDone _ -> return Nothing
      TSDoneInProc _ -> return Nothing
      TSDoneProc _ -> return Nothing
      TSColMetaData _ -> modifyIORef (rBuf rs) (t :) >> return Nothing
      _ -> nextRow rs
  where
    rowValue (RCDOrdinal dt) = dt
    rowValue (RCDLarge _ _ dt) = dt

-- | The number of rows affected by the statements read so far (the sum of
-- their counts).
rowsAffected :: Results -> IO Int64
rowsAffected = readIORef . rCount

-- | The output parameters and the return status read so far: all of them
-- once 'nextResultSet' has returned 'Nothing' (they come at the end of the
-- response).
resultsOutputs :: Results -> IO Outputs
resultsOutputs = outputs

-- | Fold over the rows of the current result set.
foldRows :: FromRow r => Results -> [MetaColumnData] -> a -> (a -> r -> IO a) -> IO a
foldRows rs mcds = go
  where
    go !acc f = do
      m <- nextToken rs
      case m of
        Nothing -> return acc
        Just t -> case t of
          TSRow rcds -> do
            r <- runRowParser fromRow (zipWith (\m c -> Column m (rawBytes c)) mcds rcds)
            acc' <- f acc r
            go acc' f
          TSDone _ -> return acc
          TSDoneInProc _ -> return acc
          TSDoneProc _ -> return acc
          TSColMetaData _ -> modifyIORef (rBuf rs) (t :) >> return acc
          _ -> go acc f
    rawBytes (RCDOrdinal dt) = dt
    rawBytes (RCDLarge _ _ dt) = dt


-- | Run a query with parameters and return the rows of its first result set
-- (later result sets are read and discarded; see 'queryMultiple').
--
-- > query conn "SELECT id, name FROM customers WHERE name LIKE @p" ["@p" =: ("A%" :: Text)]
query :: FromRow r => Connection -> T.Text -> [Param] -> IO [r]
query conn stmt ps = withResults conn (request stmt ps) $ \rs -> do
  m <- nextResultSet rs
  case m of
    Nothing -> return []
    Just mcds -> reverse <$> foldRows rs mcds [] (\acc r -> return (r : acc))

-- | 'query' without parameters (sent as a SQL batch).
query_ :: FromRow r => Connection -> T.Text -> IO [r]
query_ conn stmt = query conn stmt []

-- | Run statements that return no rows; the number of rows affected (the sum
-- over the statements).
execute :: Connection -> T.Text -> [Param] -> IO Int64
execute conn stmt ps = withResults conn (request stmt ps) $ \rs -> do
  drainAll rs
  readIORef (rCount rs)

-- | 'execute' without parameters (sent as a SQL batch).
execute_ :: Connection -> T.Text -> IO Int64
execute_ conn stmt = execute conn stmt []

-- | Fold over the rows of the first result set as they arrive (bounded
-- memory). Throwing from the function cancels the query.
fold :: FromRow r => Connection -> T.Text -> [Param] -> a -> (a -> r -> IO a) -> IO a
fold conn stmt ps z f = withResults conn (request stmt ps) $ \rs -> do
  m <- nextResultSet rs
  case m of
    Nothing -> return z
    Just mcds -> foldRows rs mcds z f

-- | 'fold' without parameters.
fold_ :: FromRow r => Connection -> T.Text -> a -> (a -> r -> IO a) -> IO a
fold_ conn stmt = fold conn stmt []

-- | Read several result sets, possibly of different types, with 'nextResult'
-- or 'foldResult'. The result sets that are not read are discarded.
--
-- > (c, os) <- queryMultiple conn "SELECT ... ; SELECT ..." ["@id" =: i] $ \rs -> do
-- >   [c] <- nextResult rs
-- >   os <- nextResult rs
-- >   return (c, os)
queryMultiple :: Connection -> T.Text -> [Param] -> (Results -> IO a) -> IO a
queryMultiple conn stmt ps = withResults conn (request stmt ps)

-- | The rows of the next result set. Throws 'NoMoreResultSets' (or the
-- 'SqlError' that ended the request) when there is none.
nextResult :: FromRow r => Results -> IO [r]
nextResult rs = reverse <$> foldResult rs [] (\acc r -> return (r : acc))

-- | Fold over the rows of the next result set as they arrive.
foldResult :: FromRow r => Results -> a -> (a -> r -> IO a) -> IO a
foldResult rs z f = do
  m <- nextResultSet rs
  case m of
    Just mcds -> foldRows rs mcds z f
    Nothing -> throwErrors rs >> throwIO NoMoreResultSets


-- | The output parameters and the return status of a request.
data Outputs = Outputs !(Maybe Int) ![ReturnValue]

instance Show Outputs where
  show (Outputs st vs) = "Outputs " <> show st <> " " <> show [ n | ReturnValue _ n _ _ _ _ _ <- vs ]

-- | The return status of the stored procedure (@RETURN n@), if any.
returnStatus :: Outputs -> Maybe Int
returnStatus (Outputs st _) = st

-- | The value of an output parameter (the name with or without the @\@@,
-- case-insensitive). Throws 'ConversionError' when there is no such output
-- parameter or the value does not convert.
outputValue :: forall a. (FromField a, Typeable a) => Outputs -> T.Text -> IO a
outputValue (Outputs _ vs) name =
  case [ (ti, rb) | ReturnValue _ n _ _ _ ti rb <- vs, norm n == norm name ] of
    [] -> throwIO $ ConversionError 0 name "" hType "no such output parameter"
    (ti, rb) : _ -> case fromField ti rb of
      Right a -> return a
      Left m -> throwIO $ ConversionError 0 name (show ti) hType m
  where
    norm n = T.toCaseFold (maybe n id (T.stripPrefix "@" n))
    hType = show (typeRep (Proxy :: Proxy a))

outputs :: Results -> IO Outputs
outputs rs = Outputs <$> readIORef (rStatus rs) <*> (reverse <$> readIORef (rOutputs rs))

-- | Call a stored procedure by name with named parameters; the action reads
-- its result sets (as for 'queryMultiple'). Returns the output parameters
-- and the return status.
--
-- > (rows, out) <- callProc conn "dbo.FindOrders" ["@customer" =: c, output "@total" (0 :: Int32)] nextResult
-- > total <- outputValue out "@total" :: IO Int32
callProc :: Connection -> T.Text -> [Param] -> (Results -> IO a) -> IO (a, Outputs)
callProc conn name ps act = withResults conn (ReqRpc (procedureRequest name ps)) $ \rs -> do
  a <- act rs
  drainAll rs
  o <- outputs rs
  return (a, o)

-- | 'callProc' that discards the result sets.
callProc_ :: Connection -> T.Text -> [Param] -> IO Outputs
callProc_ conn name ps = snd <$> callProc conn name ps (const (return ()))

-- | 'execute' that also returns the output parameters (sp_executesql
-- supports them):
--
-- > (_, out) <- executeWithOutputs conn "SELECT @n = COUNT(*) FROM customers" [output "@n" (0 :: Int)]
executeWithOutputs :: Connection -> T.Text -> [Param] -> IO (Int64, Outputs)
executeWithOutputs conn stmt ps = withResults conn (request stmt ps) $ \rs -> do
  drainAll rs
  (,) <$> readIORef (rCount rs) <*> outputs rs


-- | Transaction isolation levels.
data IsolationLevel = ReadUncommitted | ReadCommitted | RepeatableRead | Serializable | Snapshot
                    deriving (Show, Eq, Enum, Bounded)

-- | Run the action in a transaction with the given isolation level, like
-- 'Database.MSSQLServer.Query.withTransaction'. Afterwards the session is set
-- back to READ COMMITTED (the default), so that a pooled connection does not
-- keep the level.
withTransactionLevel :: IsolationLevel -> Connection -> IO a -> IO a
withTransactionLevel level conn act = mask $ \restore -> do
  void $ execute_ conn ("SET TRANSACTION ISOLATION LEVEL " <> levelName level <> "; BEGIN TRANSACTION")
    `onException` resetQuietly
  r <- restore act `onException` (rollbackQuietly >> resetQuietly)
  (void $ execute_ conn "COMMIT TRANSACTION") `onException` (rollbackQuietly >> resetQuietly)
  void $ execute_ conn reset
  return r
  where
    reset = "SET TRANSACTION ISOLATION LEVEL READ COMMITTED"
    quietly a = void a `catch` \e -> const (return ()) (e :: SomeException)
    rollbackQuietly = quietly $ execute_ conn "IF @@TRANCOUNT > 0 ROLLBACK TRANSACTION"
    resetQuietly = quietly $ execute_ conn reset
    levelName l = case l of
      ReadUncommitted -> "READ UNCOMMITTED"
      ReadCommitted -> "READ COMMITTED"
      RepeatableRead -> "REPEATABLE READ"
      Serializable -> "SERIALIZABLE"
      Snapshot -> "SNAPSHOT"


-- | Options of 'bulkInsertWith' (the options of @INSERT BULK@).
data BulkOptions = BulkOptions
  { bulkTabLock          :: !Bool        -- ^ @TABLOCK@: lock the table for the load (faster; minimal logging where the recovery model allows it)
  , bulkCheckConstraints :: !Bool        -- ^ @CHECK_CONSTRAINTS@: check the CHECK and FOREIGN KEY constraints (not checked by default)
  , bulkFireTriggers     :: !Bool        -- ^ @FIRE_TRIGGERS@: run the INSERT triggers (not run by default)
  , bulkKeepNulls        :: !Bool        -- ^ @KEEP_NULLS@: store NULL in columns with a default value (the default is used by default)
  , bulkRowsPerBatch     :: !(Maybe Int) -- ^ @ROWS_PER_BATCH@: a hint of the number of rows
  , bulkOrder            :: ![T.Text]    -- ^ @ORDER@: the rows are sorted like the clustered index, e.g. @["id ASC"]@
  } deriving (Show)

-- | No options.
defaultBulkOptions :: BulkOptions
defaultBulkOptions = BulkOptions False False False False Nothing []

-- | A bulk load that cannot be made: the rows do not match the columns, or a
-- value cannot be converted to the type of its column. Nothing was sent.
newtype BulkError = BulkError String
                  deriving (Show, Typeable)
instance Exception BulkError

-- | Insert rows with the bulk load protocol (as @bcp@ and @SqlBulkCopy@):
-- much faster than INSERT statements for many rows. The table, the columns
-- to fill (in the order of the fields of the rows) and the rows; returns the
-- number of rows inserted.
--
-- > n <- bulkInsert conn "dbo.items" ["id", "name"] [(1 :: Int, "a" :: Text), (2, "b")]
--
-- The rows are 'ToRow' values, as for 'Database.MSSQLServer.Query.tvp'
-- (tuples, 'Database.MSSQLServer.Query.Only', records with @deriving
-- (Generic, ToRow)@). The server requires the values in the exact types of
-- the columns: the types are read from the table first, and the values are
-- converted (an integer to any integer, decimal or floating point column, a
-- 'T.Text' to @nvarchar@ or to @varchar@ in the code page of the column, a
-- 'Data.Time.LocalTime' to @datetime2@ or @datetime@, ...). A value that does
-- not fit (out of range, too long, a character not in the code page) is a
-- 'BulkError', and nothing is sent.
--
-- Columns that are left out get their default value (an identity column is
-- left out to get its next value). Constraints are not checked and triggers
-- are not run unless the options say so ('bulkInsertWith').
--
-- The rows are encoded before anything is sent: for a very large load, call
-- it with batches of rows. One call is one statement: it is rolled back as a
-- whole when it fails.
bulkInsert :: ToRow r => Connection -> T.Text -> [T.Text] -> [r] -> IO Int64
bulkInsert = bulkInsertWith defaultBulkOptions

-- | 'bulkInsert' with options.
bulkInsertWith :: ToRow r => BulkOptions -> Connection -> T.Text -> [T.Text] -> [r] -> IO Int64
bulkInsertWith _ _ _ _ [] = return 0
bulkInsertWith opts conn table cols rows = do
  let Table _ sourceTypes vals = tvp "" rows
  when (length sourceTypes /= length cols) $
    throwIO $ BulkError $ show (length cols) <> " columns, but rows of " <> show (length sourceTypes) <> " fields"
  -- the types of the columns
  let select = "SELECT TOP 0 " <> T.intercalate ", " (map quoteName cols) <> " FROM " <> table
  mcds <- withResults conn (ReqSqlBatch (SqlBatch select)) nextResultSet
  (flags, targetTypes) <- case mcds of
    Just cs | length cs == length cols -> return $ unzip [ (fl, ti) | MetaColumnData _ fl ti _ _ <- cs ]
    _ -> throwIO $ BulkError "could not read the types of the columns"
  typeNames <- either (throwIO . BulkError) return $ sequence
    [ either (\e -> Left (T.unpack c <> ": " <> e)) Right (bulkTypeName ti) | (c, ti) <- zip cols targetTypes ]
  -- the collations of char / varchar / text columns, which INSERT BULK
  -- declares by name (else the values would be taken in the default
  -- collation of the database)
  collations <- if any hasCodePage targetTypes then collationNames select else return (map (const Nothing) cols)
  let declarations = [ quoteName c <> " " <> tn <> (if hasCodePage ti then maybe "" (" COLLATE " <>) coll else "")
                     | (c, tn, coll, ti) <- zip4 cols typeNames collations targetTypes ]
  -- convert every value before anything is sent
  let convertRow (n :: Int) row = sequence
        [ either (\e -> Left ("row " <> show n <> ", column " <> T.unpack c <> ": " <> e)) Right (convertValue t s v)
        | (c, t, s, v) <- zip4 cols targetTypes sourceTypes row ]
  vals' <- either (throwIO . BulkError) return $ sequence (zipWith convertRow [1 ..] vals)
  let stmt = "INSERT BULK " <> table
             <> " (" <> T.intercalate ", " declarations <> ")"
             <> withOptions
      bulk = BulkLoad (zipWith3 BulkColumn cols flags targetTypes) vals'
  withResults conn (ReqBulk (SqlBatch stmt) bulk) $ \rs -> do
    drainAll rs
    readIORef (rCount rs)
  where
    withOptions = case options of
      [] -> ""
      os -> " WITH (" <> T.intercalate ", " os <> ")"
    options = [ "TABLOCK" | bulkTabLock opts ]
           ++ [ "CHECK_CONSTRAINTS" | bulkCheckConstraints opts ]
           ++ [ "FIRE_TRIGGERS" | bulkFireTriggers opts ]
           ++ [ "KEEP_NULLS" | bulkKeepNulls opts ]
           ++ [ "ROWS_PER_BATCH = " <> T.pack (show n) | Just n <- [bulkRowsPerBatch opts] ]
           ++ [ "ORDER (" <> T.intercalate ", " (bulkOrder opts) <> ")" | not (null (bulkOrder opts)) ]
    quoteName c = "[" <> T.replace "]" "]]" c <> "]"
    hasCodePage ti = case ti of
      TIBigChar _ _ -> True
      TIBigVarChar _ _ -> True
      TIText _ _ -> True
      _ -> False
    -- the collation_name column of sp_describe_first_result_set
    collationNames select = withResults conn (ReqRpc (procedureRequest "sp_describe_first_result_set" ["@tsql" =: select])) $ \rs -> do
      m <- nextResultSet rs
      case m of
        Nothing -> throwIO $ BulkError "could not read the collations of the columns"
        Just mcds' -> case lookup "collation_name" (zip [ n | MetaColumnData _ _ _ _ n <- mcds' ] (zip [0 :: Int ..] mcds')) of
          Nothing -> throwIO $ BulkError "could not read the collations of the columns"
          Just (i, MetaColumnData _ _ ti _ _) -> do
            let go acc = nextRow rs >>= maybe (return (reverse acc)) (\vs -> go (fromRawBytes ti (vs !! i) : acc))
            go []
