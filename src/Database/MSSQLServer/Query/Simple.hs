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
                                         ) where

import Control.Exception (Exception, throwIO, mask, onException, catch, SomeException)
import Control.Monad (void)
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
            r <- runRowParser fromRow (zipWith Column mcds (map rawBytes rcds))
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
