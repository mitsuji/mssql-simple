{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
-- | The query API against a scripted server ("FakeServer").
module QuerySpec (spec) where

import Test.Hspec

import Control.Exception (try, throwIO, bracket)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import Data.Int (Int32)
import Data.IORef
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Control.Monad (forM_, unless)
import GHC.Generics (Generic)
import GHC.Stats (getRTSStats, getRTSStatsEnabled, gc, gcdetails_live_bytes)
import System.Mem (performMajorGC)

import Database.Tds.Message
import Database.MSSQLServer.Connection
import Database.MSSQLServer.Query

import FakeServer
import ConnectionSpec (settingsFor, serveRequests)


data Request = Batch T.Text | Rpc (Either Int T.Text) B.ByteString
             deriving (Show, Eq)

-- | The procedure of an RPC request (after ALL_HEADERS): its id or name.
rpcProc :: B.ByteString -> Either Int T.Text
rpcProc b0 =
  let b = B.drop (le32At b0 0) b0
      n = le16At b 0
  in if n == 0xffff then Left (le16At b 2) else Right (TE.decodeUtf16LE (B.take (2 * n) (B.drop 2 b)))
  where
    le16At s i = fromIntegral (B.index s i) + 256 * fromIntegral (B.index s (i + 1))
    le32At s i = sum [ fromIntegral (B.index s (i + k)) * 256 ^ k | k <- [0 .. 3 :: Int] ]

colName :: MetaColumnData -> T.Text
colName (MetaColumnData _ _ _ _ n) = n

int :: RawBytes -> Int
int = fromRawBytes (TIIntN4)

toRequest :: Msg -> Request
toRequest (Msg 0x01 b) = Batch (sqlText b)
toRequest (Msg _ b) = Rpc (rpcProc b) b

-- | A server that answers each request with the handler's tokens and
-- acknowledges ATTENTION; the requests are recorded.
withQueryServer :: (Request -> [LB.ByteString]) -> (IORef [Request] -> Connection -> IO a) -> IO a
withQueryServer h act = do
  reqs <- newIORef []
  let script p = do
        _ <- acceptLogin defaultLoginOpts p
        loginOk p
        serveRequests p $ \m -> case msgType m of
          0x06 -> sendTokens p [tokDone doneAttn 0 0]
          _ -> do
            let r = toRequest m
            modifyIORef reqs (r :)
            sendTokens p (h r)
  withFakeServer script $ \port ->
    bracket (connectWith (settingsFor port)) close (act reqs)

requests :: IORef [Request] -> IO [Request]
requests r = reverse <$> readIORef r

cols :: [(TypeInfo, T.Text)] -> LB.ByteString
cols = tokColMetaData

irow :: [Int] -> LB.ByteString
irow is = tokRow [ (int4, toRawBytes int4 i) | i <- is ]

nrow :: Int -> T.Text -> LB.ByteString
nrow i t = tokRow [(int4, toRawBytes int4 i), (nvarchar, toRawBytes nvarchar t)]

done :: Int -> LB.ByteString
done = tokDone 0x10 0xc1

nrow' :: T.Text -> LB.ByteString
nrow' t = tokRow [(nvarchar, toRawBytes nvarchar t)]

doneMore' :: Int -> LB.ByteString
doneMore' = tokDone 0x11 0xc1

sqlErrorOf :: IO a -> IO SqlError
sqlErrorOf act = try act >>= either return (const (expectationFailure "no SqlError" >> fail "no error"))

data Customer = Customer { cId :: Int, cName :: T.Text }
              deriving (Show, Eq, Generic, FromRow)


spec :: Spec
spec = do
  describe "query / query_" $ do
    it "sends a SQL batch without parameters and reads records" $
      withQueryServer (const [cols [(int4, "id"), (nvarchar, "name")], nrow 1 "a", nrow 2 "b", done 2]) $ \reqs conn -> do
        rs <- query_ conn "SELECT id, name FROM c"
        rs `shouldBe` [Customer 1 "a", Customer 2 "b"]
        requests reqs `shouldReturn` [Batch "SELECT id, name FROM c"]

    it "sends sp_executesql with parameters" $
      withQueryServer (const [cols [(int4, "")], irow [5], done 1]) $ \reqs conn -> do
        rs <- query conn "SELECT @a" ["@a" =: (5 :: Int)]
        map fromOnly rs `shouldBe` [5 :: Int]
        [Rpc proc body] <- requests reqs
        proc `shouldBe` Left 10
        TE.encodeUtf16LE "@a bigint" `B.isInfixOf` body `shouldBe` True

    it "returns the first result set and discards the others" $
      withQueryServer (const [cols [(int4, "")], irow [1], doneMore' 1, cols [(nvarchar, "")], tokRow [(nvarchar, toRawBytes nvarchar ("x" :: T.Text))], done 1]) $ \_ conn -> do
        rs <- query_ conn "SELECT 1; SELECT 'x'"
        map fromOnly rs `shouldBe` [1 :: Int]
        query_ conn "again" >>= (`shouldBe` [1 :: Int]) . map fromOnly -- the connection is in sync

    it "returns no rows for a statement without a result set" $
      withQueryServer (const [done 3]) $ \_ conn ->
        (length <$> (query_ conn "UPDATE t SET x = 1" :: IO [Only Int])) `shouldReturn` 0

    it "throws every error of the request as SqlError, after the rows" $
      withQueryServer (const [ cols [(int4, "")], irow [1], tokError 547 "The INSERT statement conflicted.", tokError 3621 "The statement has been terminated."
                             , tokDone 0x12 0xc1 0 ]) $ \_ conn -> do
        e <- sqlErrorOf (query_ conn "INSERT" :: IO [Only Int])
        (sqlErrorNumber e, sqlErrorMessage e, sqlErrorSeverity e) `shouldBe` (547, "The INSERT statement conflicted.", 16)
        length (sqlErrorAll e) `shouldBe` 2
        (query_ conn "next" :: IO [Only Int]) `shouldThrow` (\(_ :: SqlError) -> True) -- same canned response, still in sync

    it "throws ConversionError and keeps the connection usable" $ do
      let h _ = [cols [(nvarchar, "name")], tokRow [(nvarchar, toRawBytes nvarchar ("x" :: T.Text))], done 1]
      withQueryServer h $ \_ conn -> do
        r <- try (query_ conn "SELECT name" :: IO [Only Int])
        case r of
          Left (e :: ConversionError) -> (convColumn e, convColumnName e) `shouldBe` (1, "name")
          Right _ -> expectationFailure "no ConversionError"
        rs <- query_ conn "SELECT name"
        map fromOnly rs `shouldBe` ["x" :: T.Text]
        isBroken conn `shouldReturn` False

  describe "execute" $ do
    it "sums the row counts of DONE / DONEINPROC with the count bit" $
      withQueryServer (const [ tokDone 0x11 0xc1 2, tokDone 0x01 0xc1 99, tokDoneInProc 0x11 0xc1 3, tokDone 0x10 0xc1 4 ]) $ \_ conn ->
        execute_ conn "UPDATE ...; UPDATE ...; UPDATE ..." `shouldReturn` 9

    it "throws SqlError" $
      withQueryServer (const [tokError 2627 "Violation of PRIMARY KEY constraint.", tokDone 0x12 0xc1 0]) $ \_ conn -> do
        e <- sqlErrorOf (execute conn "INSERT" ["@a" =: (1 :: Int)])
        sqlErrorNumber e `shouldBe` 2627

  describe "fold" $ do
    it "folds over the rows of the first result set" $
      withQueryServer (const ([cols [(int4, "")]] <> map (irow . pure) [1 .. 100] <> [done 100])) $ \_ conn ->
        fold_ conn "SELECT" (0 :: Int) (\acc (Only i) -> return (acc + i)) `shouldReturn` 5050

    -- a regression test: the tokens of every packet were kept until the end
    -- of the response (0.7.0.0 - 0.7.1.0)
    it "runs in bounded memory" $ do
      enabled <- getRTSStatsEnabled
      unless enabled $ pendingWith "needs +RTS -T"
      let n = 200000 :: Int
          name = T.replicate 50 "x"
          -- the rows are sent as they are made, in messages of 1000 rows
          script p = do
            _ <- acceptLogin defaultLoginOpts p
            loginOk p
            serveRequests p $ \_ -> do
              sendPartial p 4088 0x04 (cols [(int4, "id"), (nvarchar, "name")])
              forM_ [0, 1000 .. n - 1] $ \i ->
                sendPartial p 4088 0x04 (mconcat [ nrow j name | j <- [i + 1 .. i + 1000] ])
              sendMsgChunked p 4088 0x04 (done n)
          live = do
            performMajorGC
            gcdetails_live_bytes . gc <$> getRTSStats
      withFakeServer script $ \port ->
        bracket (connectWith (settingsFor port)) close $ \conn -> do
          base <- live
          (count, maxLive) <- fold_ conn "SELECT" (0 :: Int, base) $ \(k, m) (i :: Int, _ :: T.Text) -> do
            m' <- if i `mod` 20000 == 0 then max m <$> live else return m
            return $! (k + 1, m')
          count `shouldBe` n
          -- about 70 MB with the tokens of every packet kept; about 5 MB
          -- here, more on some machines (the fake server runs in this
          -- process, and how far it is ahead is counted)
          (maxLive - base) `shouldSatisfy` (< 16 * 1024 * 1024)

  describe "conversion of the rows" $ do
    it "throws ConversionError for a value that is not convertible; the connection stays usable" $ do
      let h (Batch "bad") = [cols [(nvarchar, "s")], nrow' "ok", tokRow [(nvarchar, Just (B.pack [0x3d, 0xd8]))], done 2]
          h _ = [cols [(int4, "")], irow [1], done 1]
      withQueryServer h $ \_ conn -> do
        r <- try (query_ conn "bad" :: IO [Only T.Text])
        case r of
          Left (e :: ConversionError) -> (convColumnName e, convMessage e) `shouldSatisfy` (\(n, m) -> n == "s" && "UTF-16" `elem` words m)
          Right v -> expectationFailure (show v)
        query_ conn "next" >>= (`shouldBe` [1 :: Int]) . map fromOnly
    it "reads many rows of several types (fold)" $
      withQueryServer (const ([cols [(int4, "id"), (nvarchar, "name")]] <> [ nrow i (T.pack (show i)) | i <- [1 .. 1000] ] <> [done 1000])) $ \_ conn -> do
        n <- fold_ conn "SELECT" (0 :: Int) $ \acc (Customer i t) -> do
          unless (t == T.pack (show i)) $ throwIO (userError "wrong row")
          return $! acc + i
        n `shouldBe` sum [1 .. 1000]

  describe "queryMultiple" $ do
    let resp = const [ cols [(int4, "")], irow [1], doneMore' 1
                     , cols [(int4, "id"), (nvarchar, "name")], nrow 2 "b", nrow 3 "c", done 2 ]
    it "reads result sets of different types" $
      withQueryServer resp $ \_ conn -> do
        (a, cs) <- queryMultiple conn "SELECT ...; SELECT ..." [] $ \rs -> do
          [Only a] <- nextResult rs
          cs <- nextResult rs
          return (a :: Int, cs)
        (a, cs) `shouldBe` (1, [Customer 2 "b", Customer 3 "c"])

    it "throws NoMoreResultSets after the last one" $
      withQueryServer resp $ \_ conn -> do
        r <- try $ queryMultiple conn "SELECT ...; SELECT ..." [] $ \rs -> do
          _ <- nextResult rs :: IO [Only Int]
          _ <- nextResult rs :: IO [Customer]
          nextResult rs :: IO [Only Int]
        case r of
          Left NoMoreResultSets -> return ()
          Right _ -> expectationFailure "no NoMoreResultSets"

    it "throws the SqlError that ended the request instead of NoMoreResultSets" $
      withQueryServer (const [cols [(int4, "")], irow [1], doneMore' 1, tokError 208 "Invalid object name 'x'.", tokDone 0x02 0xc1 0]) $ \_ conn -> do
        e <- sqlErrorOf $ queryMultiple conn "SELECT 1; SELECT * FROM x" [] $ \rs -> do
          _ <- nextResult rs :: IO [Only Int]
          nextResult rs :: IO [Only Int]
        sqlErrorNumber e `shouldBe` 208

    it "discards the result sets that are not read" $
      withQueryServer resp $ \_ conn -> do
        a <- queryMultiple conn "SELECT ...; SELECT ..." [] $ \rs -> map fromOnly <$> nextResult rs
        a `shouldBe` [1 :: Int]
        query_ conn "again" >>= (`shouldBe` [1 :: Int]) . map fromOnly

  describe "raw results" $ do
    let resp = const [ tokDone 0x11 0xc3 2
                     , cols [(int4, "a")], irow [1], irow [2], doneMore' 2
                     , cols [(int4, "b")], done 0 ]
    it "reads the columns and the rows of each result set" $
      withQueryServer resp $ \_ conn -> do
        r <- queryMultiple conn "INSERT ...; SELECT ...; SELECT ..." [] $ \rs -> do
          n0 <- rowsAffected rs
          Just c1 <- nextResultSet rs
          n1 <- rowsAffected rs
          r1 <- nextRow rs
          r2 <- nextRow rs
          r3 <- nextRow rs
          Just c2 <- nextResultSet rs
          r4 <- nextRow rs
          end <- nextResultSet rs
          return ( n0, n1, map colName c1, map colName c2
                 , fmap (map int) <$> [r1, r2, r3, r4], fmap (const ()) end )
        r `shouldBe` (0, 2, ["a"], ["b"], [Just [1], Just [2], Nothing, Nothing], Nothing)

    it "skips the rest of a result set" $
      withQueryServer resp $ \_ conn -> do
        names <- queryMultiple conn "..." [] $ \rs -> do
          Just _ <- nextResultSet rs
          _ <- nextRow rs
          Just c2 <- nextResultSet rs
          return (map colName c2)
        names `shouldBe` ["b"]

  describe "callProc / outputs" $ do
    let resp = const [ cols [(int4, "")], irow [7], tokDoneInProc 0x11 0xc1 1
                     , tokReturnStatus 3
                     , tokReturnValue 1 "@Total" int4 (toRawBytes int4 (42 :: Int))
                     , tokReturnValue 2 "@name" nvarchar (toRawBytes nvarchar ("n" :: T.Text))
                     , tokReturnValue 3 "@none" int4 Nothing
                     , tokDoneProc 0x00 0xe0 0 ]
    it "calls a procedure by name and reads rows, outputs and the return status" $
      withQueryServer resp $ \reqs conn -> do
        (rows, out) <- callProc conn "dbo.p" ["@id" =: (1 :: Int), output "@Total" (0 :: Int32), output "@name" (Nothing :: Maybe T.Text)] nextResult
        map fromOnly rows `shouldBe` [7 :: Int]
        returnStatus out `shouldBe` Just 3
        outputValue out "@Total" `shouldReturn` (42 :: Int32)
        outputValue out "total" `shouldReturn` (42 :: Int32) -- without @, case-insensitive
        outputValue out "@name" `shouldReturn` ("n" :: T.Text)
        outputValue out "@none" `shouldReturn` (Nothing :: Maybe Int)
        [Rpc proc _] <- requests reqs
        proc `shouldBe` Right "dbo.p"

    it "throws ConversionError for a missing or unconvertible output" $
      withQueryServer resp $ \_ conn -> do
        out <- callProc_ conn "dbo.p" []
        r1 <- try (outputValue out "@missing" :: IO Int)
        either (\(e :: ConversionError) -> convMessage e) (const "") r1 `shouldBe` "no such output parameter"
        r2 <- try (outputValue out "@none" :: IO Int)
        either (\(e :: ConversionError) -> convMessage e) (const "") r2 `shouldBe` "unexpected NULL (use Maybe)"

    it "returns the row count and outputs with executeWithOutputs" $
      withQueryServer (const [tokDoneInProc 0x11 0xc1 5, tokReturnStatus 0, tokReturnValue 1 "@n" int4 (toRawBytes int4 (5 :: Int)), tokDoneProc 0 0xe0 0]) $ \_ conn -> do
        (n, out) <- executeWithOutputs conn "SELECT @n = COUNT(*) FROM t" [output "@n" (0 :: Int)]
        n `shouldBe` 5
        outputValue out "@n" `shouldReturn` (5 :: Int)

  describe "resultsOutputs" $ do
    it "reads the outputs after the result sets of queryMultiple" $
      withQueryServer (const [ cols [(int4, "a")], irow [1], tokDoneInProc 0x11 0xc1 1
                             , tokReturnStatus 0, tokReturnValue 1 "@n" int4 (toRawBytes int4 (5 :: Int))
                             , tokDoneProc 0 0xe0 0 ]) $ \_ conn -> do
        (rows, n, before) <- queryMultiple conn "SELECT 1 AS a; SET @n = 5" [output "@n" (0 :: Int)] $ \rs -> do
          before <- resultsOutputs rs >>= \o -> return (returnStatus o)
          Just _ <- nextResultSet rs
          r <- nextRow rs
          Nothing <- nextRow rs
          Nothing <- nextResultSet rs
          out <- resultsOutputs rs
          n <- outputValue out "@n"
          return (fmap (map int) r, n, before)
        rows `shouldBe` Just [1]
        n `shouldBe` (5 :: Int)
        before `shouldBe` Nothing

  describe "withTransactionLevel" $ do
    it "sets the level, commits and resets the level" $
      withQueryServer (const [tokDone 0 0 0]) $ \reqs conn -> do
        withTransactionLevel Serializable conn (return ()) `shouldReturn` ()
        requests reqs `shouldReturn`
          [ Batch "SET TRANSACTION ISOLATION LEVEL SERIALIZABLE; BEGIN TRANSACTION", Batch "COMMIT TRANSACTION"
          , Batch "SET TRANSACTION ISOLATION LEVEL READ COMMITTED" ]

    it "rolls back and resets the level when the action throws" $
      withQueryServer (const [tokDone 0 0 0]) $ \reqs conn -> do
        r <- try (withTransactionLevel Snapshot conn (throwIO (userError "boom")) :: IO ())
        either (\(e :: IOError) -> show e) (const "") r `shouldContain` "boom"
        requests reqs `shouldReturn`
          [ Batch "SET TRANSACTION ISOLATION LEVEL SNAPSHOT; BEGIN TRANSACTION", Batch "IF @@TRANCOUNT > 0 ROLLBACK TRANSACTION"
          , Batch "SET TRANSACTION ISOLATION LEVEL READ COMMITTED" ]
