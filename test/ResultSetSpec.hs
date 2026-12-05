{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Result assembly from token streams, without a server.
module ResultSetSpec (spec, int4, nvarchar, mcd, colMeta, row, done, doneMore, doneProc, doneProcMore, doneInProc, errInfo, runSql, runRpc) where

import Test.Hspec
import Control.Exception (evaluate, ErrorCall(..))
import Control.Monad.Except (runExceptT)
import qualified Data.Text as T

import Database.Tds.Message
import Database.MSSQLServer.Query.Only
import Database.MSSQLServer.Query.Row
import Database.MSSQLServer.Query.ResultSet
import Database.MSSQLServer.Query.RpcResponseSet
import Database.MSSQLServer.Query.TokenStreamParser

col :: Collation
col = Collation 0x0904d000 0x34

int4 :: TypeInfo
int4 = TIIntN4

nvarchar :: TypeInfo
nvarchar = TINVarChar 200 col

mcd :: TypeInfo -> T.Text -> MetaColumnData
mcd ti name = MetaColumnData 0 0x0009 ti Nothing name

colMeta :: [MetaColumnData] -> TokenStream
colMeta = TSColMetaData . Just . ColMetaData

-- | A ROW token from values encoded with the column types.
row :: [RawBytes] -> TokenStream
row = TSRow . map RCDOrdinal

intRb :: Int -> RawBytes
intRb = toRawBytes int4

textRb :: T.Text -> RawBytes
textRb = toRawBytes nvarchar

-- DONE status bits: 0x01 more, 0x02 error, 0x10 count
done, doneMore, doneProc, doneProcMore, doneInProc :: Int -> TokenStream
done n = TSDone $ Done 0x10 0xc1 (fromIntegral n)
doneMore n = TSDone $ Done 0x11 0xc1 (fromIntegral n)
doneProc n = TSDoneProc $ Done 0x10 0xe0 (fromIntegral n)
doneProcMore n = TSDoneProc $ Done 0x11 0xe0 (fromIntegral n)
doneInProc n = TSDoneInProc $ Done 0x11 0xc1 (fromIntegral n)

errInfo :: T.Text -> Info
errInfo msg = Info 208 1 16 msg "srv" "" 1

infoMsg :: TokenStream
infoMsg = TSInfo $ Info 5701 2 0 "Changed database context" "srv" "" 1

errDone :: TokenStream
errDone = TSDone $ Done 0x02 0xc1 0

runSql :: ResultSet a => [TokenStream] -> Maybe (Either Info a)
runSql tss = case parse (runExceptT resultSetParser) tss of
  [] -> Nothing
  (r, _) : _ -> Just r

runRpc :: RpcResponseSet a => [TokenStream] -> Maybe a
runRpc tss = case parse rpcResponseSetParser tss of
  [] -> Nothing
  (r, _) : _ -> Just r

infoText :: Info -> T.Text
infoText (Info _ _ _ t _ _ _) = t

shouldFailWith :: Maybe (Either Info a) -> T.Text -> Expectation
shouldFailWith r msg = case r of
  Just (Left i) -> infoText i `shouldBe` msg
  Just (Right _) -> expectationFailure "expected an error, got Right"
  Nothing -> expectationFailure "expected an error, got no parse"

shouldParse :: Maybe (Either Info a) -> IO a
shouldParse r = case r of
  Just (Right x) -> return x
  Just (Left i) -> expectationFailure ("unexpected error " <> show i) >> fail "error"
  Nothing -> expectationFailure "no parse" >> fail "no parse"

unOnly :: [Only a] -> [a]
unOnly = map fromOnly

spec :: Spec
spec = do
  describe "ResultSet ()" $ do
    it "accepts a final DONE" $
      shouldParse (runSql [done 0] :: Maybe (Either Info ())) >>= (`shouldBe` ())
    it "skips INFO and ENVCHANGE" $
      shouldParse (runSql [TSEnvChange 1 "a" "b", infoMsg, done 0] :: Maybe (Either Info ())) >>= (`shouldBe` ())
    it "skips intermediate DONE tokens up to the final one" $
      shouldParse (runSql [doneMore 1, doneMore 2, done 3] :: Maybe (Either Info ())) >>= (`shouldBe` ())
    it "turns an ERROR into Left" $
      (runSql [TSError (errInfo "Invalid object name 'x'."), errDone] :: Maybe (Either Info ()))
        `shouldFailWith` "Invalid object name 'x'."
    it "turns an ERROR after INFO into Left" $
      (runSql [infoMsg, TSError (errInfo "boom"), infoMsg, errDone] :: Maybe (Either Info ()))
        `shouldFailWith` "boom"
    it "does not parse a response without a final DONE" $
      case (runSql [doneMore 0] :: Maybe (Either Info ())) of
        Just (Right ()) -> expectationFailure "parsed"
        _ -> return ()

  describe "ResultSet RowCount" $ do
    it "reads the row count of the final DONE" $ do
      RowCount n <- shouldParse (runSql [done 3])
      n `shouldBe` 3
    it "reads the last count after intermediate DONEs" $ do
      RowCount n <- shouldParse (runSql [doneMore 1, done 7])
      n `shouldBe` 7
    it "turns an ERROR into Left" $
      (runSql [TSError (errInfo "e"), errDone] :: Maybe (Either Info RowCount)) `shouldFailWith` "e"

  describe "ResultSet ReturnStatus" $ do
    it "reads RETURNSTATUS and the final DONEPROC" $ do
      ReturnStatus n <- shouldParse (runSql [TSReturnStatus 5, doneProc 0])
      n `shouldBe` 5
    it "skips RETURNVALUE tokens" $ do
      let rv = ReturnValue 1 "@p" 1 0 0 int4 (intRb 9)
      ReturnStatus n <- shouldParse (runSql [doneInProc 0, TSReturnStatus (-1), TSReturnValue rv, doneProc 0])
      n `shouldBe` (-1)
    it "turns an ERROR into Left" $
      (runSql [TSError (errInfo "e"), TSDoneProc (Done 0x02 0xe0 0)] :: Maybe (Either Info ReturnStatus))
        `shouldFailWith` "e"

  describe "ResultSet [row]" $ do
    it "converts rows to Only" $ do
      rs <- shouldParse (runSql [colMeta [mcd int4 "a"], row [intRb 1], row [intRb 2], done 2])
      unOnly rs `shouldBe` [1, 2 :: Int]
    it "returns an empty list for no rows" $ do
      rs <- shouldParse (runSql [colMeta [mcd int4 "a"], done 0])
      unOnly rs `shouldBe` ([] :: [Int])
    it "reads NULL as Nothing" $ do
      rs <- shouldParse (runSql [colMeta [mcd int4 "a"], row [intRb 1], row [Nothing], done 2])
      unOnly rs `shouldBe` [Just 1, Nothing :: Maybe Int]
    it "converts rows to tuples" $ do
      rs <- shouldParse (runSql [ colMeta [mcd int4 "id", mcd nvarchar "name"]
                                , row [intRb 1, textRb "a"], row [intRb 2, textRb "\12354"], done 2])
      rs `shouldBe` [(1 :: Int, "a" :: T.Text), (2, "\12354")]
    it "converts rows to a 3-tuple" $ do
      rs <- shouldParse (runSql [ colMeta [mcd int4 "a", mcd int4 "b", mcd nvarchar "c"]
                                , row [intRb 1, Nothing, textRb "x"], done 1])
      rs `shouldBe` [(1 :: Int, Nothing :: Maybe Int, "x" :: String)]
    it "skips ORDER between COLMETADATA and ROW, and INFO after the rows" $ do
      rs <- shouldParse (runSql [colMeta [mcd int4 "a"], TSOrder [1], row [intRb 5], infoMsg, done 1])
      unOnly rs `shouldBe` [5 :: Int]
    it "accepts a large column value" $ do
      rs <- shouldParse (runSql [colMeta [mcd nvarchar "a"], TSRow [RCDLarge Nothing Nothing (textRb "big")], done 1])
      unOnly rs `shouldBe` ["big" :: T.Text]
    it "turns an ERROR before the result into Left" $
      (runSql [TSError (errInfo "e"), errDone] :: Maybe (Either Info [Only Int])) `shouldFailWith` "e"
    it "turns an ERROR in the middle of the rows into Left" $
      (runSql [colMeta [mcd int4 "a"], row [intRb 1], TSError (errInfo "Divide by zero"), errDone]
        :: Maybe (Either Info [Only Int])) `shouldFailWith` "Divide by zero"
    it "fails when the column count does not match the row type" $ do
      rs <- shouldParse (runSql [colMeta [mcd int4 "a", mcd int4 "b"], row [intRb 1, intRb 2], done 1])
      evaluate (length (unOnly rs :: [Int])) >>= (`shouldBe` 1)
      evaluate (head (unOnly rs :: [Int])) `shouldThrow` (\(ErrorCall _) -> True)
    it "fails on a type mismatch when the value is used" $ do
      rs <- shouldParse (runSql [colMeta [mcd nvarchar "a"], row [textRb "x"], done 1])
      evaluate (head (unOnly rs :: [Int])) `shouldThrow` anyException

  describe "ResultSet tuples (multiple results)" $ do
    it "reads () and rows" $ do
      ((), rs) <- shouldParse (runSql [doneMore 0, colMeta [mcd int4 "a"], row [intRb 1], done 1])
      unOnly rs `shouldBe` [1 :: Int]
    it "reads two row counts" $ do
      (RowCount a, RowCount b) <- shouldParse (runSql [doneMore 1, done 2])
      (a, b) `shouldBe` (1, 2)
    it "reads two result sets of different types" $ do
      (xs, ys) <- shouldParse (runSql [ colMeta [mcd int4 "a"], row [intRb 1], doneMore 1
                                      , colMeta [mcd nvarchar "b"], row [textRb "x"], row [textRb "y"], done 2])
      unOnly xs `shouldBe` [1 :: Int]
      unOnly ys `shouldBe` ["x", "y" :: T.Text]
    it "reads rows, a row count and a return status" $ do
      (xs, RowCount c, ReturnStatus s) <- shouldParse (runSql
        [ colMeta [mcd int4 "a"], row [intRb 1], doneMore 1
        , doneMore 4
        , TSReturnStatus 0, doneProc 0 ])
      (unOnly xs, c, s) `shouldBe` ([1 :: Int], 4, 0)
    -- tokens as SQL Server 2022 sends them for "RAISERROR('x',16,1); SELECT 2"
    it "turns a non-fatal ERROR followed by another result into Left" $
      (runSql [TSError (errInfo "x"), TSDone (Done 0x03 0xf6 0), colMeta [mcd int4 ""], row [intRb 2], done 1]
        :: Maybe (Either Info ((), [Only Int]))) `shouldFailWith` "x"
    it "turns an ERROR followed by another result into Left for a single result type" $
      (runSql [TSError (errInfo "x"), TSDone (Done 0x03 0xf6 0), colMeta [mcd int4 ""], row [intRb 2], done 1]
        :: Maybe (Either Info [Only Int])) `shouldFailWith` "x"
    -- "SET ARITHABORT ON; SELECT 1/0; SELECT 2"
    it "turns an ERROR inside a result followed by another result into Left" $
      (runSql [ colMeta [mcd int4 ""], TSError (errInfo "Divide by zero error encountered."), TSDone (Done 0x03 0xc1 0)
              , colMeta [mcd int4 ""], row [intRb 2], done 1]
        :: Maybe (Either Info ([Only Int], [Only Int]))) `shouldFailWith` "Divide by zero error encountered."
    it "turns an ERROR in the second result into Left" $
      (runSql [doneMore 0, TSError (errInfo "second"), errDone] :: Maybe (Either Info ((), [Only Int])))
        `shouldFailWith` "second"
    it "does not parse when a result is missing" $
      case (runSql [done 1] :: Maybe (Either Info (RowCount, RowCount))) of
        Just (Right _) -> expectationFailure "parsed"
        _ -> return ()

  describe "RpcResponseSet" $ do
    it "reads the return status without outputs or results" $
      case runRpc [TSReturnStatus 3, doneProc 0] of
        Just (RpcResponse s () ()) -> s `shouldBe` 3
        other -> expectationFailure (show (other :: Maybe (RpcResponse () ())))
    it "reads output parameters" $
      case runRpc [ TSReturnStatus 0
                  , TSReturnValue (ReturnValue 1 "@a" 1 0 0 int4 (intRb 42))
                  , TSReturnValue (ReturnValue 2 "@b" 1 0 0 nvarchar (textRb "out"))
                  , doneProc 0 ] of
        Just (RpcResponse 0 (a, b) ()) -> (a, b) `shouldBe` (42 :: Int, "out" :: T.Text)
        other -> expectationFailure (show (other :: Maybe (RpcResponse (Int, T.Text) ())))
    it "reads a single output with Only" $
      case runRpc [TSReturnStatus 0, TSReturnValue (ReturnValue 1 "@a" 1 0 0 int4 Nothing), doneProc 0] of
        Just (RpcResponse 0 (Only a) ()) -> a `shouldBe` (Nothing :: Maybe Int)
        other -> expectationFailure (show (other :: Maybe (RpcResponse (Only (Maybe Int)) ())))
    it "reads a result set" $
      case runRpc [colMeta [mcd int4 "a"], row [intRb 1], row [intRb 2], doneInProc 2, TSReturnStatus 0, doneProc 0] of
        Just (RpcResponse 0 () rs) -> unOnly rs `shouldBe` [1, 2 :: Int]
        other -> expectationFailure (show (other :: Maybe (RpcResponse () [Only Int])))
    it "reads two result sets" $
      case runRpc [ colMeta [mcd int4 "a"], row [intRb 1], doneInProc 1
                  , colMeta [mcd nvarchar "b"], row [textRb "x"], doneInProc 1
                  , TSReturnStatus 0, doneProc 0] of
        Just (RpcResponse 0 () (xs, ys)) -> (unOnly xs, unOnly ys) `shouldBe` ([1 :: Int], ["x" :: T.Text])
        other -> expectationFailure (show (other :: Maybe (RpcResponse () ([Only Int], [Only T.Text]))))
    it "returns RpcResponseError for an ERROR" $
      case runRpc [TSError (errInfo "Could not find stored procedure 'p'."), TSDoneProc (Done 0x02 0xe0 0)] of
        Just (RpcResponseError i) -> infoText i `shouldBe` "Could not find stored procedure 'p'."
        other -> expectationFailure (show (other :: Maybe (RpcResponse () ())))
    it "reads two responses" $
      case runRpc [TSReturnStatus 1, doneProcMore 0, TSReturnStatus 2, doneProc 0] of
        Just (RpcResponse a () (), RpcResponse b () ()) -> (a, b) `shouldBe` (1, 2)
        other -> expectationFailure (show (other :: Maybe (RpcResponse () (), RpcResponse () ())))
    -- tokens as SQL Server 2022 sends them for a missing procedure followed by another RPC
    it "keeps going after an error in the first response" $
      case runRpc [TSError (errInfo "first"), TSDoneProc (Done 0x83 0xe0 0), TSReturnStatus 2, doneProc 0] of
        Just (RpcResponseError i, RpcResponse b () ()) -> (infoText i, b) `shouldBe` ("first", 2)
        other -> expectationFailure (show (other :: Maybe (RpcResponse () (), RpcResponse () ())))
    it "keeps going after an error with a return status (sp_executesql)" $
      case runRpc [ TSError (errInfo "Invalid object name"), TSReturnStatus 208, TSDoneProc (Done 0x83 0xe0 0)
                  , colMeta [mcd int4 "a"], row [intRb 2], doneInProc 1, TSReturnStatus 0, doneProc 0] of
        Just (RpcResponseError i, RpcResponse b () rs) -> (infoText i, b, unOnly rs) `shouldBe` ("Invalid object name", 0, [2 :: Int])
        other -> expectationFailure (show (other :: Maybe (RpcResponse () (), RpcResponse () [Only Int])))
    it "reads an error in the last response" $
      case runRpc [TSReturnStatus 1, doneProcMore 0, TSError (errInfo "last"), TSDoneProc (Done 0x02 0xe0 0)] of
        Just (RpcResponse a () (), RpcResponseError i) -> (a, infoText i) `shouldBe` (1, "last")
        other -> expectationFailure (show (other :: Maybe (RpcResponse () (), RpcResponse () ())))
    it "keeps going after an error in a result set of the first response" $
      case runRpc [ colMeta [mcd int4 "a"], TSError (errInfo "Divide by zero"), TSDoneInProc (Done 0x03 0xc1 0)
                  , TSReturnStatus 0, doneProcMore 0, TSReturnStatus 5, doneProc 0] of
        Just (RpcResponseError i, RpcResponse b () ()) -> (infoText i, b) `shouldBe` ("Divide by zero", 5)
        other -> expectationFailure (show (other :: Maybe (RpcResponse () [Only Int], RpcResponse () ())))
    it "keeps going after an error in the first response (DONEPROC more and error)" $
      case runRpc [TSError (errInfo "first"), TSDoneProc (Done 0x03 0xe0 0), TSReturnStatus 2, doneProc 0] of
        Just (RpcResponseError i, RpcResponse b () ()) -> (infoText i, b) `shouldBe` ("first", 2)
        other -> expectationFailure (show (other :: Maybe (RpcResponse () (), RpcResponse () ())))
    it "rejects a wrong number of outputs" $
      evaluate (case runRpc [TSReturnStatus 0, doneProc 0] of
                  Just (RpcResponse _ o ()) -> fromOnly (o :: Only Int)
                  _ -> 0) `shouldThrow` (\(ErrorCall _) -> True)

  describe "TokenStreamParser" $ do
    it "parses with satisfy and leaves the rest" $
      length (parse (satisfy isTSDone) [done 0, done 1]) `shouldBe` 1
    it "satisfyNotError skips nothing and rejects ERROR" $
      null (parse (satisfyNotError (const True)) [TSError (errInfo "e")]) `shouldBe` True
    it "classifies DONE tokens" $ do
      map isFinalTSDone [done 0, doneMore 0, doneProc 0] `shouldBe` [True, False, False]
      map isFinalTSDoneProc [doneProc 0, doneProcMore 0, done 0] `shouldBe` [True, False, False]
      map isFinalTSDoneOrDoneProc [done 0, doneProc 0, doneInProc 0] `shouldBe` [True, True, False]
      map isTSDoneOrDoneProc [doneMore 0, doneProcMore 0, doneInProc 0] `shouldBe` [True, True, False]
