{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DeriveAnyClass #-}
-- | Rows and parameters of the query API: FromRow / FromField / ToRow.
module FromRowSpec (spec) where

import Test.Hspec
import Control.Exception (try, evaluate, ErrorCall(..))
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Data.Fixed (Fixed(..), E2, E6)
import Data.Int (Int16, Int32, Int64)
import Data.Proxy (Proxy(..))
import Data.Time
import Data.Typeable (Typeable)
import qualified Data.UUID.Types as UUID
import Data.Word (Word8)
import GHC.Generics (Generic)

import Database.Tds.Message
import Database.MSSQLServer.Query
import Database.MSSQLServer.Query.Param (ParamValue(..), Table(..), toParamValue)
import Database.MSSQLServer.Query.FromRow (Column(..), runRowParser)
import Database.MSSQLServer.Query.ToRow (ToRow(..))

-- | A column whose type and value come from a parameter of the same value.
paramColumn :: ToParam a => T.Text -> a -> Column
paramColumn name v = case toParamValue v of
  ParamValue ti rb -> Column (MetaColumnData 0 0x0009 ti Nothing name) rb
  TableValue{} -> error "table"

nullColumn :: TypeInfo -> T.Text -> Column
nullColumn ti name = Column (MetaColumnData 0 0x0009 ti Nothing name) Nothing

col :: Collation
col = Collation 0x0904d000 0x34

-- | Encode a value as a parameter and read it back as a column.
roundTrip :: forall a. (ToParam a, FromField a, Typeable a) => a -> IO a
roundTrip v = fromOnly <$> runRowParser fromRow [paramColumn "c" v]

shouldRoundTrip :: (ToParam a, FromField a, Typeable a, Eq a, Show a) => a -> Expectation
shouldRoundTrip v = roundTrip v >>= (`shouldBe` v)

conversionError :: IO a -> IO ConversionError
conversionError act = do
  r <- try act
  case r of
    Left e -> return e
    Right _ -> expectationFailure "no ConversionError" >> fail "no error"

data Customer = Customer { cId :: Int, cName :: T.Text, cNote :: Maybe T.Text }
              deriving (Show, Eq, Generic, FromRow, ToRow)

data Pair = Pair Int32 Bool
          deriving (Show, Eq, Generic, FromRow)

-- | Read by the names of its fields.
data Named = Named { name :: T.Text, nId :: Int }
           deriving (Show, Eq, Generic)
instance FromRow Named where
  fromRow = genericFromRowByNameWith (\f -> if f == "nId" then "id" else f)

newtype ByName = ByName { email :: Maybe T.Text }
               deriving (Show, Eq, Generic)
instance FromRow ByName where
  fromRow = genericFromRowByName

-- | A hand-written instance with a dependent column.
newtype Tagged = Tagged (Either Int T.Text) deriving (Show, Eq)
instance FromRow Tagged where
  fromRow = do
    tag <- field
    if (tag :: Int) == 0 then Tagged . Left <$> field else Tagged . Right <$> field

spec :: Spec
spec = do
  describe "FromField round trips with ToParam" $ do
    it "integers" $ do
      shouldRoundTrip (minBound :: Int)
      shouldRoundTrip (maxBound :: Int64)
      shouldRoundTrip (-2147483648 :: Int32)
      shouldRoundTrip (32767 :: Int16)
      shouldRoundTrip (255 :: Word8)
      shouldRoundTrip (-9223372036854775808 :: Integer)
    it "bit, float, real" $ do
      shouldRoundTrip True
      shouldRoundTrip False
      shouldRoundTrip (1.5e300 :: Double)
      shouldRoundTrip (-0.25 :: Float)
    it "money, decimal, uuid" $ do
      shouldRoundTrip (Money (MkFixed (-922337203685477580)))
      shouldRoundTrip (MkFixed 123456 :: Fixed E2)
      shouldRoundTrip (MkFixed (-1) :: Fixed E6)
      shouldRoundTrip (UUID.fromWords 0x01234567 0x89abcdef 0xfedcba98 0x76543210)
    it "strings and binary" $ do
      shouldRoundTrip ("" :: T.Text)
      shouldRoundTrip ("a\x20BB7\12354" :: T.Text)
      shouldRoundTrip (LT.pack "lazy")
      shouldRoundTrip ("string" :: String)
      shouldRoundTrip (T.replicate 5000 "x")
      shouldRoundTrip (B.pack [0, 1, 255])
      shouldRoundTrip (LB.replicate 9000 7)
    it "date and time" $ do
      shouldRoundTrip (fromGregorian 1 1 1)
      shouldRoundTrip (fromGregorian 9999 12 31)
      shouldRoundTrip (TimeOfDay 23 59 59.9999999)
      shouldRoundTrip (LocalTime (fromGregorian 2024 2 29) (TimeOfDay 12 34 56.1234567))
      shouldRoundTrip (UTCTime (fromGregorian 2024 2 29) 45296.5)
    it "datetimeoffset keeps the offset" $ do
      let z = ZonedTime (LocalTime (fromGregorian 2024 1 1) (TimeOfDay 9 0 0)) (hoursToTimeZone 9)
      z' <- roundTrip z
      (zonedTimeToLocalTime z', zonedTimeZone z') `shouldBe` (zonedTimeToLocalTime z, zonedTimeZone z)
    it "Maybe: values and NULL" $ do
      shouldRoundTrip (Just (5 :: Int))
      shouldRoundTrip (Nothing :: Maybe Int)
      shouldRoundTrip (Nothing :: Maybe T.Text)
      shouldRoundTrip (Just ("x" :: T.Text))

  describe "FromField conversions between types" $ do
    it "reads int columns into wider and narrower integer types" $ do
      Only (a :: Int64) <- runRowParser fromRow [paramColumn "c" (7 :: Int32)]
      Only (b :: Int16) <- runRowParser fromRow [paramColumn "c" (7 :: Int)]
      (a, b) `shouldBe` (7, 7)
    it "reads nvarchar into String and lazy Text" $ do
      (s :: String, t :: LT.Text) <- runRowParser fromRow [paramColumn "a" ("x" :: T.Text), paramColumn "b" ("y" :: T.Text)]
      (s, t) `shouldBe` ("x", "y")

  describe "FromRow" $ do
    it "Only" $ do
      Only (x :: Int) <- runRowParser fromRow [paramColumn "a" (1 :: Int)]
      x `shouldBe` 1
    it "tuples" $ do
      r <- runRowParser fromRow [paramColumn "a" (1 :: Int), paramColumn "b" ("x" :: T.Text), nullColumn (TINVarChar 8000 col) "c"]
      r `shouldBe` (1 :: Int, "x" :: T.Text, Nothing :: Maybe T.Text)
    it "a 30-tuple" $ do
      r <- runRowParser fromRow [paramColumn "c" (i :: Int) | i <- [1 .. 30]]
      let (a1,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,_,a30) = r :: (Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int,Int)
      (a1, a30) `shouldBe` (1, 30)
    it "records with Generic, by position" $ do
      r <- runRowParser fromRow [paramColumn "id" (1 :: Int), paramColumn "name" ("a" :: T.Text), nullColumn (TINVarChar 8000 col) "note"]
      r `shouldBe` Customer 1 "a" Nothing
      p <- runRowParser fromRow [paramColumn "x" (2 :: Int32), paramColumn "y" True]
      p `shouldBe` Pair 2 True
    it "a hand-written RowParser" $ do
      a <- runRowParser fromRow [paramColumn "tag" (0 :: Int), paramColumn "v" (5 :: Int)]
      b <- runRowParser fromRow [paramColumn "tag" (1 :: Int), paramColumn "v" ("s" :: T.Text)]
      (a, b) `shouldBe` (Tagged (Left 5), Tagged (Right "s"))

  describe "fieldNamed" $ do
    let cols = [paramColumn "id" (1 :: Int), paramColumn "Name" ("a" :: T.Text), paramColumn "id" (2 :: Int), nullColumn (TINVarChar 8000 col) "email"]
    it "reads a column by name, case-insensitive, in any order" $ do
      r <- runRowParser ((,) <$> fieldNamed "name" <*> fieldNamed "ID") cols
      r `shouldBe` ("a" :: T.Text, 1 :: Int)
    it "reads the first column of a name" $ do
      r <- runRowParser (fieldNamed "id") cols
      r `shouldBe` (1 :: Int)
    it "mixes with field, which keeps its position" $ do
      r <- runRowParser ((,,) <$> field <*> fieldNamed "name" <*> field) cols
      r `shouldBe` (1 :: Int, "a" :: T.Text, "a" :: T.Text)
    it "does not require every column" $ do
      r <- runRowParser (fieldNamed "email") cols
      r `shouldBe` (Nothing :: Maybe T.Text)
    it "records by the names of their fields" $ do
      runRowParser fromRow cols `shouldReturn` Named "a" 1
      runRowParser fromRow cols `shouldReturn` ByName Nothing
    it "throws ConversionError for a missing column" $ do
      e <- conversionError (runRowParser (fieldNamed "nothing") cols :: IO Int)
      (convColumn e, convColumnName e, convHaskellType e, convMessage e) `shouldBe` (0, "nothing", "Int", "no such column")
    it "throws ConversionError with the position of the column" $ do
      e <- conversionError (runRowParser (fieldNamed "name") cols :: IO Int)
      (convColumn e, convColumnName e, convHaskellType e) `shouldBe` (2, "Name", "Int")
    it "does not match columns without a name" $ do
      let cs = [paramColumn "" (1 :: Int), paramColumn "id" (2 :: Int)]
      e <- conversionError (runRowParser (fieldNamed "") cs :: IO Int)
      (convColumn e, convColumnName e, convMessage e) `shouldBe` (0, "", "no such column")
      runRowParser ((,) <$> field <*> fieldNamed "id") cs `shouldReturn` (1 :: Int, 2 :: Int)
    it "folds the case of non-ASCII names" $ do
      let cs = [paramColumn "名前" ("a" :: T.Text), paramColumn "Ärger" (1 :: Int), paramColumn "Straße" (2 :: Int)]
      runRowParser ((,,) <$> fieldNamed "名前" <*> fieldNamed "äRGER" <*> fieldNamed "STRASSE") cs
        `shouldReturn` ("a" :: T.Text, 1 :: Int, 2 :: Int)
    it "throws ConversionError for a field without its column" $ do
      e <- conversionError (runRowParser fromRow [paramColumn "id" (1 :: Int)] :: IO Named)
      (convColumn e, convColumnName e, convHaskellType e, convMessage e) `shouldBe` (0, "name", "Text", "no such column")
    it "throws ConversionError when field runs out after fieldNamed" $ do
      let cs = [paramColumn "a" (1 :: Int), paramColumn "b" (2 :: Int)]
          two = (field :: RowParser Int) *> (field :: RowParser Int)
      e <- conversionError (runRowParser ((,) <$> fieldNamed "b" <*> (two *> field)) cs :: IO (Int, Int))
      (convColumn e, convHaskellType e, convMessage e) `shouldBe` (3, "Int", "the row has fewer columns than expected")
    it "does not consume the column for field" $ do
      r <- runRowParser ((,,) <$> fieldNamed "id" <*> field <*> fieldNamed "id") cols
      r `shouldBe` (1 :: Int, 1 :: Int, 1 :: Int)

  describe "ConversionError" $ do
    it "NULL into a non-Maybe type" $ do
      e <- conversionError (runRowParser fromRow [paramColumn "a" (1 :: Int), nullColumn TIIntN4 "b"] :: IO (Int, Int))
      (convColumn e, convColumnName e, convHaskellType e, convMessage e) `shouldBe` (2, "b", "Int", "unexpected NULL (use Maybe)")
      convSqlType e `shouldBe` show TIIntN4
    it "a value of another type" $ do
      e <- conversionError (runRowParser fromRow [paramColumn "name" ("x" :: T.Text)] :: IO (Only Int))
      (convColumn e, convColumnName e, convHaskellType e) `shouldBe` (1, "name", "Int")
      convMessage e `shouldNotBe` ""
    it "says why a value of another type is not convertible" $ do
      e <- conversionError (runRowParser fromRow [paramColumn "n" (1.5 :: Double)] :: IO (Only Int))
      convMessage e `shouldContain` "not convertible"
      e' <- conversionError (runRowParser fromRow [paramColumn "i" (1 :: Int)] :: IO (Only T.Text))
      convMessage e' `shouldContain` "not convertible"
    it "invalid UTF-16 in nvarchar, also into Maybe" $ do
      let bad = Column (MetaColumnData 0 0x0009 (TINVarChar 10 col) Nothing "s") (Just (B.pack [0x3d, 0xd8]))
      e <- conversionError (runRowParser fromRow [bad] :: IO (Only T.Text))
      (convColumnName e, convHaskellType e) `shouldBe` ("s", "Text")
      convMessage e `shouldContain` "UTF-16"
      e' <- conversionError (runRowParser fromRow [bad] :: IO (Only (Maybe T.Text)))
      convMessage e' `shouldContain` "UTF-16"
    it "a value of a wrong length" $ do
      let short = Column (MetaColumnData 0 0x0009 TIIntN4 Nothing "i") (Just (B.pack [1, 2]))
      e <- conversionError (runRowParser fromRow [short] :: IO (Only Int))
      (convColumn e, convHaskellType e) `shouldBe` (1, "Int")
      e' <- conversionError (runRowParser fromRow [Column (MetaColumnData 0 0x0009 TIDate Nothing "d") (Just (B.pack [1]))] :: IO (Only Day))
      convHaskellType e' `shouldBe` "Day"
    it "types without a conversion of their own (LocalTime, decimal, uuid)" $ do
      e <- conversionError (runRowParser fromRow [paramColumn "i" (1 :: Int)] :: IO (Only LocalTime))
      convMessage e `shouldContain` "not convertible"
      _ <- conversionError (runRowParser fromRow [paramColumn "t" ("x" :: T.Text)] :: IO (Only (Fixed E2)))
      _ <- conversionError (runRowParser fromRow [nullColumn TIGUID "u"] :: IO (Only UUID.UUID))
      return ()
    it "fewer columns than fields" $ do
      e <- conversionError (runRowParser fromRow [paramColumn "a" (1 :: Int)] :: IO (Int, Int))
      (convColumn e, convMessage e) `shouldBe` (2, "the row has fewer columns than expected")
    it "more columns than fields" $ do
      e <- conversionError (runRowParser fromRow [paramColumn "a" (1 :: Int), paramColumn "b" (2 :: Int), paramColumn "c" (3 :: Int)] :: IO (Int, Int))
      (convColumn e, convColumnName e, convMessage e) `shouldBe` (3, "c", "the row has 3 columns, 2 were expected")
    it "names the record field type" $ do
      e <- conversionError (runRowParser fromRow [paramColumn "id" (1 :: Int), paramColumn "name" (2 :: Int), nullColumn TIIntN4 "note"] :: IO Customer)
      (convColumn e, convColumnName e, convHaskellType e) `shouldBe` (2, "name", "Text")

  describe "ToRow" $ do
    it "records with Generic" $ do
      show (toRow (Customer 1 "a" Nothing)) `shouldBe`
        show [toParamValue (1 :: Int), toParamValue ("a" :: T.Text), toParamValue (Nothing :: Maybe T.Text)]
      show (rowTypes (Proxy :: Proxy Customer)) `shouldBe` show (map (\(ParamValue ti _) -> ti) (toRow (Customer 1 "a" Nothing)))
    it "Only and tuples" $ do
      length (toRow (Only True)) `shouldBe` 1
      length (rowTypes (Proxy :: Proxy (Int, T.Text, Maybe Double))) `shouldBe` 3
    it "tvp: the rows as raw values, NULL as Nothing" $ do
      let Table name _ rows = tvp "dbo.Customers" [Customer 1 "a" Nothing, Customer 2 "b" (Just "n")]
      name `shouldBe` "dbo.Customers"
      map (!! 2) rows `shouldBe` [Nothing, let ParamValue _ rb = toParamValue ("n" :: T.Text) in rb]
    it "tvp: an empty table has the column types" $ do
      let Table _ tis rows = tvp "T" ([] :: [(Int, T.Text)])
      (length tis, rows) `shouldBe` (2, [])
    it "tvp: a table-valued parameter cannot be a column" $
      evaluate (length (rowTypes (Proxy :: Proxy (Only Table)))) >>= \n ->
        evaluate (rowTypes (Proxy :: Proxy (Only Table)) !! (n - 1)) `shouldThrow` (\(ErrorCall _) -> True)
