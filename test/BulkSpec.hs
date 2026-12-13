{-# LANGUAGE OverloadedStrings #-}
module BulkSpec (spec) where

import Test.Hspec
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import Data.List (isInfixOf)
import Data.Time (fromGregorian, LocalTime(..), TimeOfDay(..), midnight)

import Database.Tds.Message
import Database.MSSQLServer.Query.Bulk

-- SQL_Latin1_General_CP1_CI_AS (code page 1252), Japanese_CI_AS (code page 932)
latin1, japanese :: Collation
latin1 = Collation 0x0904d000 0x34
japanese = Collation 0x1104d000 0

conv :: Data a => TypeInfo -> TypeInfo -> a -> Either String RawBytes
conv target source x = convertValue target source (toRawBytes source x)

-- a decimal value of a scale: the sign byte and 4 bytes (precision <= 9)
dec :: Integer -> RawBytes
dec i = Just $ LB.pack $ (if i < 0 then 0 else 1) : [ fromIntegral (abs i `div` (256 ^ k)) | k <- [0 .. 3 :: Int] ]

failsWith :: Either String RawBytes -> String -> Expectation
failsWith r s = case r of
  Left e | s `isInfixOf` e -> return ()
  _ -> expectationFailure $ "expected an error with " <> show s <> ", but got " <> show r

spec :: Spec
spec = do
  describe "bulkTypeName" $ do
    it "names the types of INSERT BULK (NOT NULL types as their nullable variants)" $ do
      let names = [ (TIBit, "bit"), (TIBitN, "bit"), (TIInt1, "tinyint"), (TIInt2, "smallint"), (TIInt4, "int"), (TIIntN8, "bigint")
                  , (TIFlt4, "real"), (TIFltN8, "float"), (TIMoney4, "smallmoney"), (TIMoneyN8, "money")
                  , (TIDateTime4, "smalldatetime"), (TIDateTimeN8, "datetime"), (TIGUID, "uniqueidentifier")
                  , (TIDecimalN 10 2, "decimal(10,2)"), (TINumericN 5 0, "numeric(5,0)")
                  , (TIBigChar 3 latin1, "char(3)"), (TIBigVarChar 20 latin1, "varchar(20)"), (TIBigVarChar 0xffff latin1, "varchar(max)")
                  , (TIText 0x7fffffff latin1, "text"), (TINChar 6 latin1, "nchar(3)"), (TINVarChar 40 latin1, "nvarchar(20)")
                  , (TINVarChar 0xffff latin1, "nvarchar(max)"), (TINText 0x7ffffffe latin1, "ntext")
                  , (TIBigBinary 2, "binary(2)"), (TIBigVarBinary 10, "varbinary(10)"), (TIBigVarBinary 0xffff, "varbinary(max)")
                  , (TIImage 0x7fffffff, "image"), (TIDate, "date"), (TITime 3, "time(3)"), (TIDateTime2 7, "datetime2(7)")
                  , (TIDateTimeOffset 7, "datetimeoffset(7)") ]
      mapM_ (\(ti, n) -> bulkTypeName ti `shouldBe` Right (n :: T.Text)) names
    it "rejects the types it cannot load" $
      bulkTypeName (TIVarChar 10) `shouldSatisfy` either ("not supported" `isInfixOf`) (const False)
    it "bulkColumnType gives the nullable variant of a fixed type" $ do
      show (bulkColumnType TIInt4) `shouldBe` show (TIIntN4)
      show (bulkColumnType TIFlt8) `shouldBe` show (TIFltN8)
      show (bulkColumnType (TIDecimalN 10 2)) `shouldBe` show (TIDecimalN 10 2)

  describe "convertValue" $ do
    describe "NULL" $ do
      it "is NULL in a nullable column" $
        convertValue TIIntN4 TIIntN8 Nothing `shouldBe` Right Nothing
      it "cannot be stored in a NOT NULL column (a fixed type)" $
        convertValue TIInt4 TIIntN8 Nothing `failsWith` "NOT NULL"

    describe "integers" $ do
      it "converts to the size of the column" $ do
        conv TIIntN1 TIIntN8 (255 :: Integer) `shouldBe` Right (toRawBytes TIIntN1 (255 :: Int))
        conv TIInt4 TIIntN8 (-5 :: Integer) `shouldBe` Right (toRawBytes TIInt4 (-5 :: Int))
      it "checks the range of the column" $ do
        conv TIIntN1 TIIntN8 (256 :: Integer) `failsWith` "out of the range"
        conv TIIntN1 TIIntN8 (-1 :: Integer) `failsWith` "out of the range"
        conv TIIntN2 TIIntN8 (32768 :: Integer) `failsWith` "out of the range"
        conv TIIntN4 TIIntN8 (2147483648 :: Integer) `failsWith` "out of the range"
      it "takes a decimal value without a fraction, but not a floating point value" $ do
        convertValue TIIntN4 (TIDecimalN 9 2) (dec 500) `shouldBe` Right (toRawBytes TIIntN4 (5 :: Int))
        convertValue TIIntN4 (TIDecimalN 9 2) (dec 550) `failsWith` "cannot be stored"
        conv TIIntN4 TIFltN8 (5 :: Double) `failsWith` "cannot be stored"

    describe "bit" $ do
      it "takes 0 and 1" $ do
        conv TIBitN TIBitN True `shouldBe` Right (toRawBytes TIBitN True)
        conv TIBit TIIntN8 (0 :: Integer) `shouldBe` Right (toRawBytes TIBit False)
      it "rejects other integers" $
        conv TIBitN TIIntN8 (2 :: Integer) `failsWith` "cannot be stored"

    describe "float" $
      it "takes integers, decimals and floating point values" $ do
        conv TIFltN8 TIIntN8 (3 :: Integer) `shouldBe` Right (toRawBytes TIFltN8 (3 :: Double))
        convertValue TIFltN8 (TIDecimalN 9 2) (dec 250) `shouldBe` Right (toRawBytes TIFltN8 (2.5 :: Double))
        conv TIFltN4 TIFltN8 (2.5 :: Double) `shouldBe` Right (toRawBytes TIFltN4 (2.5 :: Double))

    describe "money" $ do
      it "converts exactly" $
        convertValue TIMoneyN8 (TIDecimalN 9 4) (dec 12345) `shouldBe` Right (toRawBytes TIMoneyN8 (1.2345 :: Money))
      it "checks the range of smallmoney and money" $ do
        convertValue TIMoneyN4 (TIDecimalN 9 4) (dec 2147483647) `shouldBe` Right (toRawBytes TIMoneyN4 (214748.3647 :: Money))
        conv TIMoneyN4 TIIntN8 (214749 :: Integer) `failsWith` "out of the range"
        conv TIMoney4 TIIntN8 (-214749 :: Integer) `failsWith` "out of the range"
        conv TIMoneyN8 TIIntN8 (922337203685478 :: Integer) `failsWith` "out of the range"
        conv TIMoneyN8 TIIntN8 (922337203685477 :: Integer) `shouldBe` Right (toRawBytes TIMoneyN8 (922337203685477 :: Money))

    describe "decimal" $ do
      it "rounds half away from zero to the scale of the column" $ do
        convertValue (TIDecimalN 9 2) (TIDecimalN 9 3) (dec 1005) `shouldBe` Right (dec 101)
        convertValue (TIDecimalN 9 2) (TIDecimalN 9 3) (dec 1004) `shouldBe` Right (dec 100)
        convertValue (TIDecimalN 9 2) (TIDecimalN 9 3) (dec (-1005)) `shouldBe` Right (dec (-101))
      it "uses the length of the precision" $ do
        conv (TIDecimalN 19 0) TIIntN8 (1 :: Integer) `shouldBe` Right (Just (LB.pack (1 : 1 : replicate 7 0)))
        conv (TINumericN 28 0) TIIntN8 (1 :: Integer) `shouldBe` Right (Just (LB.pack (1 : 1 : replicate 11 0)))
        conv (TIDecimalN 38 0) TIIntN8 (1 :: Integer) `shouldBe` Right (Just (LB.pack (1 : 1 : replicate 15 0)))
      it "checks the precision" $ do
        conv (TIDecimalN 3 1) TIIntN8 (99 :: Integer) `shouldBe` Right (dec 990)
        conv (TIDecimalN 3 1) TIIntN8 (100 :: Integer) `failsWith` "out of the range"
        conv (TIDecimalN 3 1) TIFltN8 (99.96 :: Double) `failsWith` "out of the range"

    describe "strings" $ do
      it "nvarchar / nchar: UTF-16 within the length in bytes" $ do
        conv (TINVarChar 4 latin1) (TINVarChar 0xffff latin1) ("ab" :: T.Text) `shouldBe` Right (Just "a\0b\0")
        conv (TINVarChar 4 latin1) (TINVarChar 0xffff latin1) ("abc" :: T.Text) `failsWith` "too long"
        conv (TINChar 2 latin1) (TINVarChar 0xffff latin1) ("\x1F600" :: T.Text) `failsWith` "too long"
        conv (TINVarChar 0xffff latin1) (TINVarChar 0xffff latin1) (T.replicate 5000 "a") `shouldSatisfy` either (const False) (const True)
        conv (TINText 0x7ffffffe latin1) (TINVarChar 0xffff latin1) (T.replicate 5000 "a") `shouldSatisfy` either (const False) (const True)
      it "varchar / char / text: encoded in the code page of the collation of the column" $ do
        conv (TIBigVarChar 10 japanese) (TINVarChar 0xffff latin1) ("日本" :: T.Text) `shouldBe` Right (Just (LB.pack [0x93,0xfa,0x96,0x7b]))
        conv (TIBigVarChar 10 latin1) (TINVarChar 0xffff latin1) ("caf\xe9" :: T.Text) `shouldBe` Right (Just (LB.pack [0x63,0x61,0x66,0xe9]))
        conv (TIText 0x7fffffff japanese) (TINVarChar 0xffff latin1) ("日本" :: T.Text) `shouldBe` Right (Just (LB.pack [0x93,0xfa,0x96,0x7b]))
      it "varchar / char: fails on a character the code page does not have" $ do
        conv (TIBigVarChar 10 latin1) (TINVarChar 0xffff latin1) ("日本" :: T.Text) `failsWith` "code page"
        conv (TIBigChar 3 latin1) (TINVarChar 0xffff latin1) ("\x1F600" :: T.Text) `failsWith` "code page"
      it "varchar / char: checks the length in bytes" $ do
        conv (TIBigVarChar 3 japanese) (TINVarChar 0xffff latin1) ("日本" :: T.Text) `failsWith` "too long"
        conv (TIBigChar 3 latin1) (TINVarChar 0xffff latin1) ("abcd" :: T.Text) `failsWith` "too long"
      it "takes varchar bytes as they are" $
        convertValue (TIBigVarChar 10 latin1) (TIBigVarChar 0xffff latin1) (Just "\x93\xfa") `shouldBe` Right (Just "\x93\xfa")

    describe "binary" $ do
      it "checks the length" $ do
        conv (TIBigBinary 2) (TIBigVarBinary 0xffff) (B.pack [1,2]) `shouldBe` Right (Just (LB.pack [1,2]))
        conv (TIBigBinary 2) (TIBigVarBinary 0xffff) (B.pack [1,2,3]) `failsWith` "too long"
        conv (TIBigVarBinary 2) (TIBigVarBinary 0xffff) (B.pack [1,2,3]) `failsWith` "too long"
      it "takes any length for varbinary(max) and image" $ do
        conv (TIBigVarBinary 0xffff) (TIBigVarBinary 0xffff) (B.replicate 10000 1) `shouldBe` Right (Just (LB.replicate 10000 1))
        conv (TIImage 0x7fffffff) (TIBigVarBinary 0xffff) (B.replicate 10000 1) `shouldBe` Right (Just (LB.replicate 10000 1))
      it "does not take a string" $
        conv (TIBigVarBinary 10) (TINVarChar 0xffff latin1) ("a" :: T.Text) `failsWith` "cannot be stored"

    describe "date and time" $ do
      let d = fromGregorian 2024 1 2
          t = LocalTime d (TimeOfDay 3 4 5)
      it "stores a date at midnight in datetime columns" $ do
        conv TIDateTimeN8 TIDate d `shouldBe` Right (toRawBytes TIDateTimeN8 (LocalTime d midnight))
        conv (TIDateTime2 3) TIDate d `shouldBe` Right (toRawBytes (TIDateTime2 3) (LocalTime d midnight))
      it "converts between the datetime types" $ do
        conv TIDateTime4 (TIDateTime2 7) t `shouldBe` Right (toRawBytes TIDateTime4 t)
        conv (TIDateTime2 3) (TIDateTime2 7) t `shouldBe` Right (toRawBytes (TIDateTime2 3) t)
      it "does not store a date and time in a date column" $
        conv TIDate (TIDateTime2 7) t `failsWith` "cannot be stored"

    describe "uniqueidentifier" $
      it "does not take a string" $
        conv TIGUID (TINVarChar 0xffff latin1) ("0f5e4a7a-1b2c-4d3e-8f9a-0b1c2d3e4f50" :: T.Text) `failsWith` "cannot be stored"
