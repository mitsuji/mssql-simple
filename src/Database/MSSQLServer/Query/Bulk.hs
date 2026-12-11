{-# OPTIONS_HADDOCK hide #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Bulk load: the column types of @INSERT BULK@ and the conversion of the
-- values (sent with the types of the Haskell values) to the types of the
-- table, which the server requires exactly.
module Database.MSSQLServer.Query.Bulk ( bulkColumnType
                                       , bulkTypeName
                                       , convertValue
                                       ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Bits (shiftR, shiftL, (.|.))
import Data.Ratio ((%), numerator, denominator)
import Data.Time (Day, TimeOfDay, LocalTime(..), ZonedTime, midnight)
import Data.Word (Word8, Word16)

import Database.Tds.Message
import Database.Tds.Primitives.CodePage (collationCodePage, encodeCodePage)


-- | The nullable variant of a fixed-length type (of a NOT NULL column).
bulkColumnType :: TypeInfo -> TypeInfo
bulkColumnType ti = case ti of
  TIBit -> TIBitN
  TIInt1 -> TIIntN1
  TIInt2 -> TIIntN2
  TIInt4 -> TIIntN4
  TIInt8 -> TIIntN8
  TIMoney4 -> TIMoneyN4
  TIMoney8 -> TIMoneyN8
  TIDateTime4 -> TIDateTimeN4
  TIDateTime8 -> TIDateTimeN8
  TIFlt4 -> TIFltN4
  TIFlt8 -> TIFltN8
  _ -> ti

-- | The SQL type of a column in the @INSERT BULK@ statement.
bulkTypeName :: TypeInfo -> Either String T.Text
bulkTypeName ti = case bulkColumnType ti of
  TIBitN -> Right "bit"
  TIIntN1 -> Right "tinyint"
  TIIntN2 -> Right "smallint"
  TIIntN4 -> Right "int"
  TIIntN8 -> Right "bigint"
  TIFltN4 -> Right "real"
  TIFltN8 -> Right "float"
  TIMoneyN4 -> Right "smallmoney"
  TIMoneyN8 -> Right "money"
  TIDateTimeN4 -> Right "smalldatetime"
  TIDateTimeN8 -> Right "datetime"
  TIGUID -> Right "uniqueidentifier"
  TIDecimalN p s -> Right $ "decimal(" <> showT p <> "," <> showT s <> ")"
  TINumericN p s -> Right $ "numeric(" <> showT p <> "," <> showT s <> ")"
  TIBigChar n _ -> Right $ "char(" <> showT n <> ")"
  TIBigVarChar n _ -> Right $ "varchar(" <> maxOr n <> ")"
  TIText _ _ -> Right "text"
  TINChar n _ -> Right $ "nchar(" <> showT (n `div` 2) <> ")"
  TINVarChar n _ -> Right $ "nvarchar(" <> (if n == 0xffff then "max" else showT (n `div` 2)) <> ")"
  TINText _ _ -> Right "ntext"
  TIBigBinary n -> Right $ "binary(" <> showT n <> ")"
  TIBigVarBinary n -> Right $ "varbinary(" <> maxOr n <> ")"
  TIImage _ -> Right "image"
  TIDate -> Right "date"
  TITime s -> Right $ "time(" <> showT s <> ")"
  TIDateTime2 s -> Right $ "datetime2(" <> showT s <> ")"
  TIDateTimeOffset s -> Right $ "datetimeoffset(" <> showT s <> ")"
  ti' -> Left $ "columns of type " <> show ti' <> " are not supported"
  where
    maxOr n = if n == 0xffff then "max" else showT n
    showT :: Show x => x -> T.Text
    showT = T.pack . show


-- | A value decoded from the type of a Haskell value.
data Value = VNull
           | VInt !Integer
           | VExact !Rational   -- ^ decimal, money
           | VDouble !Double
           | VText !T.Text
           | VVarchar !B.ByteString -- ^ bytes in the database's code page ('Database.MSSQLServer.Query.Varchar')
           | VBytes !B.ByteString
           | VGuid !LB.ByteString
           | VDay !Day
           | VTime !TimeOfDay
           | VLocal !LocalTime
           | VZoned !ZonedTime

decodeValue :: TypeInfo -> RawBytes -> Either String Value
decodeValue _ Nothing = Right VNull
decodeValue ti rb@(Just bs) = case ti of
  _ | isInt ti -> Right $ VInt (fromRawBytes ti rb)
  TIFltN4 -> Right $ VDouble (fromRawBytes ti rb)
  TIFltN8 -> Right $ VDouble (fromRawBytes ti rb)
  TIFlt4 -> Right $ VDouble (fromRawBytes ti rb)
  TIFlt8 -> Right $ VDouble (fromRawBytes ti rb)
  _ | isMoney ti -> Right $ VExact (toRational (fromRawBytes ti rb :: Money))
  TIDecimalN _ s -> Right $ VExact (decimalValue s bs)
  TINumericN _ s -> Right $ VExact (decimalValue s bs)
  TIGUID -> Right $ VGuid bs
  TINVarChar _ _ -> Right $ VText (fromRawBytes ti rb)
  TINChar _ _ -> Right $ VText (fromRawBytes ti rb)
  TINText _ _ -> Right $ VText (fromRawBytes ti rb)
  TIBigVarChar _ _ -> Right $ VVarchar (LB.toStrict bs)
  TIBigChar _ _ -> Right $ VVarchar (LB.toStrict bs)
  TIBigVarBinary _ -> Right $ VBytes (LB.toStrict bs)
  TIBigBinary _ -> Right $ VBytes (LB.toStrict bs)
  TIDate -> Right $ VDay (fromRawBytes ti rb)
  TITime _ -> Right $ VTime (fromRawBytes ti rb)
  TIDateTime2 _ -> Right $ VLocal (fromRawBytes ti rb)
  TIDateTimeN4 -> Right $ VLocal (fromRawBytes ti rb)
  TIDateTimeN8 -> Right $ VLocal (fromRawBytes ti rb)
  TIDateTimeOffset _ -> Right $ VZoned (fromRawBytes ti rb)
  _ -> Left $ "values of type " <> show ti <> " cannot be bulk loaded"

-- | Convert a value from the type of the Haskell value to the type of the
-- column.
convertValue :: TypeInfo -> TypeInfo -> RawBytes -> Either String RawBytes
convertValue target source rb = decodeValue source rb >>= encodeValue target

encodeValue :: TypeInfo -> Value -> Either String RawBytes
encodeValue ti VNull
  | isFixed ti = Left "NULL cannot be stored in a NOT NULL column"
  | otherwise = Right Nothing
encodeValue ti v = case ti of
  _ | isBit ti -> case v of
    VInt i | i == 0 || i == 1 -> Right $ toRawBytes ti (i == 1)
    _ -> mismatch
  _ | isInt ti -> do
    i <- integral v
    let (lo, hi) = intRange ti
    if i < lo || i > hi then Left (outOfRange i) else Right (toRawBytes ti i)
  TIFltN4 -> toRawBytes ti <$> double v
  TIFltN8 -> toRawBytes ti <$> double v
  TIFlt4 -> toRawBytes ti <$> double v
  TIFlt8 -> toRawBytes ti <$> double v
  _ | isMoney ti -> do
    r <- exact v
    let m = fromRational r :: Money
        lim = if isSmallMoney ti then 214748.3647 else 922337203685477.5807
    if abs r > lim then Left (outOfRange r) else Right (toRawBytes ti m)
  TIDecimalN p s -> decimal p s
  TINumericN p s -> decimal p s
  TIGUID -> case v of
    VGuid bs -> Right (Just bs)
    _ -> mismatch
  TINVarChar n _ -> case v of
    VText t -> utf16 n t
    _ -> mismatch
  TINChar n _ -> case v of
    VText t -> utf16 n t
    _ -> mismatch
  TINText _ _ -> case v of
    VText t -> utf16 (0xffff :: Word16) t
    _ -> mismatch
  TIBigVarChar n c -> varchar n c
  TIBigChar n c -> varchar n c
  TIText _ c -> varchar (0xffff :: Word16) c
  TIBigVarBinary n -> binary n
  TIBigBinary n -> binary n
  TIImage _ -> binary (0xffff :: Word16)
  TIDate -> case v of
    VDay d -> Right $ toRawBytes ti d
    _ -> mismatch
  TITime _ -> case v of
    VTime t -> Right $ toRawBytes ti t
    _ -> mismatch
  _ | isDateTime ti -> case v of
    VLocal t -> Right $ toRawBytes ti t
    VDay d -> Right $ toRawBytes ti (LocalTime d midnight)
    _ -> mismatch
  TIDateTimeOffset _ -> case v of
    VZoned t -> Right $ toRawBytes ti t
    _ -> mismatch
  _ -> Left $ "columns of type " <> show ti <> " are not supported"
  where
    mismatch = Left $ "a " <> valueName v <> " value cannot be stored in a column of type " <> show ti
    outOfRange :: Show x => x -> String
    outOfRange x = show x <> " is out of the range of a column of type " <> show ti

    integral (VInt i) = Right i
    integral (VExact r) | denominator r == 1 = Right (numerator r)
    integral _ = mismatch

    double (VDouble d) = Right d
    double (VInt i) = Right (fromInteger i)
    double (VExact r) = Right (fromRational r)
    double _ = mismatch

    exact (VInt i) = Right (fromInteger i)
    exact (VExact r) = Right r
    exact (VDouble d) | not (isNaN d || isInfinite d) = Right (toRational d)
    exact _ = mismatch

    -- rounded to the scale, as SQL Server converts
    decimal p s = do
      r <- exact v
      let scaled = roundHalfAway (r * 10 ^ s)
      if abs scaled >= 10 ^ p
        then Left (outOfRange (fromRational r :: Double))
        else Right $ Just $ LB.pack $ (if scaled < 0 then 0 else 1) : integerBytes (decimalLength p) (abs scaled)

    -- the length in bytes; 0xffff: (max)
    utf16 n t = let bs = TE.encodeUtf16LE t
                in if n /= 0xffff && B.length bs > fromIntegral n
                     then Left $ "a string of " <> show (T.length t) <> " characters is too long for a column of type " <> show ti
                     else Right (Just (LB.fromStrict bs))

    varchar n c = case v of
      VVarchar bs -> fits n bs
      VText t -> case encodeCodePage (collationCodePage c) t of
        Just bs -> fits n bs
        Nothing -> Left $ "the string " <> show (T.take 20 t) <> " cannot be encoded in the code page of the column (" <> show (collationCodePage c) <> ")"
      _ -> mismatch

    binary n = case v of
      VBytes bs -> fits n bs
      _ -> mismatch

    fits n bs | n /= 0xffff && B.length bs > fromIntegral n = Left $ "a value of " <> show (B.length bs) <> " bytes is too long for a column of type " <> show ti
              | otherwise = Right (Just (LB.fromStrict bs))

valueName :: Value -> String
valueName v = case v of
  VNull -> "NULL"
  VInt _ -> "integer"
  VExact _ -> "decimal"
  VDouble _ -> "floating point"
  VText _ -> "text"
  VVarchar _ -> "varchar"
  VBytes _ -> "binary"
  VGuid _ -> "uniqueidentifier"
  VDay _ -> "date"
  VTime _ -> "time"
  VLocal _ -> "date and time"
  VZoned _ -> "date and time with an offset"

isInt :: TypeInfo -> Bool
isInt ti = case ti of
  TIBit -> True; TIInt1 -> True; TIInt2 -> True; TIInt4 -> True; TIInt8 -> True
  TIBitN -> True; TIIntN1 -> True; TIIntN2 -> True; TIIntN4 -> True; TIIntN8 -> True
  _ -> False

intRange :: TypeInfo -> (Integer, Integer)
intRange ti = case bulkColumnType ti of
  TIIntN1 -> (0, 255)
  TIIntN2 -> (-32768, 32767)
  TIIntN4 -> (-2147483648, 2147483647)
  _ -> (-9223372036854775808, 9223372036854775807)

isMoney :: TypeInfo -> Bool
isMoney ti = case ti of
  TIMoney4 -> True; TIMoney8 -> True; TIMoneyN4 -> True; TIMoneyN8 -> True
  _ -> False

isSmallMoney :: TypeInfo -> Bool
isSmallMoney ti = case ti of
  TIMoney4 -> True; TIMoneyN4 -> True
  _ -> False

isDateTime :: TypeInfo -> Bool
isDateTime ti = case ti of
  TIDateTime2 _ -> True; TIDateTimeN4 -> True; TIDateTimeN8 -> True
  TIDateTime4 -> True; TIDateTime8 -> True
  _ -> False

isBit :: TypeInfo -> Bool
isBit ti = case ti of
  TIBit -> True; TIBitN -> True
  _ -> False

-- | The types of NOT NULL columns: no NULL value
isFixed :: TypeInfo -> Bool
isFixed ti = case ti of
  TIBit -> True; TIInt1 -> True; TIInt2 -> True; TIInt4 -> True; TIInt8 -> True
  TIMoney4 -> True; TIMoney8 -> True; TIDateTime4 -> True; TIDateTime8 -> True
  TIFlt4 -> True; TIFlt8 -> True
  _ -> False

-- | A decimal value: the sign byte (1: positive) and the magnitude, little
-- endian.
decimalValue :: Word8 -> LB.ByteString -> Rational
decimalValue s bs = case LB.uncons bs of
  Just (sign, mag) -> (if sign == 0 then negate else id) (le mag % 10 ^ s)
  Nothing -> 0
  where
    le = LB.foldr (\b acc -> acc `shiftL` 8 .|. fromIntegral b) 0

decimalLength :: Word8 -> Int
decimalLength p | p <= 9 = 4
                | p <= 19 = 8
                | p <= 28 = 12
                | otherwise = 16

integerBytes :: Int -> Integer -> [Word8]
integerBytes 0 _ = []
integerBytes n i = fromIntegral i : integerBytes (n - 1) (i `shiftR` 8)

roundHalfAway :: Rational -> Integer
roundHalfAway r = let (n, f) = properFraction (abs r) :: (Integer, Rational)
                      n' = if f >= 1 % 2 then n + 1 else n
                  in if r < 0 then negate n' else n'
