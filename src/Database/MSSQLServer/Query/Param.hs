{-# OPTIONS_HADDOCK hide #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE FlexibleInstances #-}

-- | Parameters of the query API ('Database.MSSQLServer.Query.query' and
-- friends): @"\@id" =: x@.
module Database.MSSQLServer.Query.Param ( Param (..)
                                        , ParamValue (..)
                                        , ToParam (..)
                                        , (=:)
                                        , Varchar (..)
                                        , sqlTypeName
                                        , paramDeclarations
                                        , executeSqlRequest
                                        ) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Lazy as LT
import Data.Fixed (Fixed(..), HasResolution(..))
import Data.Int (Int16, Int32, Int64)
import Data.Proxy (Proxy(..))
import Data.Time (Day, TimeOfDay, LocalTime, UTCTime, ZonedTime, utcToLocalTime, utc)
import Data.UUID.Types (UUID)
import Data.Word (Word8)

import Database.Tds.Message


-- | A named parameter: name (with the @\@@), SQL type and value.
data Param = Param !T.Text !TypeInfo !RawBytes
           deriving (Show)

-- | The SQL type and the encoded value of a parameter.
data ParamValue = ParamValue !TypeInfo !RawBytes

-- | Haskell values that can be sent as parameters.
class ToParam a where
  toParamValue :: a -> ParamValue
  -- | The SQL type of a NULL of this type (for 'Nothing').
  nullParamValue :: Proxy a -> ParamValue

infixr 1 =:
-- | A parameter: @"\@id" =: (42 :: Int)@.
(=:) :: ToParam a => T.Text -> a -> Param
name =: v = let ParamValue ti rb = toParamValue v in Param name ti rb


-- | A @varchar@ parameter (bytes in the database's code page). 'T.Text' and
-- 'String' are sent as @nvarchar@.
newtype Varchar = Varchar B.ByteString
                deriving (Show, Eq)


noCollation :: Collation
noCollation = Collation 0x00000000 0x00

null' :: TypeInfo -> ParamValue
null' ti = ParamValue ti Nothing

intParam :: TypeInfo -> Int -> ParamValue
intParam ti i = ParamValue ti (toRawBytes ti i)


instance ToParam a => ToParam (Maybe a) where
  toParamValue = maybe (nullParamValue (Proxy :: Proxy a)) toParamValue
  nullParamValue _ = nullParamValue (Proxy :: Proxy a)

instance ToParam Int where
  toParamValue = intParam TIIntN8
  nullParamValue _ = null' TIIntN8

instance ToParam Int64 where
  toParamValue = intParam TIIntN8 . fromIntegral
  nullParamValue _ = null' TIIntN8

instance ToParam Integer where
  toParamValue i = ParamValue TIIntN8 (toRawBytes TIIntN8 i)
  nullParamValue _ = null' TIIntN8

instance ToParam Int32 where
  toParamValue = intParam TIIntN4 . fromIntegral
  nullParamValue _ = null' TIIntN4

instance ToParam Int16 where
  toParamValue = intParam TIIntN2 . fromIntegral
  nullParamValue _ = null' TIIntN2

instance ToParam Word8 where
  toParamValue = intParam TIIntN1 . fromIntegral
  nullParamValue _ = null' TIIntN1

instance ToParam Bool where
  toParamValue b = ParamValue TIBitN (toRawBytes TIBitN b)
  nullParamValue _ = null' TIBitN

instance ToParam Double where
  toParamValue d = ParamValue TIFltN8 (toRawBytes TIFltN8 d)
  nullParamValue _ = null' TIFltN8

instance ToParam Float where
  toParamValue d = ParamValue TIFltN4 (toRawBytes TIFltN4 d)
  nullParamValue _ = null' TIFltN4

instance ToParam Money where
  toParamValue m = ParamValue TIMoneyN8 (toRawBytes TIMoneyN8 m)
  nullParamValue _ = null' TIMoneyN8

instance ToParam UUID where
  toParamValue u = ParamValue TIGUID (toRawBytes TIGUID u)
  nullParamValue _ = null' TIGUID

instance HasResolution a => ToParam (Fixed a) where
  toParamValue f = let ti = TIDecimalN 38 (fixedScale (Proxy :: Proxy a))
                   in ParamValue ti (toRawBytes ti f)
  nullParamValue _ = null' (TIDecimalN 38 (fixedScale (Proxy :: Proxy a)))

-- | nvarchar(4000) up to 4000 UTF-16 code units, nvarchar(max) above: few
-- distinct declarations keep the plan cache small.
instance ToParam T.Text where
  toParamValue t = let bs = TE.encodeUtf16LE t
                       ti = TINVarChar (if B.length bs <= 8000 then 8000 else 0xffff) noCollation
                   in ParamValue ti (Just (LB.fromStrict bs))
  nullParamValue _ = null' (TINVarChar 8000 noCollation)

instance ToParam LT.Text where
  toParamValue = toParamValue . LT.toStrict
  nullParamValue _ = nullParamValue (Proxy :: Proxy T.Text)

instance {-# OVERLAPPING #-} ToParam String where
  toParamValue = toParamValue . T.pack
  nullParamValue _ = nullParamValue (Proxy :: Proxy T.Text)

-- | varbinary(8000) up to 8000 bytes, varbinary(max) above.
instance ToParam B.ByteString where
  toParamValue bs = ParamValue (TIBigVarBinary (if B.length bs <= 8000 then 8000 else 0xffff)) (Just (LB.fromStrict bs))
  nullParamValue _ = null' (TIBigVarBinary 8000)

instance ToParam LB.ByteString where
  toParamValue = toParamValue . LB.toStrict
  nullParamValue _ = nullParamValue (Proxy :: Proxy B.ByteString)

instance ToParam Varchar where
  toParamValue (Varchar bs) = ParamValue (TIBigVarChar (if B.length bs <= 8000 then 8000 else 0xffff) noCollation) (Just (LB.fromStrict bs))
  nullParamValue _ = null' (TIBigVarChar 8000 noCollation)

instance ToParam Day where
  toParamValue d = ParamValue TIDate (toRawBytes TIDate d)
  nullParamValue _ = null' TIDate

instance ToParam TimeOfDay where
  toParamValue t = ParamValue (TITime 7) (toRawBytes (TITime 7) t)
  nullParamValue _ = null' (TITime 7)

instance ToParam LocalTime where
  toParamValue t = ParamValue (TIDateTime2 7) (toRawBytes (TIDateTime2 7) t)
  nullParamValue _ = null' (TIDateTime2 7)

-- | Sent as datetime2(7) in UTC.
instance ToParam UTCTime where
  toParamValue = toParamValue . utcToLocalTime utc
  nullParamValue _ = null' (TIDateTime2 7)

instance ToParam ZonedTime where
  toParamValue t = ParamValue (TIDateTimeOffset 7) (toRawBytes (TIDateTimeOffset 7) t)
  nullParamValue _ = null' (TIDateTimeOffset 7)


fixedScale :: forall a proxy. HasResolution a => proxy a -> Word8
fixedScale _ = digits (resolution (Proxy :: Proxy a))
  where
    digits :: Integer -> Word8
    digits n | n <= 1 = 0
             | otherwise = 1 + digits (n `div` 10)


-- | The SQL type of a parameter, for the declaration list of sp_executesql.
sqlTypeName :: TypeInfo -> T.Text
sqlTypeName ti = case ti of
  TIBitN -> "bit"
  TIIntN1 -> "tinyint"
  TIIntN2 -> "smallint"
  TIIntN4 -> "int"
  TIIntN8 -> "bigint"
  TIFltN4 -> "real"
  TIFltN8 -> "float"
  TIMoneyN4 -> "smallmoney"
  TIMoneyN8 -> "money"
  TIGUID -> "uniqueidentifier"
  TIDecimalN p s -> "decimal(" <> showT p <> "," <> showT s <> ")"
  TINumericN p s -> "numeric(" <> showT p <> "," <> showT s <> ")"
  TINVarChar 0xffff _ -> "nvarchar(max)"
  TINVarChar n _ -> "nvarchar(" <> showT (n `div` 2) <> ")"
  TIBigVarChar 0xffff _ -> "varchar(max)"
  TIBigVarChar n _ -> "varchar(" <> showT n <> ")"
  TIBigVarBinary 0xffff -> "varbinary(max)"
  TIBigVarBinary n -> "varbinary(" <> showT n <> ")"
  TIDate -> "date"
  TITime s -> "time(" <> showT s <> ")"
  TIDateTime2 s -> "datetime2(" <> showT s <> ")"
  TIDateTimeOffset s -> "datetimeoffset(" <> showT s <> ")"
  _ -> error $ "sqlTypeName: unsupported parameter type " <> show ti
  where
    showT :: Show x => x -> T.Text
    showT = T.pack . show

-- | @\@a bigint, \@b nvarchar(4000)@
paramDeclarations :: [Param] -> T.Text
paramDeclarations ps = T.intercalate ", " [ n <> " " <> sqlTypeName ti | Param n ti _ <- ps ]

-- | sp_executesql with the statement, the declarations and the values.
-- They are nvarchar(4000) when short enough, so that the request also works
-- on a TDS 7.1 connection ('Database.MSSQLServer.Connection.connect'),
-- which has no (max) types.
executeSqlRequest :: T.Text -> [Param] -> RpcRequest
executeSqlRequest stmt ps = RpcRequest [RpcReqBatchProcId 10 0x0000 (nv stmt : nv (paramDeclarations ps) : map toBatchParam ps)]
  where
    nv t = let ParamValue ti rb = toParamValue t in RpcReqBatchParam "" 0 ti rb
    toBatchParam (Param n ti rb) = RpcReqBatchParam n 0 ti rb
