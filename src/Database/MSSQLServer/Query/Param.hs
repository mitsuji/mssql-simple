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
                                        , output
                                        , Varchar (..)
                                        , Table (..)
                                        , tvpTypeName
                                        , sqlTypeName
                                        , paramDeclarations
                                        , executeSqlRequest
                                        , procedureRequest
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


-- | A named parameter: name (with the @\@@), whether it is an output
-- parameter, and its value.
data Param = Param !T.Text !Bool !ParamValue
           deriving (Show)

-- | The SQL type and the encoded value of a parameter, or a table
-- (table-valued parameter).
data ParamValue = ParamValue !TypeInfo !RawBytes
                | TableValue !T.Text ![TypeInfo] ![[RawBytes]]  -- ^ table type, column types, rows
                deriving (Show)

-- | Haskell values that can be sent as parameters.
class ToParam a where
  toParamValue :: a -> ParamValue
  -- | The SQL type of a NULL of this type (for 'Nothing').
  nullParamValue :: Proxy a -> ParamValue

infixr 1 =:
-- | A parameter: @"\@id" =: (42 :: Int)@.
(=:) :: ToParam a => T.Text -> a -> Param
name =: v = Param name False (toParamValue v)

infixr 1 `output`
-- | An output parameter, with its initial value (which also gives its SQL
-- type): @output "\@id" (0 :: Int32)@, @output "\@name" (Nothing :: Maybe Text)@.
-- Read the value with 'Database.MSSQLServer.Query.outputValue'.
--
-- A 'T.Text' output parameter is @nvarchar(4000)@ unless the initial value
-- is longer.
output :: ToParam a => T.Text -> a -> Param
output name v = Param name True (toParamValue v)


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


-- | A table-valued parameter: the name of the table type and the rows
-- ('Database.MSSQLServer.Query.tvp').
data Table = Table !T.Text ![TypeInfo] ![[RawBytes]]

instance ToParam Table where
  toParamValue (Table n tis rows) = TableValue n tis rows
  nullParamValue _ = error "a table-valued parameter cannot be NULL (send an empty table)"

-- | @dbo.IdList@, @[dbo].[IdList]@, @IdList@: (database, schema, type name);
-- the database is always empty.
tvpTypeName :: T.Text -> TvpTypeName
tvpTypeName n = case map unbracket (T.splitOn "." n) of
  [t] -> TvpTypeName "" "" t
  [sc, t] -> TvpTypeName "" sc t
  parts -> TvpTypeName "" (last (init parts)) (last parts)
  where
    unbracket p = maybe p id (T.stripPrefix "[" p >>= T.stripSuffix "]")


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

-- | @\@a bigint, \@b nvarchar(4000) OUTPUT, \@t dbo.IdList READONLY@
paramDeclarations :: [Param] -> T.Text
paramDeclarations ps = T.intercalate ", " (map decl ps)
  where
    decl (Param n out (ParamValue ti _)) = n <> " " <> sqlTypeName ti <> (if out then " OUTPUT" else "")
    decl (Param n _ (TableValue tn _ _)) = n <> " " <> tn <> " READONLY"

-- | sp_executesql with the statement, the declarations and the values.
-- They are nvarchar(4000) when short enough, so that the request also works
-- on a TDS 7.1 connection ('Database.MSSQLServer.Connection.connect'),
-- which has no (max) types.
executeSqlRequest :: T.Text -> [Param] -> RpcRequest
executeSqlRequest stmt ps = RpcRequest [RpcReqBatchProcId 10 0x0000 (nv stmt : nv (paramDeclarations ps) : map toBatchParam ps)]
  where
    nv t = case toParamValue t of
      ParamValue ti rb -> RpcReqBatchParam "" 0 ti rb
      TableValue{} -> error "executeSqlRequest: unexpected table"

-- | A call of a stored procedure by name with named parameters.
procedureRequest :: T.Text -> [Param] -> RpcRequest
procedureRequest name ps = RpcRequest [RpcReqBatchProcName name 0x0000 (map toBatchParam ps)]

toBatchParam :: Param -> RpcReqBatchParam
toBatchParam (Param n out (ParamValue ti rb)) = RpcReqBatchParam n (if out then 0x01 else 0x00) ti rb -- fByRefValue
toBatchParam (Param n _ (TableValue tn tis rows)) = RpcReqBatchTvp n 0x00 (tvpTypeName tn) tis rows
