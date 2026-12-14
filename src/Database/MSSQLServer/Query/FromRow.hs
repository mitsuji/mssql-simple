{-# OPTIONS_HADDOCK hide #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Rows of the query API: 'FromRow', 'FromField', 'RowParser'.
module Database.MSSQLServer.Query.FromRow ( FromRow (..)
                                          , FromField (..)
                                          , RowParser
                                          , field
                                          , fieldNamed
                                          , genericFromRowByName
                                          , genericFromRowByNameWith
                                          , GFromRowByName
                                          , dataField
                                          , ConversionError (..)
                                          , Column (..)
                                          , runRowParser
                                          ) where

import Control.Exception (Exception, ErrorCall(..), SomeException, evaluate, throwIO, try, fromException)
import Control.Monad (forM, unless)
import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T
import qualified Data.Text.Lazy as LT
import Data.Fixed (Fixed, HasResolution)
import Data.Int (Int16, Int32, Int64)
import Data.Proxy (Proxy(..))
import Data.Time (Day, TimeOfDay, LocalTime, UTCTime, ZonedTime)
import Data.Typeable (Typeable, typeRep)
import Data.UUID.Types (UUID)
import Data.Word (Word8)
import GHC.Generics
import Language.Haskell.TH
import System.IO.Unsafe (unsafeDupablePerformIO)

import Database.Tds.Message
import Database.MSSQLServer.Query.Only


-- | A column of a row: its metadata and its value.
data Column = Column !MetaColumnData !RawBytes

-- | A value of a row that could not be converted.
data ConversionError = ConversionError
  { convColumn      :: !Int     -- ^ position (from 1)
  , convColumnName  :: !T.Text
  , convSqlType     :: !String  -- ^ the TYPE_INFO of the column
  , convHaskellType :: !String
  , convMessage     :: !String
  } deriving (Show, Typeable)
instance Exception ConversionError


-- | Values of a column.
class FromField a where
  -- | Convert a value; 'Left' with the reason when it is not possible.
  fromField :: TypeInfo -> RawBytes -> Either String a

-- | 'fromField' for a type with a 'Data' instance (non-NULL values).
dataField :: Data a => TypeInfo -> RawBytes -> Either String a
dataField _ Nothing = Left "unexpected NULL (use Maybe)"
dataField ti rb = unsafeDupablePerformIO $ do
  r <- try (evaluate (fromRawBytes ti rb))
  return $ case r of
    Right x -> Right x
    Left (e :: SomeException) -> Left $ case fromException e of
      Just (ErrorCallWithLocation m _) -> m
      Nothing -> show e
{-# NOINLINE dataField #-}

instance FromField a => FromField (Maybe a) where
  fromField _ Nothing = Right Nothing
  fromField ti rb = Just <$> fromField ti rb

instance FromField Int where fromField = dataField
instance FromField Integer where fromField = dataField
instance FromField Int64 where fromField ti rb = fromIntegral <$> (dataField ti rb :: Either String Int)
instance FromField Int32 where fromField ti rb = fromIntegral <$> (dataField ti rb :: Either String Int)
instance FromField Int16 where fromField ti rb = fromIntegral <$> (dataField ti rb :: Either String Int)
instance FromField Word8 where fromField ti rb = fromIntegral <$> (dataField ti rb :: Either String Int)
instance FromField Bool where fromField = dataField
instance FromField Double where fromField = dataField
instance FromField Float where fromField = dataField
instance FromField Money where fromField = dataField
instance FromField UUID where fromField = dataField
instance HasResolution a => FromField (Fixed a) where fromField = dataField
instance FromField T.Text where fromField = dataField
instance FromField LT.Text where fromField = dataField
instance {-# OVERLAPPING #-} FromField String where fromField = dataField
instance FromField B.ByteString where fromField = dataField
instance FromField LB.ByteString where fromField = dataField
instance FromField UTCTime where fromField = dataField
instance FromField Day where fromField = dataField
instance FromField TimeOfDay where fromField = dataField
instance FromField LocalTime where fromField = dataField
instance FromField ZonedTime where fromField = dataField


-- | Reads the columns of a row: from left to right ('field'), or by name
-- ('fieldNamed').
newtype RowParser a = RowParser { unRowParser :: [Column] -> PState -> IO (a, PState) }

-- | The state of a 'RowParser': the position of the next column of 'field'
-- (from 0), the columns from it, and whether 'fieldNamed' was used.
data PState = PState !Int [Column] !Bool

instance Functor RowParser where
  fmap f (RowParser p) = RowParser $ \all' st -> do
    (a, st') <- p all' st
    return (f a, st')

instance Applicative RowParser where
  pure a = RowParser $ \_ st -> return (a, st)
  RowParser pf <*> RowParser pa = RowParser $ \all' st -> do
    (f, st') <- pf all' st
    (a, st'') <- pa all' st'
    return (f a, st'')

instance Monad RowParser where
  RowParser p >>= k = RowParser $ \all' st -> do
    (a, st') <- p all' st
    unRowParser (k a) all' st'

-- | The next column.
field :: forall a. (FromField a, Typeable a) => RowParser a
field = RowParser $ \_ (PState i cs named) -> case cs of
  [] -> throwIO $ ConversionError (i + 1) "" "" (hTypeOf (Proxy :: Proxy a)) "the row has fewer columns than expected"
  c : rest -> do
    a <- convert (i + 1) c
    return (a, PState (i + 1) rest named)

-- | The column of this name (case-insensitive; the first one when several
-- columns have it, e.g. of a JOIN). It does not move the position of
-- 'field': the two can be mixed. When a row is read with 'fieldNamed', its
-- columns need not all be used (as with 'field' alone). Columns without a
-- name (e.g. @SELECT COUNT(*)@) are only read with 'field'; @fieldNamed \"\"@
-- matches none.
--
-- > instance FromRow Customer where
-- >   fromRow = Customer <$> fieldNamed "id" <*> fieldNamed "name"
fieldNamed :: forall a. (FromField a, Typeable a) => T.Text -> RowParser a
fieldNamed name = RowParser $ \all' (PState i cs _) ->
  case [ (k, c) | not (T.null key), (k, c) <- zip [1 ..] all', T.toCaseFold (columnName c) == key ] of
    (k, c) : _ -> do
      a <- convert k c
      return (a, PState i cs True)
    [] -> throwIO $ ConversionError 0 name "" (hTypeOf (Proxy :: Proxy a)) "no such column"
  where
    key = T.toCaseFold name

convert :: forall a. (FromField a, Typeable a) => Int -> Column -> IO a
convert k (Column (MetaColumnData _ _ ti _ name) rb) = case fromField ti rb of
  Right a -> return a
  Left m -> throwIO $ ConversionError k name (show ti) (hTypeOf (Proxy :: Proxy a)) m

hTypeOf :: Typeable a => Proxy a -> String
hTypeOf = show . typeRep

columnName :: Column -> T.Text
columnName (Column (MetaColumnData _ _ _ _ n) _) = n

-- | Convert a row; every column has to be used, unless the row is read
-- with 'fieldNamed'.
runRowParser :: RowParser a -> [Column] -> IO a
runRowParser (RowParser p) cs = do
  (a, PState i rest named) <- p cs (PState 0 cs False)
  unless (named || null rest) $
    throwIO $ ConversionError (i + 1) (columnName (head rest)) "" "" $
      "the row has " <> show (i + length rest) <> " columns, " <> show i <> " were expected"
  return a


-- | Types a row converts to. Records (single constructor) get an instance
-- with @deriving (Generic, FromRow)@ (@DeriveAnyClass@); columns are matched
-- by position. To match them by the names of the fields, use
-- 'genericFromRowByName'.
class FromRow a where
  fromRow :: RowParser a
  default fromRow :: (Generic a, GFromRow (Rep a)) => RowParser a
  fromRow = to <$> gfromRow

class GFromRow f where
  gfromRow :: RowParser (f p)

instance GFromRow U1 where
  gfromRow = pure U1

instance (GFromRow a, GFromRow b) => GFromRow (a :*: b) where
  gfromRow = (:*:) <$> gfromRow <*> gfromRow

instance GFromRow a => GFromRow (M1 i c a) where
  gfromRow = M1 <$> gfromRow

instance (FromField a, Typeable a) => GFromRow (K1 i a) where
  gfromRow = K1 <$> field

-- | 'fromRow' of a record that reads each field from the column of its name
-- ('fieldNamed'), in any order:
--
-- > data Customer = Customer { id :: Int, name :: Text } deriving Generic
-- > instance FromRow Customer where
-- >   fromRow = genericFromRowByName
genericFromRowByName :: (Generic a, GFromRowByName (Rep a)) => RowParser a
genericFromRowByName = genericFromRowByNameWith id

-- | 'genericFromRowByName' with the column name of a field name, e.g.
-- @genericFromRowByNameWith (drop 8)@ for @customerId@, @customerName@ ...
genericFromRowByNameWith :: (Generic a, GFromRowByName (Rep a)) => (String -> String) -> RowParser a
genericFromRowByNameWith f = to <$> gfromRowByName f

class GFromRowByName f where
  gfromRowByName :: (String -> String) -> RowParser (f p)

instance GFromRowByName U1 where
  gfromRowByName _ = pure U1

instance (GFromRowByName a, GFromRowByName b) => GFromRowByName (a :*: b) where
  gfromRowByName f = (:*:) <$> gfromRowByName f <*> gfromRowByName f

instance GFromRowByName a => GFromRowByName (D1 c a) where
  gfromRowByName f = M1 <$> gfromRowByName f

instance GFromRowByName a => GFromRowByName (C1 c a) where
  gfromRowByName f = M1 <$> gfromRowByName f

instance (Selector s, FromField a, Typeable a) => GFromRowByName (S1 s (K1 i a)) where
  gfromRowByName f = r
    where
      r = M1 . K1 <$> fieldNamed (T.pack (f (selName (proxy r))))
      proxy :: RowParser (S1 s (K1 i a) p) -> S1 s (K1 i a) p
      proxy _ = undefined

instance (FromField a, Typeable a) => FromRow (Only a) where
  fromRow = Only <$> field

-- tuples of 2 .. 30 columns
forM [2..30] $ \n -> do
  names <- forM [1..n] $ \k -> newName ("a" <> show k)
  let tvs = map varT names
      ctx = concat [ [ [t| FromField $tv |], [t| Typeable $tv |] ] | tv <- tvs ]
      ty = foldl appT (tupleT n) tvs
      body = foldl (\acc _ -> [| $acc <*> field |]) [| pure $(conE (tupleDataName n)) |] names
  inst <- instanceD (sequence ctx) [t| FromRow $ty |] [valD (varP 'fromRow) (normalB body) []]
  return inst
