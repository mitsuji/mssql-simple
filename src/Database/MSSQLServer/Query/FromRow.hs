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
import System.IO.Unsafe (unsafePerformIO)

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
dataField ti rb = unsafePerformIO $ do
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


-- | Reads the columns of a row from left to right.
newtype RowParser a = RowParser { unRowParser :: Int -> [Column] -> IO (a, Int, [Column]) }

instance Functor RowParser where
  fmap f (RowParser p) = RowParser $ \i cs -> do
    (a, i', cs') <- p i cs
    return (f a, i', cs')

instance Applicative RowParser where
  pure a = RowParser $ \i cs -> return (a, i, cs)
  RowParser pf <*> RowParser pa = RowParser $ \i cs -> do
    (f, i', cs') <- pf i cs
    (a, i'', cs'') <- pa i' cs'
    return (f a, i'', cs'')

instance Monad RowParser where
  RowParser p >>= k = RowParser $ \i cs -> do
    (a, i', cs') <- p i cs
    unRowParser (k a) i' cs'

-- | The next column.
field :: forall a. (FromField a, Typeable a) => RowParser a
field = RowParser $ \i cs -> case cs of
  [] -> throwIO $ ConversionError (i + 1) "" "" hType "the row has fewer columns than expected"
  Column (MetaColumnData _ _ ti _ name) rb : rest ->
    case fromField ti rb of
      Right a -> return (a, i + 1, rest)
      Left m -> throwIO $ ConversionError (i + 1) name (show ti) hType m
  where
    hType = show (typeRep (Proxy :: Proxy a))

-- | Convert a row; every column has to be used.
runRowParser :: RowParser a -> [Column] -> IO a
runRowParser (RowParser p) cs = do
  (a, i, rest) <- p 0 cs
  unless (null rest) $
    throwIO $ ConversionError (i + 1) (columnName (head rest)) "" "" $
      "the row has " <> show (i + length rest) <> " columns, " <> show i <> " were expected"
  return a
  where
    columnName (Column (MetaColumnData _ _ _ _ n) _) = n


-- | Types a row converts to. Records (single constructor) get an instance
-- with @deriving (Generic, FromRow)@ (@DeriveAnyClass@); columns are matched
-- by position.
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
