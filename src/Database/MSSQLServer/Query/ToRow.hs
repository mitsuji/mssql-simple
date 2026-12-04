{-# OPTIONS_HADDOCK hide #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeOperators #-}

-- | Rows of a table-valued parameter: 'ToRow', 'tvp'.
module Database.MSSQLServer.Query.ToRow ( ToRow (..)
                                        , tvp
                                        ) where

import Control.Monad (forM)
import Data.Proxy (Proxy(..))
import qualified Data.Text as T
import GHC.Generics
import Language.Haskell.TH

import Database.Tds.Message
import Database.MSSQLServer.Query.Only
import Database.MSSQLServer.Query.Param


-- | Types that are rows of a table-valued parameter: tuples, 'Only', and
-- records with @deriving (Generic, ToRow)@. The fields are the columns of the
-- table type, in order.
class ToRow a where
  -- | The values of the columns.
  toRow :: a -> [ParamValue]
  default toRow :: (Generic a, GToRow (Rep a)) => a -> [ParamValue]
  toRow = gtoRow . from

  -- | The SQL types of the columns (as for NULL values).
  rowTypes :: Proxy a -> [TypeInfo]
  default rowTypes :: (Generic a, GToRow (Rep a)) => Proxy a -> [TypeInfo]
  rowTypes _ = growTypes (Proxy :: Proxy (Rep a))

class GToRow f where
  gtoRow :: f p -> [ParamValue]
  growTypes :: Proxy f -> [TypeInfo]

instance GToRow U1 where
  gtoRow _ = []
  growTypes _ = []

instance (GToRow a, GToRow b) => GToRow (a :*: b) where
  gtoRow (a :*: b) = gtoRow a ++ gtoRow b
  growTypes _ = growTypes (Proxy :: Proxy a) ++ growTypes (Proxy :: Proxy b)

instance GToRow a => GToRow (M1 i c a) where
  gtoRow (M1 a) = gtoRow a
  growTypes _ = growTypes (Proxy :: Proxy a)

instance ToParam a => GToRow (K1 i a) where
  gtoRow (K1 a) = [toParamValue a]
  growTypes _ = [nullType (Proxy :: Proxy a)]

nullType :: ToParam a => Proxy a -> TypeInfo
nullType p = case nullParamValue p of
  ParamValue ti _ -> ti
  TableValue _ _ _ -> error "a table-valued parameter cannot be a column"

instance ToParam a => ToRow (Only a) where
  toRow (Only a) = [toParamValue a]
  rowTypes _ = [nullType (Proxy :: Proxy a)]

-- tuples of 2 .. 30 columns
forM [2..30] (\n -> do
  names <- forM [1..n] $ \k -> newName ("a" <> show k)
  let tvs = map varT names
      ctx = [ [t| ToParam $tv |] | tv <- tvs ]
      ty = foldl appT (tupleT n) tvs
      toRowBody = listE [ [| toParamValue $(varE v) |] | v <- names ]
      typesBody = foldr (\tv acc -> [| nullType (Proxy :: Proxy $tv) : $acc |]) [| [] |] tvs
  inst <- instanceD (sequence ctx) [t| ToRow $ty |]
            [ funD 'toRow [clause [tupP (map varP names)] (normalB toRowBody) []]
            , funD 'rowTypes [clause [wildP] (normalB typesBody) []]
            ]
  return inst)


-- | A table-valued parameter: the name of a table type
-- (@CREATE TYPE dbo.IdList AS TABLE (id int, name nvarchar(50))@) and the
-- rows.
--
-- > execute conn "INSERT INTO items (id, name) SELECT id, name FROM @rows"
-- >   ["@rows" =: tvp "dbo.IdList" [(1 :: Int32, "a" :: Text), (2, "b")]]
--
-- The type name can be empty when calling a stored procedure
-- ('Database.MSSQLServer.Query.callProc'): the server takes the type of the
-- parameter. The column types come from the Haskell types, as for
-- parameters; a string or binary column is @(max)@ when a value is longer
-- than 4000 characters / 8000 bytes.
tvp :: forall r. ToRow r => T.Text -> [r] -> Table
tvp name rows = Table name tis (map (map raw) vals)
  where
    vals = map toRow rows
    tis = foldl (zipWith widen) (rowTypes (Proxy :: Proxy r)) (map (map typeOf) vals)
    typeOf (ParamValue ti _) = ti
    typeOf (TableValue _ _ _) = error "a table-valued parameter cannot be a column"
    raw (ParamValue _ rb) = rb
    raw (TableValue _ _ _) = Nothing
    widen a b | isMax b = b
              | otherwise = a
    isMax ti = case ti of
      TINVarChar 0xffff _ -> True
      TIBigVarChar 0xffff _ -> True
      TIBigVarBinary 0xffff -> True
      _ -> False
