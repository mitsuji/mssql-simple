{-# LANGUAGE TemplateHaskell, MultiParamTypeClasses, FlexibleInstances, DeriveGeneric, DataKinds #-}
module Customers where

-- snippet:table
import Data.Int (Int32)
import Data.Text (Text)
import Data.Time (LocalTime)
import GHC.Generics (Generic)
import Database.HDBC.Query.TH (defineTableDefault)
import Database.Relational.Schema.SQLServer (config)

-- The table dbo.customers: the record Customers, the relation customers,
-- the column selectors id', name', email', createdAt' and insertCustomers.
-- The column types are those HDBC-mssql reads: int is Int32, datetime2 is
-- LocalTime, nvarchar is Text.
$(defineTableDefault config "dbo" "customers"
    [ ("id", [t| Int32 |])
    , ("name", [t| Text |])
    , ("email", [t| Maybe Text |])
    , ("created_at", [t| LocalTime |])
    ]
    [''Show, ''Generic] [0] (Just 0))
-- end
