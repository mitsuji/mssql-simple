{-# LANGUAGE OverloadedStrings #-}
module QueryParamSpec (spec) where

import Test.Hspec
import Control.Exception (evaluate)
import qualified Data.ByteString.Lazy as LB
import qualified Data.ByteString as B
import qualified Data.Text as T
import Data.Fixed (Fixed, E2, E6)
import Data.Int (Int32)
import Data.Time (fromGregorian, UTCTime(..))

import Database.MSSQLServer.Query
import Database.MSSQLServer.Query.Param (Param(..), paramDeclarations, sqlTypeName, executeSqlRequest)
import Database.Tds.Message

spec :: Spec
spec = do
  it "declares parameters from the Haskell types" $
    paramDeclarations [ "@a" =: (1 :: Int), "@b" =: (1 :: Int32), "@c" =: True, "@d" =: (1 :: Double)
                      , "@e" =: ("x" :: T.Text), "@f" =: B.empty, "@g" =: fromGregorian 2024 1 1
                      , "@h" =: UTCTime (fromGregorian 2024 1 1) 0, "@i" =: (1 :: Fixed E2), "@j" =: (Nothing :: Maybe (Fixed E6)) ]
      `shouldBe` "@a bigint, @b int, @c bit, @d float, @e nvarchar(4000), @f varbinary(8000), @g date, @h datetime2(7), @i decimal(38,2), @j decimal(38,6)"
  it "uses nvarchar(max) / varbinary(max) for long values" $
    paramDeclarations [ "@a" =: T.replicate 4001 "x", "@b" =: B.replicate 8001 0, "@c" =: T.replicate 4000 "x" ]
      `shouldBe` "@a nvarchar(max), @b varbinary(max), @c nvarchar(4000)"
  it "sends Nothing as NULL with the type of the value" $ do
    let Param _ _ rb = "@a" =: (Nothing :: Maybe Int)
    rb `shouldBe` Nothing
    paramDeclarations ["@a" =: (Nothing :: Maybe T.Text)] `shouldBe` "@a nvarchar(4000)"
  it "sends a short statement and its declarations as nvarchar(4000), a long one as nvarchar(max)" $ do
    let types r = case r of
          RpcRequest [RpcReqBatchProcId 10 _ ps] -> [ ti | RpcReqBatchParam _ _ ti _ <- ps ]
          _ -> error "unexpected request"
    map sqlTypeName (types (executeSqlRequest "SELECT @a" ["@a" =: (1 :: Int)])) `shouldBe` ["nvarchar(4000)", "nvarchar(4000)", "bigint"]
    map sqlTypeName (types (executeSqlRequest (T.replicate 4001 " ") ["@a" =: (1 :: Int)])) `shouldBe` ["nvarchar(max)", "nvarchar(4000)", "bigint"]
  it "rejects an Integer out of the range of bigint" $ do
    let Param _ _ rb = "@a" =: (2 ^ (63 :: Int) :: Integer)
    evaluate (maybe 0 LB.length rb) `shouldThrow` anyErrorCall
    let Param _ _ rb' = "@a" =: (2 ^ (63 :: Int) - 1 :: Integer)
    fmap LB.length rb' `shouldBe` Just 8
