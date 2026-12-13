module Main (main) where

import Test.Hspec
import qualified ParamSpec
import qualified ResultSetSpec
import qualified ConnectionSpec
import qualified QueryParamSpec
import qualified FromRowSpec
import qualified QuerySpec
import qualified BulkSpec

main :: IO ()
main = hspec $ do
  describe "Param" ParamSpec.spec
  describe "ResultSet" ResultSetSpec.spec
  describe "Connection (fake server)" ConnectionSpec.spec
  describe "query API parameters" QueryParamSpec.spec
  describe "FromRow" FromRowSpec.spec
  describe "query API (fake server)" QuerySpec.spec
  describe "Bulk" BulkSpec.spec
