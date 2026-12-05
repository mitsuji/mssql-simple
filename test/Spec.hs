module Main (main) where

import Test.Hspec
import qualified ParamSpec
import qualified ResultSetSpec
import qualified ConnectionSpec

main :: IO ()
main = hspec $ do
  describe "Param" ParamSpec.spec
  describe "ResultSet" ResultSetSpec.spec
  describe "Connection (fake server)" ConnectionSpec.spec
