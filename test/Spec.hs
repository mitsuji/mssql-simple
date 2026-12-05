module Main (main) where

import Test.Hspec
import qualified ParamSpec
import qualified ResultSetSpec

main :: IO ()
main = hspec $ do
  describe "Param" ParamSpec.spec
  describe "ResultSet" ResultSetSpec.spec
