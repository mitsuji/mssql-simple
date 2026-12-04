module Main (main) where

import Test.Hspec
import qualified ParamSpec

main :: IO ()
main = hspec $ describe "Param" ParamSpec.spec
