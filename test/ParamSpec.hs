{-# LANGUAGE OverloadedStrings #-}
module ParamSpec (spec) where

import Test.Hspec
import Control.Exception (evaluate)
import qualified Data.ByteString as B
import qualified Data.Text as T
import Data.Fixed (Fixed(..))

import Database.Tds.Message
import Database.Tds.Primitives.Fixed
import Database.MSSQLServer.Query

typeInfo :: RpcParam a -> TypeInfo
typeInfo (RpcParamVal _ ti _) = ti
typeInfo (RpcParamRef _ ti _) = ti
typeInfo (RpcParamDefVal _ ti _) = ti
typeInfo (RpcParamDefRef _ ti _) = ti

scaleOf :: RpcParam a -> Int
scaleOf p = case typeInfo p of
  TIDecimalN _ s -> fromIntegral s
  TINumericN _ s -> fromIntegral s
  ti -> error (show ti)

spec :: Spec
spec = do
  describe "decimalVal / numericVal" $
    it "derives the scale from the Fixed resolution" $ do
      [ scaleOf (decimalVal "" 38 (Right (1 :: Fixed0)))
        , scaleOf (decimalVal "" 38 (Right (1 :: Fixed1)))
        , scaleOf (decimalVal "" 38 (Right (1 :: Fixed3)))
        , scaleOf (decimalVal "" 38 (Right (1 :: Fixed6)))
        , scaleOf (decimalVal "" 38 (Right (1 :: Fixed9)))
        , scaleOf (decimalVal "" 38 (Right (1 :: Fixed12)))
        , scaleOf (decimalVal "" 38 (Right (1 :: Fixed18)))
        , scaleOf (numericVal "" 38 (Right (1 :: Fixed36)))
        , scaleOf (numericVal "" 38 (Right (1 :: Fixed38)))
        ] `shouldBe` [0,1,3,6,9,12,18,36,38]

  describe "nvarcharVal" $ do
    it "declares the length in UTF-16 bytes (surrogate pairs count as 4 bytes)" $
      case typeInfo (nvarcharVal "" (Just (T.pack "a\x20BB7"))) of
        TINVarChar len _ -> len `shouldBe` 6
        ti -> expectationFailure (show ti)
    it "rejects values longer than 4000 UTF-16 code units instead of corrupting the length" $ do
      let p = nvarcharVal "" (Just (T.replicate 4001 "x"))
      evaluate (typeInfo p `seq` ()) `shouldThrow` anyErrorCall

  describe "varbinaryVal" $
    it "rejects values longer than 8000 bytes" $ do
      let p = varbinaryVal "" (Just (B.replicate 8001 0))
      evaluate (typeInfo p `seq` ()) `shouldThrow` anyErrorCall
