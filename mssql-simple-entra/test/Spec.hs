{-# LANGUAGE OverloadedStrings #-}
-- | Tests against a fake token endpoint on localhost.
module Main (main) where

import Test.Hspec
import Control.Concurrent
import Control.Exception (bracket, try, SomeException)
import Control.Monad (forever, void)
import qualified Data.ByteString.Char8 as BC
import Data.IORef
import qualified Data.Text as T
import Data.Time (getCurrentTime, addUTCTime)
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import System.Environment (setEnv, unsetEnv)

import Database.MSSQLServer.Entra

-- | A one-response-per-connection HTTP server. The handler gets the request
-- (head and body) and returns (status, body).
withServer :: (BC.ByteString -> IO (Int, BC.ByteString)) -> (Int -> IO a) -> IO a
withServer handler act = do
  let hints = defaultHints { addrFlags = [AI_PASSIVE], addrSocketType = Stream }
  addr:_ <- getAddrInfo (Just hints) (Just "127.0.0.1") (Just "0")
  bracket (socket (addrFamily addr) Stream defaultProtocol) close $ \sock -> do
    bind sock (addrAddress addr)
    listen sock 5
    port <- socketPort sock
    tid <- forkIO $ forever $ do
      (c, _) <- accept sock
      void $ forkIO $ do
        req <- readRequest c ""
        (st, body) <- handler req
        sendAll c $ "HTTP/1.1 " <> BC.pack (show st) <> " X\r\nContent-Type: application/json\r\nContent-Length: "
                    <> BC.pack (show (BC.length body)) <> "\r\nConnection: close\r\n\r\n" <> body
        close c
    r <- act (fromIntegral port)
    killThread tid
    return r
  where
    readRequest c acc = do
      bs <- recv c 4096
      let acc' = acc <> bs
      case BC.breakSubstring "\r\n\r\n" acc' of
        (h, rest) | not (BC.null rest) ->
          let len = maybe 0 (read . BC.unpack . BC.takeWhile (/= '\r') . BC.drop 16)
                    $ lookup True [ (True, l) | l <- BC.lines h, BC.isPrefixOf "content-length: " (BC.map toLower' l) ]
          in if BC.length rest - 4 >= len || BC.null bs then return acc' else readRequest c acc'
        _ | BC.null bs -> return acc'
          | otherwise -> readRequest c acc'
    toLower' ch = if ch >= 'A' && ch <= 'Z' then toEnum (fromEnum ch + 32) else ch

main :: IO ()
main = hspec $ do
  describe "appServiceManagedIdentity" $ do
    it "sends the identity header, resource and api-version, and reads the token" $ do
      seen <- newIORef ""
      withServer (\req -> writeIORef seen req >> return (200, "{\"access_token\":\"tok1\",\"expires_on\":\"4102444800\",\"resource\":\"https://database.windows.net/\"}")) $ \port -> do
        t <- getToken (appServiceManagedIdentity ("http://127.0.0.1:" <> show port <> "/msi/token") "secret-header" (Just "cid")) sqlResource
        tokenValue t `shouldBe` "tok1"
        show (tokenExpiresAt t) `shouldBe` "2100-01-01 00:00:00 UTC"
        req <- readIORef seen
        BC.unpack req `shouldContain` "X-IDENTITY-HEADER: secret-header"
        BC.unpack req `shouldContain` "api-version=2019-08-01"
        BC.unpack req `shouldContain` "resource=https%3A%2F%2Fdatabase.windows.net%2F"
        BC.unpack req `shouldContain` "client_id=cid"
    it "retries a 500 response" $ do
      n <- newIORef (0 :: Int)
      withServer (\_ -> do
                     k <- atomicModifyIORef' n (\x -> (x + 1, x))
                     return $ if k == 0 then (500, "{}") else (200, "{\"access_token\":\"tok2\",\"expires_on\":4102444800}")) $ \port -> do
        t <- getToken (appServiceManagedIdentity ("http://127.0.0.1:" <> show port <> "/") "h" Nothing) sqlResource
        tokenValue t `shouldBe` "tok2"
        readIORef n `shouldReturn` 2
    it "does not retry a 400 response" $
      withServer (\_ -> return (400, "{\"error\":\"invalid_request\"}")) $ \port -> do
        r <- try $ getToken (appServiceManagedIdentity ("http://127.0.0.1:" <> show port <> "/") "h" Nothing) sqlResource
        either (\e -> show (e :: SomeException) `shouldContain` "400") (const $ expectationFailure "no error") r

  describe "managedIdentity" $
    it "uses IDENTITY_ENDPOINT / IDENTITY_HEADER" $
      withServer (\_ -> return (200, "{\"access_token\":\"tok3\",\"expires_on\":\"4102444800\"}")) $ \port -> do
        setEnv "IDENTITY_ENDPOINT" ("http://127.0.0.1:" <> show port <> "/msi/token")
        setEnv "IDENTITY_HEADER" "h"
        t <- getToken (managedIdentity Nothing) sqlResource
        unsetEnv "IDENTITY_ENDPOINT" >> unsetEnv "IDENTITY_HEADER"
        tokenValue t `shouldBe` "tok3"

  describe "clientSecret" $
    it "posts client credentials with the .default scope" $ do
      seen <- newIORef ""
      withServer (\req -> writeIORef seen req >> return (200, "{\"token_type\":\"Bearer\",\"access_token\":\"tok4\",\"expires_in\":3599}")) $ \port -> do
        setEnv "AZURE_AUTHORITY_HOST" ("http://127.0.0.1:" <> show port)
        t <- getToken (clientSecret "tenant1" "client1" "s3cret") sqlResource
        unsetEnv "AZURE_AUTHORITY_HOST"
        tokenValue t `shouldBe` "tok4"
        req <- BC.unpack <$> readIORef seen
        req `shouldContain` "POST /tenant1/oauth2/v2.0/token"
        req `shouldContain` "scope=https%3A%2F%2Fdatabase.windows.net%2F.default"
        req `shouldContain` "grant_type=client_credentials"
        req `shouldContain` "client_secret=s3cret"

  describe "cachedToken" $ do
    it "reuses a token until 5 minutes before it expires" $ do
      calls <- newIORef (0 :: Int)
      now <- getCurrentTime
      let src expiresIn = TokenSource $ \_ -> do
            k <- atomicModifyIORef' calls (\x -> (x + 1, x + 1))
            return $ Token (T.pack (show k)) (addUTCTime expiresIn now)
      get1 <- cachedToken (src 3600) sqlResource
      ts <- sequence [get1, get1, get1]
      ts `shouldBe` ["1", "1", "1"]
      writeIORef calls 0
      get2 <- cachedToken (src 200) sqlResource -- expires within the margin
      ts2 <- sequence [get2, get2]
      ts2 `shouldBe` ["1", "2"]

  describe "chain" $
    it "falls through to the next source and reports all errors" $ do
      let failing = TokenSource $ \_ -> ioError (userError "boom")
      now <- getCurrentTime
      t <- getToken (chain [ ("a", return Nothing)
                           , ("b", return (Just failing))
                           , ("c", return (Just (TokenSource (\_ -> return (Token "ok" now))))) ]) sqlResource
      tokenValue t `shouldBe` "ok"
      r <- try $ getToken (chain [("a", return Nothing), ("b", return (Just failing))]) sqlResource
      case r of
        Left (EntraError msg) -> do
          msg `shouldContain` "a: not available"
          msg `shouldContain` "boom"
        Right _ -> expectationFailure "no error"
