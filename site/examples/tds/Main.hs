{-# LANGUAGE OverloadedStrings #-}
-- | ms-tds: the messages of the TDS protocol as Haskell values, written
-- and read with binary. No server is needed.
-- The parts between "-- snippet:NAME" and "-- end" are shown on the site.
module Main (main) where

import qualified Data.ByteString.Lazy as LB
import qualified Data.Text as T

import Example (check)

-- snippet:imports
import Data.Binary.Get (runGet)
import Data.Binary.Put (runPut)
import Database.Tds.Message
-- end

-- snippet:batch
-- A SQL batch, as a client sends it: the text in UTF-16, split into
-- packets of the negotiated size (512 bytes here), each with its header.
batchPackets :: T.Text -> LB.ByteString
batchPackets sql = runPut $ putClientMessage 512 (CMSqlBatch (SqlBatch sql))

-- The packets of a message: the bytes 2 and 3 of a header are the length
-- of the packet (big-endian).
packetCount :: LB.ByteString -> Int
packetCount bs
  | LB.length bs < 8 = 0
  | otherwise =
      let len = fromIntegral (LB.index bs 2) * 256 + fromIntegral (LB.index bs 3)
       in 1 + packetCount (LB.drop len bs)
-- end

-- snippet:prelogin
-- The first message of a connection, written and read back.
prelogin :: ClientMessage
prelogin = CMPrelogin $ Prelogin
  [ PLOVersion 1 0 0 0
  , PLOEncryption 0x01      -- ENCRYPT_ON
  , PLOMars 0
  ]

readBack :: ClientMessage -> ClientMessage
readBack msg = runGet getClientMessage (runPut (putClientMessage 4096 msg))
-- end

main :: IO ()
main = do
  let sql = "SELECT " <> T.intercalate ", " (map (T.pack . show) [1 .. 200 :: Int])
  -- 897 characters, 1794 bytes of UTF-16: 4 packets of at most 504 bytes
  -- of data (512 with the header of 8 bytes)
  check "packets" 4 (packetCount (batchPackets sql))
  check "prelogin" (show prelogin) (show (readBack prelogin))
  putStrLn "tds-example: OK"
