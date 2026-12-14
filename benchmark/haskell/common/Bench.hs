{-# LANGUAGE OverloadedStrings #-}
-- | What the Haskell benchmarks share with the C ones: the settings of the
-- environment, the threads and the clock, and the values of the rows the
-- insert benchmarks write (see c/bench.h).
module Bench
  ( envOr
  , benchTls
  , run
  , insertRows
  , InsertValues (..)
  , insertValues
  ) where

import Control.Concurrent.Async (forConcurrently, forConcurrently_)
import Control.Exception (bracket)
import Data.Int (Int16, Int32, Int64)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time (Day, LocalTime (..), TimeOfDay (..), addDays, fromGregorian)
import GHC.Clock (getMonotonicTime)
import System.Environment (lookupEnv)
import Text.Printf (printf)

envOr :: String -> String -> IO String
envOr name dflt = maybe dflt (\v -> if null v then dflt else v) <$> lookupEnv name

-- | BENCH_TLS=1: the whole session is encrypted; otherwise only the login.
benchTls :: IO Bool
benchTls = (== "1") <$> envOr "BENCH_TLS" "0"

-- | Open a connection on each of n threads, then start the clock, do the
-- work on all of them at once, stop the clock when the last one is done and
-- print the wall time in milliseconds.
run :: Int -> IO c -> (c -> IO ()) -> (Int -> c -> IO ()) -> IO ()
run n open close' work = do
  conns <- forConcurrently [0 .. n - 1] (const open)
  bracket (return conns) (mapM_ close') $ \cs -> do
    t0 <- getMonotonicTime
    forConcurrently_ (zip [0 ..] cs) (uncurry work)
    t1 <- getMonotonicTime
    printf "%.0f\n" ((t1 - t0) * 1000)

insertRows :: Int
insertRows = 1000

-- | The values of row i of thread t.
data InsertValues = InsertValues
  { v01 :: !Int32
  , v02 :: !Int64
  , v03 :: !Int16
  , v04 :: !Bool
  , v05 :: !Double
  , v06 :: !Rational        -- ^ decimal(18,4)
  , v07 :: !Text
  , v08 :: !(Maybe Text)
  , v09 :: !Text            -- ^ varchar
  , v10 :: !Day
  , v11 :: !LocalTime
  , v12 :: !(Maybe Int32)
  }

insertValues :: Int -> Int -> InsertValues
insertValues t i = InsertValues
  { v01 = fromIntegral i
  , v02 = fromIntegral t * 1000000 + fromIntegral i
  , v03 = fromIntegral (i `mod` 1000)
  , v04 = odd i
  , v05 = fromIntegral i * 0.5
  , v06 = fromIntegral i + 0.25
  , v07 = "name-" <> s
  , v08 = if i `mod` 3 == 0 then Nothing else Just ("コメント " <> s)
  , v09 = "code-" <> s
  , v10 = addDays (fromIntegral i) (fromGregorian 2000 1 1)
  , v11 = LocalTime (fromGregorian 2020 1 1)
                    (TimeOfDay (i `div` 3600) (i `div` 60 `mod` 60) (fromIntegral (i `mod` 60)))
  , v12 = if odd i then Nothing else Just (fromIntegral i * 2)
  }
  where s = T.pack (show i)
