{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Checks how much memory the writer keeps. This is a program of its own, so
-- that nothing else runs in it and changes the numbers.
module Main (main) where

import Codec.Archive.Zip.Writer
import Control.Monad (unless, when)
import qualified Data.ByteString as BS
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..))
import Data.Word (Word64)
import GHC.Stats (GCDetails (..), RTSStats (..), getRTSStats)
import System.Exit (exitFailure)
import System.Mem (performMajorGC)

main :: IO ()
main = do
  large <- check "one file of 1 GB" 1000000 largeFile
  small <- check "100,000 small files" (100000 * 165) smallFiles
  unless (large && small) exitFailure

-- | Runs an action that measures now and then, and compares the most memory in
-- use, beyond what was in use before, with a limit in bytes.
check :: String -> Word64 -> (IO () -> IO ()) -> IO Bool
check name limit action = do
  before <- liveBytes
  peak <- newIORef before
  action (measure peak)
  used <- subtract before <$> readIORef peak
  let ok = used <= limit
  putStrLn (name ++ ": " ++ show used ++ " bytes, limit " ++ show limit ++ (if ok then ": OK" else ": FAIL"))
  return ok

measure :: IORef Word64 -> IO ()
measure peak = liveBytes >>= modifyIORef' peak . max

liveBytes :: IO Word64
liveBytes = performMajorGC >> gcdetails_live_bytes . gc <$> getRTSStats

-- | Every piece is new, so memory grows if the writer keeps any of them.
largeFile :: IO () -> IO ()
largeFile measureNow = write (\ !_ -> return ()) [entry "large" time next (0 :: Int)]
  where
    count = 32768
    next n
      | n == count = return Nothing
      | otherwise = do
          when (n `mod` 1024 == 0 || n == count - 1) measureNow
          let !piece = BS.replicate 32768 (fromIntegral n)
          return (Just (piece, n + 1))

-- | Memory grows with the number of files, up to the last one. It must not grow
-- further while the directory is sent, which is the only thing here that has
-- large pieces.
smallFiles :: IO () -> IO ()
smallFiles measureNow =
  write send [entry (T.pack ("folder/file" ++ show n)) time (next n) True | n <- [1 .. count]]
  where
    send piece = when (BS.length piece > 1000) measureNow
    count = 100000 :: Int
    next _ False = return Nothing
    next n True = do
      when (n == count) measureNow
      return (Just ("x", False))

write :: (BS.ByteString -> IO ()) -> [Entry IO] -> IO ()
write send entries = writeZip send entries >>= either (fail . show) return

time :: LocalTime
time = LocalTime (fromGregorian 2026 12 23) (TimeOfDay 3 24 10)
