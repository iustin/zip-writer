{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the writer: what it sends, in which order, and how it stops.
module WriterTests (tests) where

import Codec.Archive.Zip.Writer
import Codec.Archive.Zip.Writer.Internal
import Control.Exception (ErrorCall (..), throwIO, try)
import qualified Data.ByteString as BS
import Data.ByteString.Builder (Builder, toLazyByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Int (Int64)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Writer"
    [ outputTests
    , errorTests
    , sizeLimitTests
    ]

--------------------------------------------------------------------------------
-- What is sent
--------------------------------------------------------------------------------

outputTests :: TestTree
outputTests =
  testGroup
    "Output"
    [ testCase "an empty zip is only the last record" $ do
        (sent, result) <- run []
        result @?= Right ()
        LBS.fromChunks sent @?= toLazyByteString (endRecord (Directory 0 0 0))
    , testCase "the records and the data, in order" $ do
        (sent, result) <- run [pieces "a" ["123", "456789"], pieces "bc" []]
        result @?= Right ()
        let sums = DataSums 0xcbf43926 9
            first = record (localFileHeader "a" dosTimes) <> "123456789" <> record (dataDescriptor sums)
            second = record (localFileHeader "bc" dosTimes) <> record (dataDescriptor (DataSums 0 0))
            directory =
              record (centralFileHeader "a" dosTimes sums 0)
                <> record (centralFileHeader "bc" dosTimes (DataSums 0 0) (size first))
        LBS.fromChunks sent
          @?= mconcat
            [ first
            , second
            , directory
            , record (endOfDirectory (Directory 2 (size directory) (size (first <> second))))
            ]
    , testCase "names are in UTF-8" $ do
        (sent, _) <- run [pieces "\233" []]
        BS.drop 30 (head' sent) @?= BS.pack [0xc3, 0xa9]
    , testCase "empty pieces are skipped" $ do
        (sent, _) <- run [pieces "a" ["", "x", "", "", "y", ""], pieces "b" [""]]
        assertBool "an empty piece was sent" (not (any BS.null sent))
        length sent @?= 7
    , testCase "the directory is sent in large blocks" $ do
        let count = 3000
        (sent, _) <- run [pieces (T.pack (show i)) [] | i <- [1 .. count :: Int]]
        let blocks = drop (2 * count) sent
        assertBool "no blocks" (not (null blocks))
        assertBool "a block is over 32 KB" (all ((<= 32768) . BS.length) blocks)
        assertBool ("too many blocks: " ++ show (length blocks)) (length blocks <= 6)
    , testCase "an entry is read only when its turn comes" $ do
        events <- newIORef []
        let say = modifyIORef' events . (:)
            next name n
              | n == (0 :: Int) = Nothing <$ say (name ++ " ends")
              | otherwise       = Just ("x", n - 1) <$ say (name ++ " is read")
            send piece = say (if piece == "x" then "data" else "record")
        result <- writeZip send [entry (T.pack name) time (next name) 2 | name <- ["a", "b"]]
        result @?= Right ()
        order <- reverse <$> readIORef events
        order
          @?= concat
            [ ["record", name ++ " is read", "data", name ++ " is read", "data", name ++ " ends", "record"]
            | name <- ["a", "b"]
            ]
            ++ ["record"]
    ]

--------------------------------------------------------------------------------
-- Errors
--------------------------------------------------------------------------------

errorTests :: TestTree
errorTests =
  testGroup
    "Errors"
    [ testCase "an empty name" $ stopsAt (unreadable "") EmptyName
    , testCase "a name of 65,536 bytes" $ do
        -- The limit is for the bytes in UTF-8, not for the characters.
        let name = T.replicate 32768 "\233"
        stopsAt (unreadable name) (NameTooLong name)
    , testCase "a name of 65,535 bytes" $ do
        let name = T.replicate 32767 "\233" <> "a"
        (sent, result) <- run [pieces name []]
        result @?= Right ()
        BS.length (head' sent) @?= 30 + 0xffff
    , testCase "checkName finds the same errors" $ do
        let tooLong = T.replicate 32768 "\233"
        checkName "" @?= Left EmptyName
        checkName tooLong @?= Left (NameTooLong tooLong)
        checkName (T.replicate 32767 "\233" <> "a") @?= Right ()
    , testGroup "a forbidden name" [testCase (show name) (refused name) | name <- forbidden]
    , testGroup "an unusual name" [testCase (show name) (accepted name) | name <- unusual]
    , testCase "an exception passes through" $ do
        sent <- newIORef []
        let failing = entry "bad" time next True
            next True  = return (Just ("half", False))
            next False = throwIO (ErrorCall "unreadable")
        result <- try (writeZip (modifyIORef' sent . (:)) [pieces "a" ["x"], failing, untouchable])
        result @?= (Left (ErrorCall "unreadable") :: Either ErrorCall (Either ZipError ()))
        -- The last thing sent is the data before the exception.
        readIORef sent >>= (@?= ["half"]) . take 1
    ]

  where
    forbidden =
      [ "/", "/a", "a/", "a\\b", "\\a", "C:a", "z:/a", "a:b", "..", "../a", "a/../b", "a/..", "a\NULb" ]
    refused name = do
      checkName name @?= Left (InvalidName name)
      stopsAt (unreadable name) (InvalidName name)
    unusual =
      [ "...", "..a", "a..", "a../b", ".a", "ab:c", "1:a", "\233:a", ":", " ", "a?", "CON" ]
    accepted name = do
      checkName name @?= Right ()
      (_, result) <- run [pieces name []]
      result @?= Right ()

-- | The entry stops the zip before any byte of its own. The entry before it is
-- complete, neither it nor the one after it is read, and there is no directory.
stopsAt :: Entry IO -> ZipError -> Assertion
stopsAt bad expected = do
  (sent, result) <- run [pieces "a" ["x"], bad, untouchable]
  result @?= Left expected
  (alone, _) <- run [pieces "a" ["x"]]
  sent @?= take 3 alone

--------------------------------------------------------------------------------
-- The largest file
--------------------------------------------------------------------------------

sizeLimitTests :: TestTree
sizeLimitTests =
  testGroup
    "Size of a file"
    [ testCase "4,294,967,294 bytes are accepted" $ do
        (sent, _, result) <- countData 0xfffffffe []
        result @?= Right ()
        sent @?= 0xfffffffe
    , testCase "a file after them starts beyond 4 GB" $ do
        (_, after, result) <- countData 0xfffffffe [pieces "next" []]
        result @?= Right ()
        let start = 33 + 0xfffffffe + 16
            directory = start + 34 + 16
            -- The checksum of the large file does not matter for the size.
            large = record (centralFileHeader "big" dosTimes (DataSums 0 0) 0)
            small = record (centralFileHeader "next" dosTimes (DataSums 0 0) start)
            end = small <> record (endOfDirectory (Directory 2 (size (large <> small)) directory))
        LBS.takeEnd (LBS.length end) (LBS.fromStrict (last after)) @?= end
    , testCase "4,294,967,295 bytes are refused, before the last piece" $ do
        (sent, after, result) <- countData 0xffffffff [untouchable]
        result @?= Left (EntryTooLarge "big")
        sent @?= 0xffffffff - 0xffffffff `mod` fromIntegral (BS.length block)
        after @?= []
    , testCase "an endless file is refused at the limit" $ do
        (sent, after, result) <- countData maxBound [untouchable]
        result @?= Left (EntryTooLarge "big")
        sent @?= 0x100000000 - fromIntegral (BS.length block)
        after @?= []
    ]
  where
    block = BS.replicate 0x100000 7

    -- Writes a file of this size. The result has the number of bytes of its
    -- data that were sent, and the pieces sent after them. The records are
    -- shorter than any piece of the data here. The other entries follow the
    -- file.
    countData :: Int64 -> [Entry IO] -> IO (Int64, [BS.ByteString], Either ZipError ())
    countData total others = do
      count <- newIORef 0
      after <- newIORef []
      let next left
            | left == 0 = return Nothing
            | otherwise = do
                let piece = BS.take (fromIntegral (min 0x100000 left)) block
                return (Just (piece, left - fromIntegral (BS.length piece)))
          send piece
            | BS.length piece < 1000 = modifyIORef' after (piece :)
            | otherwise = do
                modifyIORef' count (+ fromIntegral (BS.length piece))
                modifyIORef' after (const [])
      result <- writeZip send (entry "big" time next total : others)
      (,,) <$> readIORef count <*> (reverse <$> readIORef after) <*> pure result

--------------------------------------------------------------------------------
-- Helpers
--------------------------------------------------------------------------------

-- | Writes a zip, and returns the pieces that were sent.
run :: [Entry IO] -> IO ([BS.ByteString], Either ZipError ())
run entries = do
  sent <- newIORef []
  result <- writeZip (modifyIORef' sent . (:)) entries
  pieces' <- readIORef sent
  return (reverse pieces', result)

-- | An entry with this data.
pieces :: Text -> [BS.ByteString] -> Entry IO
pieces name = entry name time next
  where
    next []       = return Nothing
    next (p : ps) = return (Just (p, ps))

-- | An entry that must not be read.
untouchable :: Entry IO
untouchable = unreadable "untouchable"

-- | The same with this name.
unreadable :: Text -> Entry IO
unreadable name = entry name time (\() -> throwIO (ErrorCall "read by mistake")) ()

time :: LocalTime
time = LocalTime (fromGregorian 2026 12 23) (TimeOfDay 3 24 10)

dosTimes :: DosDateTime
dosTimes = dosDateTime time

record :: Builder -> LBS.ByteString
record = toLazyByteString

size :: Num a => LBS.ByteString -> a
size = fromIntegral . LBS.length

-- | The first piece, or an empty one if there is none.
head' :: [BS.ByteString] -> BS.ByteString
head' = BS.concat . take 1
