-- | Tests for the records of the format: their exact bytes, written out by hand
-- from the specification.
module RecordTests (tests) where

import Codec.Archive.Zip.Writer.Internal
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import Data.ByteString.Builder (Builder, toLazyByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.Fixed (Pico)
import Data.Time.Calendar (fromGregorian, gregorianMonthLength)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..))
import Data.Word (Word8)
import Test.QuickCheck (Gen, Property, choose, forAll, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup
    "Records"
    [ dateTimeTests
    , localFileHeaderTests
    , dataDescriptorTests
    , centralFileHeaderTests
    , zip64EndTests
    , endRecordTests
    , endOfDirectoryTests
    ]

--------------------------------------------------------------------------------
-- Date and time
--------------------------------------------------------------------------------

dateTimeTests :: TestTree
dateTimeTests =
  testGroup
    "Date and time"
    [ testCase "exact bits" $
        dosDateTime (at 2026 12 23 3 24 10) @?= DosDateTime 0x1b05 0x5d97
    , testCase "an odd second is rounded down" $
        fields (at 2026 12 23 3 24 11.999) @?= (2026, 12, 23, 3, 24, 10)
    , testCase "a leap second becomes second 58" $
        fields (at 2016 12 31 23 59 60.5) @?= (2016, 12, 31, 23, 59, 58)
    , testCase "the first valid time" $
        dosDateTime (at 1980 1 1 0 0 0) @?= DosDateTime 0x0000 0x0021
    , testCase "a time before 1980 becomes the first valid one" $
        fields (at 1979 12 31 13 14 16) @?= (1980, 1, 1, 0, 0, 0)
    , testCase "the last valid time" $
        dosDateTime (at 2107 12 31 23 59 58) @?= DosDateTime 0xbf7d 0xff9f
    , testCase "a time after 2107 becomes the last valid one" $
        fields (at 2108 1 1 13 14 16) @?= (2107, 12, 31, 23, 59, 58)
    , testCase "a leap second at the very end" $
        fields (at 2107 12 31 23 59 60) @?= (2107, 12, 31, 23, 59, 58)
    , testCase "too large parts of a time become the largest ones" $
        fields (at 2026 12 23 24 60 61) @?= (2026, 12, 23, 23, 59, 58)
    , testCase "negative parts of a time become zero" $
        fields (at 2026 12 23 (-1) (-1) (-1)) @?= (2026, 12, 23, 0, 0, 0)
    , testProperty "every field is kept" everyFieldIsKept
    ]

at :: Integer -> Int -> Int -> Int -> Int -> Pico -> LocalTime
at year month day hour minute second =
  LocalTime (fromGregorian year month day) (TimeOfDay hour minute second)

-- | Reads the year, month, day, hour, minute and second back.
fields :: LocalTime -> (Int, Int, Int, Int, Int, Int)
fields time =
  ( 1980 + part date 9 0x7f
  , part date 5 0x0f
  , part date 0 0x1f
  , part clock 11 0x1f
  , part clock 5 0x3f
  , 2 * part clock 0 0x1f
  )
  where
    DosDateTime clock date = dosDateTime time
    part value position mask = fromIntegral (value `shiftR` position) .&. mask

everyFieldIsKept :: Property
everyFieldIsKept =
  forAll valid $ \(year, month, day, (hour, minute, second)) ->
    fields (at (toInteger year) month day hour minute (fromIntegral second))
      === (year, month, day, hour, minute, second - second `mod` 2)
  where
    valid :: Gen (Int, Int, Int, (Int, Int, Int))
    valid = do
      year <- choose (1980, 2107)
      month <- choose (1, 12)
      day <- choose (1, gregorianMonthLength (toInteger year) month)
      time <- (,,) <$> choose (0, 23) <*> choose (0, 59) <*> choose (0, 59)
      return (year, month, day, time)

--------------------------------------------------------------------------------
-- Records around the data of a file
--------------------------------------------------------------------------------

localFileHeaderTests :: TestTree
localFileHeaderTests =
  testGroup
    "Local file header"
    [ testCase "exact bytes, with a name in UTF-8" $
        localFileHeader exampleName exampleTime
          `isBytes` [ [0x50, 0x4b, 0x03, 0x04] -- signature
                    , [0x14, 0x00]             -- version needed: 2.0
                    , [0x08, 0x08]             -- flags: bits 3 and 11
                    , [0x00, 0x00]             -- method: stored
                    , [0x05, 0x1b]             -- time
                    , [0x97, 0x5d]             -- date
                    , [0x00, 0x00, 0x00, 0x00] -- checksum: comes later
                    , [0x00, 0x00, 0x00, 0x00] -- compressed size: comes later
                    , [0x00, 0x00, 0x00, 0x00] -- uncompressed size: comes later
                    , [0x04, 0x00]             -- name length, in bytes
                    , [0x00, 0x00]             -- extra field length
                    , [0x61, 0x2f, 0xc3, 0xa9] -- name
                    ]
    , testCase "the longest name" $ do
        let header = render (localFileHeader (BS.replicate 0xffff 0x61) exampleTime)
        BS.take 2 (BS.drop 26 header) @?= BS.pack [0xff, 0xff]
        BS.length header @?= 30 + 0xffff
    ]

dataDescriptorTests :: TestTree
dataDescriptorTests =
  testGroup
    "Data descriptor"
    [ testCase "exact bytes" $
        dataDescriptor exampleSums
          `isBytes` [ [0x50, 0x4b, 0x07, 0x08] -- signature
                    , [0x26, 0x39, 0xf4, 0xcb] -- checksum
                    , [0x09, 0x00, 0x00, 0x00] -- compressed size
                    , [0x09, 0x00, 0x00, 0x00] -- uncompressed size
                    ]
    , testCase "the largest size" $
        dataDescriptor (DataSums 0 0xfffffffe)
          `isBytes` [ [0x50, 0x4b, 0x07, 0x08]
                    , [0x00, 0x00, 0x00, 0x00]
                    , [0xfe, 0xff, 0xff, 0xff]
                    , [0xfe, 0xff, 0xff, 0xff]
                    ]
    ]

--------------------------------------------------------------------------------
-- The directory at the end
--------------------------------------------------------------------------------

centralFileHeaderTests :: TestTree
centralFileHeaderTests =
  testGroup
    "Central file header"
    [ testCase "exact bytes" $
        header 0x12345678
          `isBytes` expected [0x14, 0x00] [0x00, 0x00] [0x78, 0x56, 0x34, 0x12] []
    , testCase "the last position without ZIP64" $
        header 0xfffffffe
          `isBytes` expected [0x14, 0x00] [0x00, 0x00] [0xfe, 0xff, 0xff, 0xff] []
    , testCase "the first position with ZIP64" $
        header 0xffffffff
          `isBytes` expected
            [0x2d, 0x00]
            [0x0c, 0x00]
            [0xff, 0xff, 0xff, 0xff]
            [ [0x01, 0x00]                                     -- tag: ZIP64
            , [0x08, 0x00]                                     -- size of the rest
            , [0xff, 0xff, 0xff, 0xff, 0x00, 0x00, 0x00, 0x00] -- position
            ]
    , testCase "a position beyond 4 GB" $
        header 0x0123456789
          `isBytes` expected
            [0x2d, 0x00]
            [0x0c, 0x00]
            [0xff, 0xff, 0xff, 0xff]
            [ [0x01, 0x00]
            , [0x08, 0x00]
            , [0x89, 0x67, 0x45, 0x23, 0x01, 0x00, 0x00, 0x00]
            ]
    ]
  where
    header = centralFileHeader exampleName exampleTime exampleSums
    expected needed extraLength offset extra =
      [ [0x50, 0x4b, 0x01, 0x02] -- signature
      , [0x3f, 0x00]             -- made by: MS-DOS, version 6.3
      , needed                   -- version needed
      , [0x08, 0x08]             -- flags: bits 3 and 11
      , [0x00, 0x00]             -- method: stored
      , [0x05, 0x1b]             -- time
      , [0x97, 0x5d]             -- date
      , [0x26, 0x39, 0xf4, 0xcb] -- checksum
      , [0x09, 0x00, 0x00, 0x00] -- compressed size
      , [0x09, 0x00, 0x00, 0x00] -- uncompressed size
      , [0x04, 0x00]             -- name length
      , extraLength              -- extra field length
      , [0x00, 0x00]             -- comment length
      , [0x00, 0x00]             -- disk number
      , [0x00, 0x00]             -- internal attributes
      , [0x00, 0x00, 0x00, 0x00] -- external attributes
      , offset                   -- position of the local header
      , [0x61, 0x2f, 0xc3, 0xa9] -- name
      ]
        ++ extra

zip64EndTests :: TestTree
zip64EndTests =
  testGroup
    "ZIP64 end of the directory"
    [ testCase "exact bytes of the record" $
        zip64EndRecord exampleDirectory
          `isBytes` [ [0x50, 0x4b, 0x06, 0x06]                         -- signature
                    , [0x2c, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00] -- size of the rest
                    , [0x3f, 0x00]                                     -- made by: MS-DOS, version 6.3
                    , [0x2d, 0x00]                                     -- version needed: 4.5
                    , [0x00, 0x00, 0x00, 0x00]                         -- this disk
                    , [0x00, 0x00, 0x00, 0x00]                         -- disk of the directory
                    , [0x78, 0x56, 0x34, 0x12, 0xcd, 0x00, 0x00, 0x00] -- entries on this disk
                    , [0x78, 0x56, 0x34, 0x12, 0xcd, 0x00, 0x00, 0x00] -- entries
                    , [0x10, 0x32, 0x54, 0x76, 0x08, 0x00, 0x00, 0x00] -- size
                    , [0x01, 0x00, 0x00, 0x00, 0xab, 0x00, 0x00, 0x00] -- position
                    ]
    , testCase "exact bytes of the locator" $
        zip64EndLocator exampleDirectory
          `isBytes` [ [0x50, 0x4b, 0x06, 0x07]                         -- signature
                    , [0x00, 0x00, 0x00, 0x00]                         -- disk of the record
                    , [0x11, 0x32, 0x54, 0x76, 0xb3, 0x00, 0x00, 0x00] -- position of the record
                    , [0x01, 0x00, 0x00, 0x00]                         -- number of disks
                    ]
    ]

endRecordTests :: TestTree
endRecordTests =
  testGroup
    "End of the directory"
    [ testCase "exact bytes" $
        endRecord (Directory 0x1234 0x89abcdef 0x76543210)
          `isBytes` expected [0x34, 0x12] [0xef, 0xcd, 0xab, 0x89] [0x10, 0x32, 0x54, 0x76]
    , testCase "an empty zip" $
        endRecord (Directory 0 0 0)
          `isBytes` expected [0x00, 0x00] [0x00, 0x00, 0x00, 0x00] [0x00, 0x00, 0x00, 0x00]
    , testCase "numbers that do not fit become the largest value" $
        endRecord (Directory 0x10000 0x100000000 0x100000000)
          `isBytes` expected [0xff, 0xff] [0xff, 0xff, 0xff, 0xff] [0xff, 0xff, 0xff, 0xff]
    ]
  where
    expected entries size offset =
      [ [0x50, 0x4b, 0x05, 0x06] -- signature
      , [0x00, 0x00]             -- this disk
      , [0x00, 0x00]             -- disk of the directory
      , entries                  -- entries on this disk
      , entries                  -- entries
      , size                     -- size
      , offset                   -- position
      , [0x00, 0x00]             -- comment length
      ]

-- | When the ZIP64 records are written: from the largest value of a field on,
-- not above it.
endOfDirectoryTests :: TestTree
endOfDirectoryTests =
  testGroup
    "Limits of the directory"
    [ testCase "every number just below its limit" $ withoutZip64 (Directory 0xfffe 0xfffffffe 0xfffffffe)
    , testCase "65,535 files" $ withZip64 (Directory 0xffff 0 0)
    , testCase "65,536 files" $ withZip64 (Directory 0x10000 0 0)
    , testCase "a directory of 4 GB" $ withZip64 (Directory 0 0xffffffff 0)
    , testCase "a directory that starts at 4 GB" $ withZip64 (Directory 0 0 0xffffffff)
    ]
  where
    withoutZip64 directory =
      render (endOfDirectory directory) @?= render (endRecord directory)
    withZip64 directory =
      render (endOfDirectory directory)
        @?= BS.concat
          [ render (zip64EndRecord directory)
          , render (zip64EndLocator directory)
          , render (endRecord directory)
          ]

-- | A directory where every number is different.
exampleDirectory :: Directory
exampleDirectory =
  Directory
    { directoryEntries = 0xcd12345678
    , directorySize = 0x0876543210
    , directoryOffset = 0xab00000001
    }

--------------------------------------------------------------------------------
-- Examples and helpers
--------------------------------------------------------------------------------

-- | The data "123456789", whose checksum is the usual check value of CRC-32.
exampleSums :: DataSums
exampleSums = DataSums 0xcbf43926 9

-- | The name "a/\233" in UTF-8.
exampleName :: BS.ByteString
exampleName = BS.pack [0x61, 0x2f, 0xc3, 0xa9]

-- | 2026-12-23 03:24:10.
exampleTime :: DosDateTime
exampleTime = DosDateTime 0x1b05 0x5d97

render :: Builder -> BS.ByteString
render = LBS.toStrict . toLazyByteString

-- | Compares a record with its expected fields.
isBytes :: Builder -> [[Word8]] -> Assertion
isBytes record expected = BS.unpack (render record) @?= concat expected
