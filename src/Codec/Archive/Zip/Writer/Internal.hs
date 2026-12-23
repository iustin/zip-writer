-- |
-- Module      : Codec.Archive.Zip.Writer.Internal
-- Copyright   : (c) 2026 Iustin Pop
-- License     : BSD-3-Clause
-- Maintainer  : Iustin Pop <iustin@k1024.org>
--
-- __Internal module.__ This module is exposed for testing and inspection only;
-- it is outside the Package Versioning Policy (PVP) and may change without
-- notice in any release. Prefer importing "Codec.Archive.Zip.Writer".
--
-- The fixed records of the ZIP format, as pure functions. Each one lists its
-- fields in the order of the format's specification, PKWARE's
-- <https://pkware.cachefly.net/webdocs/casestudies/APPNOTE.TXT APPNOTE.TXT>
-- (checked against version 6.3.11), so that the two can be read side by side.
-- Section numbers in the comments refer to that document.
module Codec.Archive.Zip.Writer.Internal
  ( -- * Date and time
    DosDateTime (..)
  , dosDateTime

    -- * Records around the data of a file
  , localFileHeader
  , DataSums (..)
  , dataDescriptor

    -- * The directory at the end
  , centralFileHeader
  , Directory (..)
  , zip64EndRecord
  , zip64EndLocator
  , endRecord
  , endOfDirectory
  , exceeds32
  ) where

import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import Data.ByteString.Builder (Builder, byteString, word16LE, word32LE, word64LE)
import Data.Time.Calendar (fromGregorian, toGregorian)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..))
import Data.Word (Word16, Word32, Word64)

-- | A date and time in the MS-DOS format (4.4.6).
data DosDateTime = DosDateTime
  { dosTime :: !Word16
    -- ^ Hour (5 bits), minute (6 bits), and second divided by two (5 bits).
  , dosDate :: !Word16
    -- ^ Year since 1980 (7 bits), month (4 bits), and day (5 bits).
  }
  deriving (Eq, Show)

-- | Converts a time, rounding it down to an even second.
--
-- The format has the years 1980 to 2107. A time outside them becomes the first
-- or the last valid one. A leap second (23:59:60) is stored as second 58,
-- because some programs reject second 60. An hour, minute or second that does
-- not exist, which t'TimeOfDay' allows, also becomes the nearest valid one.
dosDateTime :: LocalTime -> DosDateTime
dosDateTime time =
  DosDateTime
    { dosTime = bits (within 23 hour) 11 .|. bits (within 59 minute) 5 .|. bits (within 58 second `div` 2) 0
    , dosDate = bits (year - 1980) 9 .|. bits month 5 .|. bits day 0
    }
  where
    LocalTime date (TimeOfDay hour minute seconds) = max earliest (min latest time)
    (year, month, day) = toGregorian date
    second = truncate seconds :: Int
    within largest = max 0 . min largest
    earliest = LocalTime (fromGregorian 1980 1 1) (TimeOfDay 0 0 0)
    latest = LocalTime (fromGregorian 2107 12 31) (TimeOfDay 23 59 58)

    bits :: Integral a => a -> Int -> Word16
    bits value position = fromIntegral value `shiftL` position

-- | The record before the data of a file (4.3.7).
--
-- The checksum and the sizes are not known yet; they follow the data, in the
-- data descriptor. The name is in UTF-8, and has to be at most 65,535 bytes
-- long.
localFileHeader :: BS.ByteString -> DosDateTime -> Builder
localFileHeader name time =
  mconcat
    [ word32LE 0x04034b50           -- local file header signature
    , word16LE versionBasic         -- version needed to extract
    , word16LE flags                -- general purpose bit flag
    , word16LE methodStored         -- compression method
    , word16LE (dosTime time)       -- last mod file time
    , word16LE (dosDate time)       -- last mod file date
    , word32LE 0                    -- crc-32
    , word32LE 0                    -- compressed size
    , word32LE 0                    -- uncompressed size
    , word16LE (length16 name)      -- file name length
    , word16LE 0                    -- extra field length
    , byteString name               -- file name
    ]

-- | What is known about the data of a file once it has been sent.
--
-- The size has to be below 4,294,967,295 bytes: that value itself means that
-- the size is in a ZIP64 field, and those are not supported for sizes.
data DataSums = DataSums
  { dataCrc  :: !Word32
  , dataSize :: !Word32
  }
  deriving (Eq, Show)

-- | The record after the data of a file (4.3.9).
--
-- The signature is optional in the format, but many programs expect it.
dataDescriptor :: DataSums -> Builder
dataDescriptor sums =
  mconcat
    [ word32LE 0x08074b50           -- data descriptor signature
    , word32LE (dataCrc sums)       -- crc-32
    , word32LE (dataSize sums)      -- compressed size
    , word32LE (dataSize sums)      -- uncompressed size
    ]

-- | The record of a file in the directory at the end (4.3.12).
--
-- The last argument is the position of the file's 'localFileHeader'. From
-- 4,294,967,295 on it does not fit, so it goes into a ZIP64 field, and only
-- then does the file ask for a program that knows ZIP64.
centralFileHeader :: BS.ByteString -> DosDateTime -> DataSums -> Word64 -> Builder
centralFileHeader name time sums offset =
  mconcat
    [ word32LE 0x02014b50           -- central file header signature
    , word16LE versionMadeBy        -- version made by
    , word16LE versionNeeded        -- version needed to extract
    , word16LE flags                -- general purpose bit flag
    , word16LE methodStored         -- compression method
    , word16LE (dosTime time)       -- last mod file time
    , word16LE (dosDate time)       -- last mod file date
    , word32LE (dataCrc sums)       -- crc-32
    , word32LE (dataSize sums)      -- compressed size
    , word32LE (dataSize sums)      -- uncompressed size
    , word16LE (length16 name)      -- file name length
    , word16LE extraLength          -- extra field length
    , word16LE 0                    -- file comment length
    , word16LE 0                    -- disk number start
    , word16LE 0                    -- internal file attributes
    , word32LE 0                    -- external file attributes
    , word32LE (limit32 offset)     -- relative offset of local header
    , byteString name               -- file name
    , extra                         -- extra field
    ]
  where
    (versionNeeded, extraLength, extra)
      | exceeds32 offset = (versionZip64, 12, zip64Offset offset)
      | otherwise        = (versionBasic, 0, mempty)

-- | The ZIP64 extra field, with only a position in it (4.5.3).
zip64Offset :: Word64 -> Builder
zip64Offset offset =
  mconcat
    [ word16LE 0x0001               -- tag for this "extra" block type
    , word16LE 8                    -- size of this "extra" block
    , word64LE offset               -- relative header offset
    ]

-- | The directory as a whole: all its 'centralFileHeader's.
data Directory = Directory
  { directoryEntries :: !Word64
    -- ^ How many files it has.
  , directorySize    :: !Word64
    -- ^ Its size in bytes.
  , directoryOffset  :: !Word64
    -- ^ The position where it starts.
  }
  deriving (Eq, Show)

-- | The ZIP64 record after the directory (4.3.14).
zip64EndRecord :: Directory -> Builder
zip64EndRecord directory =
  mconcat
    [ word32LE 0x06064b50                    -- zip64 end of central dir signature
    , word64LE 44                            -- size of the rest of this record
    , word16LE versionMadeBy                 -- version made by
    , word16LE versionZip64                  -- version needed to extract
    , word32LE 0                             -- number of this disk
    , word32LE 0                             -- disk where the directory starts
    , word64LE (directoryEntries directory)  -- number of entries on this disk
    , word64LE (directoryEntries directory)  -- number of entries
    , word64LE (directorySize directory)     -- size of the central directory
    , word64LE (directoryOffset directory)   -- offset of the central directory
    ]

-- | The record that says where the 'zip64EndRecord' is: right after the
-- directory (4.3.15).
zip64EndLocator :: Directory -> Builder
zip64EndLocator directory =
  mconcat
    [ word32LE 0x07064b50                    -- zip64 end of central dir locator signature
    , word32LE 0                             -- disk of the zip64 end record
    , word64LE position                      -- offset of the zip64 end record
    , word32LE 1                             -- total number of disks
    ]
  where
    position = directoryOffset directory + directorySize directory

-- | The last record of every zip file (4.3.16). A number that does not fit
-- becomes the largest value of its field, which means "see the ZIP64 record".
endRecord :: Directory -> Builder
endRecord directory =
  mconcat
    [ word32LE 0x06054b50                    -- end of central dir signature
    , word16LE 0                             -- number of this disk
    , word16LE 0                             -- disk where the directory starts
    , word16LE entries                       -- number of entries on this disk
    , word16LE entries                       -- number of entries
    , word32LE (limit32 (directorySize directory))   -- size of the central directory
    , word32LE (limit32 (directoryOffset directory)) -- offset of the central directory
    , word16LE 0                             -- .ZIP file comment length
    ]
  where
    entries = limit16 (directoryEntries directory)

-- | Everything that follows the directory: the ZIP64 records if one of the
-- numbers needs them, and the 'endRecord'.
endOfDirectory :: Directory -> Builder
endOfDirectory directory
  | needsZip64 = zip64EndRecord directory <> zip64EndLocator directory <> endRecord directory
  | otherwise  = endRecord directory
  where
    needsZip64 =
      exceeds16 (directoryEntries directory)
        || exceeds32 (directorySize directory)
        || exceeds32 (directoryOffset directory)

-- | The system is VFAT (14, the upper byte), so that no file permissions are
-- implied, and programs use the normal ones of the user. MS-DOS (0) would do the
-- same, but @unzip@ then takes the names for an old character set, even if they
-- are marked as UTF-8. The number for NTFS is not the same in all programs.
--
-- The version is 6.3, which has the newest feature in use, names
-- marked as UTF-8 (4.4.2).
--
-- This only describes the writer. What a program needs to read a file is lower,
-- because the specification does not list such names among the features that
-- need a certain version (4.4.3.2).
versionMadeBy :: Word16
versionMadeBy = 14 `shiftL` 8 .|. 63

-- | The version of the format that has ZIP64: 4.5 (4.4.3).
versionZip64 :: Word16
versionZip64 = 45

-- | Whether a value has to go into a ZIP64 field instead of a 16-bit one. The
-- largest 16-bit value counts as well, because it means "see the ZIP64 field".
exceeds16 :: Word64 -> Bool
exceeds16 = (>= 0xffff)

-- | Whether a value has to go into a ZIP64 field instead of a 32-bit one. The
-- largest 32-bit value counts as well, because it means "see the ZIP64 field".
exceeds32 :: Word64 -> Bool
exceeds32 = (>= 0xffffffff)

-- | The value for a 16-bit field, or the largest one if it does not fit.
limit16 :: Word64 -> Word16
limit16 = fromIntegral . min 0xffff

-- | The value for a 32-bit field, or the largest one if it does not fit.
limit32 :: Word64 -> Word32
limit32 = fromIntegral . min 0xffffffff

-- | The version of the format that a program needs for a plain file: 2.0. The
-- specification has 1.0 as the default (4.4.3.2), but 2.0 is usual, and every
-- program knows it.
versionBasic :: Word16
versionBasic = 20

-- | Bit 3: the checksum and sizes come after the data. Bit 11: the name is in
-- UTF-8 (4.4.4).
flags :: Word16
flags = 0x0808

-- | The data is not compressed (4.4.5).
methodStored :: Word16
methodStored = 0

length16 :: BS.ByteString -> Word16
length16 = fromIntegral . BS.length
