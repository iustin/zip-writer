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
  ) where

import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import Data.ByteString.Builder (Builder, byteString, word16LE, word32LE)
import Data.Time.Calendar (fromGregorian, toGregorian)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..))
import Data.Word (Word16, Word32)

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
-- because some programs reject second 60.
dosDateTime :: LocalTime -> DosDateTime
dosDateTime time =
  DosDateTime
    { dosTime = bits hour 11 .|. bits minute 5 .|. bits (min 29 (second `div` 2)) 0
    , dosDate = bits (year - 1980) 9 .|. bits month 5 .|. bits day 0
    }
  where
    LocalTime date (TimeOfDay hour minute seconds) = max earliest (min latest time)
    (year, month, day) = toGregorian date
    second = truncate seconds :: Int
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

-- | The version of the format that a program needs for a plain file: 2.0
-- (4.4.3).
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
