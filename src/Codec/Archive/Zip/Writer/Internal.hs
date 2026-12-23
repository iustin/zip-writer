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
  ) where

import Data.Bits (shiftL, (.|.))
import Data.Time.Calendar (fromGregorian, toGregorian)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..))
import Data.Word (Word16)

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
