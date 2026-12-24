{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Codec.Archive.Zip.Writer
-- Copyright   : (c) 2026 Iustin Pop
-- License     : BSD-3-Clause
-- Maintainer  : Iustin Pop <iustin@k1024.org>
--
-- Writes ZIP archives as a single-pass stream, without temporary files.
--
-- 'writeZip' turns a list of entries into the bytes of a zip file. It needs two
-- things from outside: a function that sends a piece of the zip, and, for each
-- 'entry', one that gets the next piece of its data. Most streaming libraries
-- have both; the README has examples.
--
-- === Errors
--
-- The library reports its own errors as a 'ZipError', and the caller has to
-- check the result. An exception while reading an entry passes through to the
-- caller. In both cases a part of the zip has already been sent, but it lacks
-- the directory at its end.
--
-- Most programs refuse such a zip, but the caller should not rely on that. If
-- the last complete file is itself a zip, such as a @.docx@ or a @.jar@, some
-- programs find the directory of that one, and show its files without an error.
-- So the caller has to signal the failure too: an HTTP server, for example, by
-- aborting the response instead of ending it.
--
-- === Open files
--
-- The writer may stop before the end of an entry: when the entry is too large,
-- or when sending fails. It can't close a file that the entry has opened. The
-- caller's monad has to do that, for example with @ResourceT@.
--
-- === Limits
--
-- * Files are stored without compression.
-- * A single file has to be smaller than 4,294,967,295 bytes (4 GB). The zip as
--   a whole can be larger, and can have any number of files.
-- * One small record per file is kept in memory until the end. The data is not
--   kept, unless the monad does that itself: the lazy @Writer@ and @State@
--   monads can hold on to a large part of it.
-- * The checksum and the size of a file are written after its data. Some
--   programs that read a zip from front to back refuse that, such as Java's
--   @ZipInputStream@.
module Codec.Archive.Zip.Writer
  ( -- * Entries
    Entry
  , entry
  , checkName

    -- * Writing
  , writeZip
  , ZipError (..)
  ) where

import Codec.Archive.Zip.Writer.Internal
import Control.Exception (Exception)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.ByteString.Builder (Builder, shortByteString, toLazyByteString)
import qualified Data.ByteString.Lazy as LBS
import Data.ByteString.Short (ShortByteString, toShort)
import Data.Char (isAsciiLower, isAsciiUpper)
import Data.Digest.CRC32 (crc32Update)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.LocalTime (LocalTime)
import Data.Word (Word32, Word64)

-- | One file in the zip, made with 'entry'.
data Entry m = forall s. Entry Text LocalTime (s -> m (Maybe (ByteString, s))) s

-- | Describes one file. Nothing is read until 'writeZip' gets to it.
--
-- The name is stored as given, in UTF-8. A name that 'checkName' refuses is an
-- error, but only when 'writeZip' gets to it. To find out before anything is
-- sent, use 'checkName' first.
--
-- The caller has to avoid duplicate names, because programs that open the zip
-- differ in what they do with them. On Windows, and usually on macOS, names that
-- differ only in upper and lower case are duplicates too. Windows also has names
-- that it can't use, such as @a?.txt@ or @CON@; the library accepts these.
--
-- The time is rounded down to an even second. A time before 1980 becomes the
-- start of 1980, and one after 2107 the end of 2107, because the format has no
-- others. A leap second (23:59:60) is stored as second 58.
--
-- Pieces of the data can have any size, and are sent as they are. Empty ones
-- are skipped.
entry
  :: Text                              -- ^ The name, with @/@ between folders.
  -> LocalTime                         -- ^ The time of the last change.
  -> (s -> m (Maybe (ByteString, s)))  -- ^ Gets the next piece of the data and
                                       -- the rest, or 'Nothing' at the end.
  -> s                                 -- ^ Where to start.
  -> Entry m
entry = Entry

-- | Checks a name in the same way as 'writeZip', which refuses exactly the names
-- that fail here. To check all names before anything is sent:
--
-- > traverse_ checkName names
--
-- Apart from empty and too long names, it refuses those that the format forbids,
-- or that are not safe to extract:
--
-- * with a @/@ at the start, or a drive letter, such as @C:@
-- * with a @/@ at the end, which would make it a folder
-- * with a @\\@, which some programs take for a @/@
-- * with a folder or a file called @..@
-- * with a NUL character, where some programs cut the name
checkName :: Text -> Either ZipError ()
checkName name
  | T.null name                          = Left EmptyName
  | BS.length (encodeUtf8 name) > 0xffff = Left (NameTooLong name)
  | forbidden                            = Left (InvalidName name)
  | otherwise                            = Right ()
  where
    forbidden =
      "/" `T.isPrefixOf` name
        || "/" `T.isSuffixOf` name
        || T.any (`elem` ['\\', '\NUL']) name
        || ".." `elem` T.splitOn "/" name
        || hasDrive
    hasDrive = case T.unpack (T.take 2 name) of
      [letter, ':'] -> isAsciiUpper letter || isAsciiLower letter
      _             -> False

-- | Why a zip could not be written.
data ZipError
  = EmptyName
    -- ^ An entry has an empty name. Some programs would overwrite another file
    -- with it.
  | NameTooLong Text
    -- ^ The name has more than 65,535 bytes in UTF-8.
  | InvalidName Text
    -- ^ The name is forbidden or not safe; 'checkName' has the rules.
  | EntryTooLarge Text
    -- ^ The entry with this name has 4,294,967,295 bytes (4 GB) or more.
  deriving (Eq, Show)

instance Exception ZipError

-- | The directory so far: its numbers, and its records with the last one first.
--
-- The records are kept until the end. A 'ShortByteString' takes less memory for
-- that, because the garbage collector can move it.
data Records = Records !Directory [ShortByteString]

-- | Writes a zip file. Each entry is read only when its turn comes.
--
-- After an error nothing more is sent. An entry that is too large is noticed
-- before the piece that reaches the limit is sent.
writeZip
  :: Monad m
  => (ByteString -> m ())              -- ^ Sends one piece of the zip, which is
                                       -- never empty.
  -> [Entry m]
  -> m (Either ZipError ())
writeZip send = go (Records (Directory 0 0 0) [])
  where
    go (Records directory records) [] = do
      -- One lazy string, so that the many small records leave in large blocks.
      mapM_ send . LBS.toChunks . toLazyByteString $
        foldMap shortByteString (reverse records) <> endOfDirectory directory
      return (Right ())
    go records (Entry name time next start : rest)
      | Left problem <- checkName name = return (Left problem)
      | otherwise = do
          send header
          result <- sendData send next start
          case result of
            Nothing   -> return (Left (EntryTooLarge name))
            Just sums -> do
              let descriptor = render (dataDescriptor sums)
                  written = size header + fromIntegral (dataSize sums) + size descriptor
                  !records' = addRecord (centralFileHeader encoded dosTimes sums) written records
              send descriptor
              go records' rest
      where
        encoded = encodeUtf8 name
        dosTimes = dosDateTime time
        header = render (localFileHeader encoded dosTimes)

-- | Adds the record of a file, which starts where the directory would have
-- started without it, and moves the directory behind the file.
addRecord :: (Word64 -> Builder) -> Word64 -> Records -> Records
addRecord record written (Records (Directory entries bytes offset) records) =
  Records (Directory (entries + 1) (bytes + size new) (offset + written)) (short : records)
  where
    new = render (record offset)
    !short = toShort new

-- | Sends the data of an entry. The result is 'Nothing' if there is too much of
-- it; the piece that reaches the limit is not sent.
sendData
  :: Monad m
  => (ByteString -> m ())
  -> (s -> m (Maybe (ByteString, s)))
  -> s
  -> m (Maybe DataSums)
sendData send next = go 0 0
  where
    go !crc !total state = do
      result <- next state
      case result of
        Nothing -> return (Just (DataSums crc (fromIntegral total)))
        Just (piece, state')
          | BS.null piece    -> go crc total state'
          | exceeds32 total' -> return Nothing
          | otherwise        -> send piece >> go (crc32Update crc piece :: Word32) total' state'
          where
            total' = total + size piece

render :: Builder -> ByteString
render = LBS.toStrict . toLazyByteString

size :: ByteString -> Word64
size = fromIntegral . BS.length
