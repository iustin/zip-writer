-- | Writes zips with generated names, times and contents, and reads them with
-- the @zip@ package, which starts from the directory at the end.
module ReadBackTests (tests) where

import qualified Codec.Archive.Zip as Zip
import Codec.Archive.Zip.Writer
import Control.Exception (bracket)
import Control.Monad (forM)
import Data.Bits (shiftR)
import qualified Data.ByteString as BS
import Data.List (nubBy)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Calendar (fromGregorian, gregorianMonthLength)
import Data.Time.Clock (UTCTime)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..), localTimeToUTC, utc)
import Data.Word (Word32)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (Handle, hClose, openBinaryTempFile)
import Test.QuickCheck
  ( Gen
  , Property
  , arbitrary
  , arbitraryUnicodeChar
  , choose
  , counterexample
  , elements
  , forAllShrink
  , frequency
  , ioProperty
  , listOf
  , listOf1
  , oneof
  , resize
  , shrinkList
  , suchThat
  , vectorOf
  , (.&&.)
  )
import Test.Tasty (TestTree)
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests = testProperty "Reading back gives the same names, times and data" readBack

-- | A file: its name, as given and as the @zip@ package has it, its time, and
-- the pieces of its data.
data File = File
  { fileName     :: Text
  , fileSelector :: Zip.EntrySelector
  , fileTime     :: LocalTime
  , filePieces   :: [BS.ByteString]
  }

instance Show File where
  show file = show (fileName file, fileTime file, map BS.length (filePieces file))

readBack :: Property
readBack =
  forAllShrink files (shrinkList (const [])) $ \list ->
    ioProperty $ withTemporaryFile $ \path handle -> do
      result <- writeZip (BS.hPut handle) (map toEntry list)
      hClose handle
      found <- Zip.withArchive path $ do
        entries <- Zip.getEntries
        forM (Map.toList entries) $ \(selector, description) -> do
          content <- Zip.getEntry selector
          intact <- Zip.checkEntry selector
          return (Zip.getEntryName selector, (Zip.edModTime description, content, intact))
      let expected = Map.fromList [(fileName f, (evenTime (fileTime f), BS.concat (filePieces f), True)) | f <- list]
          actual = Map.fromList found
          -- With the size of the data instead of the data, which can be large.
          summary = fmap (\(time, content, intact) -> (time, BS.length content, intact)) actual
      return $
        counterexample (show result) (result == Right ())
          .&&. counterexample ("Read back: " ++ show summary) (actual == expected)
  where
    toEntry file = entry (fileName file) (fileTime file) next (filePieces file)
    next []       = return Nothing
    next (p : ps) = return (Just (p, ps))

-- | The time as it is stored: without a zone, and rounded to an even second.
evenTime :: LocalTime -> UTCTime
evenTime (LocalTime day (TimeOfDay hour minute second)) =
  localTimeToUTC utc (LocalTime day (TimeOfDay hour minute (fromIntegral even')))
  where
    even' = 2 * (truncate second `div` 2) :: Int

files :: Gen [File]
files = nubBy sameName . mapMaybe toFile <$> listOf ((,,) <$> name <*> localTime <*> contents)
  where
    -- The package ignores the case when it compares names.
    sameName a b = fileSelector a == fileSelector b
    -- It also has its own rules for names, such as none of those reserved in
    -- Windows, so names that would not survive are left out.
    toFile (path, time, content) = do
      selector <- Zip.mkEntrySelector path
      if T.unpack (Zip.getEntryName selector) == path
        then Just (File (T.pack path) selector time content)
        else Nothing

name :: Gen FilePath
name = do
  folders <- choose (0, 3)
  parts <- vectorOf (folders + 1) (resize 12 (listOf1 character))
  return (foldr1 (\a b -> a ++ "/" ++ b) parts)
  where
    character =
      frequency
        [ (6, elements (['a' .. 'z'] ++ ['A' .. 'Z'] ++ ['0' .. '9'] ++ " ._-()&'"))
        , (1, elements "\233\223\322\1078\8364\26085\128512")
        , (1, arbitraryUnicodeChar `suchThat` (`notElem` "/\\"))
        ]

localTime :: Gen LocalTime
localTime = do
  year <- choose (1980, 2107)
  month <- choose (1, 12)
  day <- choose (1, gregorianMonthLength year month)
  time <- TimeOfDay <$> choose (0, 23) <*> choose (0, 59) <*> (fromIntegral <$> choose (0, 59 :: Int))
  return (LocalTime (fromGregorian year month day) time)

-- | Pieces of random data; some are empty, and some are large.
contents :: Gen [BS.ByteString]
contents = listOf (oneof [return BS.empty, BS.pack <$> arbitrary, noise <$> choose (1, 50000) <*> arbitrary])

-- | Data that looks random. It is much faster than generating every byte.
noise :: Int -> Word32 -> BS.ByteString
noise len = fst . BS.unfoldrN len (\x -> Just (fromIntegral (x `shiftR` 24), x * 1664525 + 1013904223))

withTemporaryFile :: (FilePath -> Handle -> IO a) -> IO a
withTemporaryFile action = do
  directory <- getTemporaryDirectory
  bracket
    (openBinaryTempFile directory "zip-writer.zip")
    (\(path, handle) -> hClose handle >> removeFile path)
    (uncurry action)
