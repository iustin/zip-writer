{-# LANGUAGE OverloadedStrings #-}

-- | Runs the examples of the README, also with a zip that is cut in the middle.
module ReadmeTests (tests) where

import Codec.Archive.Zip.Writer
import Control.Exception (ErrorCall (..), IOException, bracket, throwIO, try)
import Control.Monad (forM_, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Resource (runResourceT)
import qualified Data.ByteString as BS
import Data.Conduit (runConduitRes, (.|))
import qualified Data.Conduit.Combinators as C
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8)
import Data.Time.Calendar (fromGregorian)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..))
import qualified Pipes as P
import qualified Pipes.Safe as PS
import ReadmeExamples
import qualified Streaming.Prelude as S
import System.Directory (createDirectory, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.IO (IOMode (..), hClose, openTempFile, withFile)
import System.IO.Error (isAlreadyInUseError, isDoesNotExistError)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup "README" $
    testCase "every example is in ReadmeExamples.hs" examplesAreCompiled
      : testCase "saveZip writes the same zip" saveZipWorks
      : map adapterTests adapters

examplesAreCompiled :: IO ()
examplesAreCompiled = do
  readme <- readUtf8 "README.md"
  compiled <- readUtf8 "test/ReadmeExamples.hs"
  let blocks = haskellBlocks (lines readme)
  length blocks @?= 4
  forM_ blocks $ \block ->
    assertBool ("not in test/ReadmeExamples.hs:\n" ++ block) (block `isInfixOf` compiled)
  where
    -- readFile would depend on the locale.
    readUtf8 path = T.unpack . decodeUtf8 <$> BS.readFile path

    haskellBlocks ls = case dropWhile (/= "```haskell") ls of
      []       -> []
      _ : rest -> let (block, rest') = break (== "```") rest in unlines block : haskellBlocks rest'

--------------------------------------------------------------------------------
-- The adapters
--------------------------------------------------------------------------------

type File = (Text, LocalTime, FilePath)

-- | Runs an adapter: writes a zip of these files, and passes each piece on.
data Adapter = Adapter String ((BS.ByteString -> IO ()) -> [File] -> IO ())

adapters :: [Adapter]
adapters =
  [ Adapter "plain file handle" $ \send files ->
      runResourceT (writeZip (liftIO . send) (with fileEntry files)) >>= either throwIO return
  , Adapter "conduit" $ \send files ->
      runConduitRes (zipConduit (with conduitEntry files) .| C.mapM_ (liftIO . send))
  , Adapter "streaming" $ \send files ->
      runResourceT (S.mapM_ (liftIO . send) (zipStream (with streamingEntry files)))
  , Adapter "pipes" $ \send files ->
      PS.runSafeT (P.runEffect (P.for (zipProducer (with pipesEntry files)) (liftIO . send)))
  ]
  where
    with make files = [make name time path | (name, time, path) <- files]

adapterTests :: Adapter -> TestTree
adapterTests (Adapter label run) =
  testGroup
    label
    [ testCase "writes the same zip, and closes every file" $ withFiles $ \_ files -> do
        expected <- reference files
        sent <- newIORef []
        run (modifyIORef' sent . (:)) files
        zipped <- BS.concat . reverse <$> readIORef sent
        assertBool "the zip is different" (zipped == expected)
        openFiles files >>= (@?= [])
    , testCase "closes the file when the zip is cut" $ withFiles $ \_ files -> do
        -- Fails in the middle of the first file, which has to be open then.
        count <- newIORef (0 :: Int)
        openAtCut <- newIORef []
        let send _ = do
              modifyIORef' count (+ 1)
              n <- readIORef count
              when (n == 3) $ do
                openFiles files >>= \open -> modifyIORef' openAtCut (const open)
                throwIO (ErrorCall "gone")
        result <- try (run send files)
        result @?= Left (ErrorCall "gone")
        readIORef openAtCut >>= (@?= [path | (_, _, path) <- take 1 files])
        openFiles files >>= (@?= [])
    , testCase "passes on that a file is missing" $ withFiles $ \directory files -> do
        result <- try (run (const (return ())) (files ++ [("missing", someTime, directory ++ "/missing")]))
        case result of
          Left e   -> assertBool (show e) (isDoesNotExistError (e :: IOException))
          Right () -> assertFailure "no exception"
    , testCase "turns an error into an exception" $ withFiles $ \_ files -> do
        result <- try (run (const (return ())) [("", someTime, path) | (_, _, path) <- files])
        result @?= Left EmptyName
    ]

saveZipWorks :: IO ()
saveZipWorks = withFiles $ \directory files -> do
  let path = directory ++ "/out.zip"
  saveZip path files
  expected <- reference files
  written <- BS.readFile path
  assertBool "the zip is different" (written == expected)

-- | The zip of these files, without any streaming.
reference :: [File] -> IO BS.ByteString
reference files = do
  sent <- newIORef []
  result <- writeZip (modifyIORef' sent . (:)) [entry name time (whole path) True | (name, time, path) <- files]
  result @?= Right ()
  BS.concat . reverse <$> readIORef sent
  where
    whole _ False   = return Nothing
    whole path True = (\content -> Just (content, False)) <$> BS.readFile path

-- | Which of these files are open. The runtime refuses to open a file for
-- writing while the program has it open for reading.
openFiles :: [File] -> IO [FilePath]
openFiles files = concat <$> mapM check [path | (_, _, path) <- files]
  where
    check path = do
      result <- try (withFile path AppendMode (const (return ())))
      case result of
        Right () -> return []
        Left e
          | isAlreadyInUseError e -> return [path]
          | otherwise             -> throwIO e

-- | Three files in a new directory: a large one, an empty one and a small one.
withFiles :: (FilePath -> [File] -> IO a) -> IO a
withFiles action =
  bracket newDirectory removeDirectoryRecursive $ \directory -> do
    let file name content = do
          let path = directory ++ "/" ++ name
          BS.writeFile path content
          return path
    large <- file "large" (BS.pack (take 300000 (cycle [0 .. 250])))
    empty <- file "empty" ""
    small <- file "small" "small"
    action directory [("folder/large", someTime, large), ("empty", someTime, empty), ("small", someTime, small)]
  where
    newDirectory = do
      parent <- getTemporaryDirectory
      (path, handle) <- openTempFile parent "zip-writer"
      hClose handle
      removeFile path
      createDirectory path
      return path

someTime :: LocalTime
someTime = LocalTime (fromGregorian 2026 12 23) (TimeOfDay 3 24 10)
