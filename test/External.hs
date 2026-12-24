{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TupleSections #-}

-- | Opens zips with other programs: @unzip@, 7-Zip, @bsdtar@ and Python. Their
-- own checks only cover the checksums, so the names, data, times and permissions
-- of the files are compared as well.
--
-- The zips stay in the directory @ZIP_WRITER_KEEP@ if that is set.
module Main (main) where

import Codec.Archive.Zip.Writer
import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless, void)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Int (Int64)
import Data.List (isInfixOf, sort)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, decodeUtf8With, encodeUtf8)
import Data.Text.Encoding.Error (lenientDecode)
import Data.Time.Calendar (fromGregorian)
import Data.Time.LocalTime (LocalTime (..), TimeOfDay (..), utc, utcToLocalTime)
import GHC.IO.Encoding (setFileSystemEncoding, setLocaleEncoding, utf8)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , getModificationTime
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (makeRelative, (</>))
import System.IO (IOMode (..), hClose, openTempFile, withBinaryFile)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)
import Test.Tasty (TestTree, defaultMain, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

main :: IO ()
main = do
  -- The names of the files are in UTF-8, whatever the locale is.
  setFileSystemEncoding utf8
  setLocaleEncoding utf8
  defaultMain $
    withResource newDirectory snd $ \directory ->
      testGroup "Other programs" [fixedZips (fst <$> directory), largeZip (fst <$> directory)]

--------------------------------------------------------------------------------
-- The zips
--------------------------------------------------------------------------------

-- | A file: its name, its time, the time that has to come out, and its data.
data File = File Text LocalTime LocalTime BS.ByteString

fixedZips :: IO FilePath -> TestTree
fixedZips directory =
  testGroup
    "Fixed zips"
    [ zipTests directory "empty.zip" [] $ \tool ->
        [testCase "extracts nothing" . extracts tool []]
    , zipTests directory "small.zip" (map toEntry smallFiles) $ \tool ->
        [testCase "extracts every file" . extracts tool smallFiles]
    , manyFiles 65534
    , manyFiles 65535
    , manyFiles 70000
    ]
  where
    toEntry (File name time _ content) = entry name time (return . once) (Just content)
    once = fmap (, Nothing)

    manyFiles :: Int -> TestTree
    manyFiles count =
      let names = ["folder/file" <> T.pack (show n) | n <- [1 .. count]]
          files = [entry name someTime (return . once) (Just (encodeUtf8 name)) | name <- names]
      in zipTests directory (show count ++ " files.zip") files $ \tool ->
          [ testCase "lists every file" . \zipFile -> do
              listed <- toolList tool =<< zipFile
              assertBool "the names are different" (sort listed == sort names)
          , testCase "reads the last file" . \zipFile -> do
              content <- toolRead tool (last names) =<< zipFile
              content @?= encodeUtf8 (last names)
          ]

-- | A file of the largest size, and one after it, which starts beyond 4 GB. The
-- zip needs over 4 GB in the directory for temporary files.
largeZip :: IO FilePath -> TestTree
largeZip directory =
  testGroup
    "Large zip"
    [ zipTests directory "large.zip" [largest, entry "after 4 GB.txt" someTime (return . once) (Just content)] $ \tool ->
        [ testCase "lists both files" . \zipFile -> do
            listed <- toolList tool =<< zipFile
            listed @?= ["largest.bin", "after 4 GB.txt"]
        , testCase "reads the file after 4 GB" . \zipFile -> do
            actual <- toolRead tool "after 4 GB.txt" =<< zipFile
            actual @?= content
        ]
    ]
  where
    content = "This file starts beyond 4 GB.\n"
    once = fmap (, Nothing)
    largest = entry "largest.bin" someTime next (0xfffffffe :: Int64)
    block = BS.pack (concat (replicate 4096 [0 .. 255]))
    next 0 = return Nothing
    next left =
      let piece = BS.take (fromIntegral (min left 0x100000)) block
      in return (Just (piece, left - fromIntegral (BS.length piece)))

smallFiles :: [File]
smallFiles =
  [ File "hello.txt" someTime someTime "Hello!\n"
  , File "empty file.txt" someTime someTime ""
  , File "folder/inner folder/file.txt" someTime someTime "In a folder.\n"
  , File "\233t\233/stra\223e \8364.txt" someTime someTime "Accents.\n"
  , File "\26085\26412\35486/\1087\1088\1080\1074\1077\1090.txt" someTime someTime "Other scripts.\n"
  , File "\128247.txt" someTime someTime "Beyond 16 bits.\n"
  , File "every byte.bin" someTime someTime (BS.pack [0 .. 255])
  , File "large.bin" someTime someTime (BS.replicate 3000000 0x5a)
  , File "odd second.txt" (at 2026 12 23 3 24 11) (at 2026 12 23 3 24 10) "03:24:10\n"
  , File "leap second.txt" (at 2016 12 31 23 59 60) (at 2016 12 31 23 59 58) "23:59:58\n"
  , File "before 1980.txt" (at 1970 1 1 0 0 0) (at 1980 1 1 0 0 0) "1980-01-01\n"
  , File "after 2107.txt" (at 2200 1 1 0 0 0) (at 2107 12 31 23 59 58) "2107-12-31\n"
  ]
  where
    at year month day hour minute second = LocalTime (fromGregorian year month day) (TimeOfDay hour minute second)

someTime :: LocalTime
someTime = LocalTime (fromGregorian 2026 12 23) (TimeOfDay 3 24 10)

-- | Writes a zip, and checks it with every program: with the check that the
-- program has itself, and with the given ones.
zipTests
  :: IO FilePath -> FilePath -> [Entry IO] -> (Tool -> [IO FilePath -> TestTree]) -> TestTree
zipTests directory name entries tests =
  withResource write (const (return ())) $ \zipFile ->
    testGroup
      name
      [ testGroup (toolName tool) $
          testCase "finds no errors" (zipFile >>= toolCheck tool) : map ($ zipFile) (tests tool)
      | tool <- tools
      ]
  where
    write = do
      path <- (</> name) <$> directory
      result <- withBinaryFile path WriteMode $ \handle -> writeZip (BS.hPut handle) entries
      result @?= Right ()
      return path

-- | Extracts a zip, and compares all files with the expected ones.
extracts :: Tool -> [File] -> IO FilePath -> Assertion
extracts tool files zipFile = do
  path <- zipFile
  withTemporaryDirectory $ \directory -> do
    let target = directory </> "extracted"
        normal = directory </> "normal"
    createDirectory target
    toolExtract tool path target
    found <- filesIn target
    sort (map (T.pack . makeRelative target) found) @?= sort [name | File name _ _ _ <- files]
    -- A file made here has the normal permissions of the user.
    BS.writeFile normal ""
    permissions <- getPermissions normal
    forM_ files $ \(File name _ time content) -> do
      let file = target </> T.unpack name
      actual <- BS.readFile file
      assertBool ("different data: " ++ show name) (actual == content)
      actualPermissions <- getPermissions file
      (name, actualPermissions) @?= (name, permissions)
      -- Python does not restore the times. unzip takes 2100 for a leap year, so
      -- it is a day late from 2101 on.
      unless (toolName tool == "Python" || toolName tool == "unzip" && localDay time >= fromGregorian 2101 1 1) $ do
        modified <- utcToLocalTime utc <$> getModificationTime file
        (name, modified) @?= (name, time)

filesIn :: FilePath -> IO [FilePath]
filesIn directory = do
  names <- listDirectory directory
  fmap concat $ forM names $ \name -> do
    let path = directory </> name
    isDirectory <- doesDirectoryExist path
    if isDirectory then filesIn path else return [path]

--------------------------------------------------------------------------------
-- The programs
--------------------------------------------------------------------------------

data Tool = Tool
  { toolName    :: String
  , toolCheck   :: FilePath -> IO ()
    -- ^ Reads the whole zip, and fails if something is wrong.
  , toolExtract :: FilePath -> FilePath -> IO ()
    -- ^ Extracts a zip into a directory.
  , toolList    :: FilePath -> IO [Text]
    -- ^ The names in a zip.
  , toolRead    :: Text -> FilePath -> IO BS.ByteString
    -- ^ The data of one file.
  }

tools :: [Tool]
tools =
  [ Tool
      { toolName = "unzip"
      , toolCheck = \path -> unzip' ["-tq", path]
      , toolExtract = \path target -> unzip' ["-q", path, "-d", target]
      , toolList = \path -> textLines <$> run "unzip" ["-Z1", path]
      , toolRead = \name path -> run "unzip" ["-p", path, T.unpack name]
      }
  , Tool
      { toolName = "7-Zip"
      , toolCheck = \path -> run_ "7z" ["t", path]
      , toolExtract = \path target -> run_ "7z" ["x", "-y", "-o" ++ target, path]
      , toolList = \path ->
          concatMap (maybe [] return . T.stripPrefix "Path = ") . textLines
            <$> run "7z" ["l", "-ba", "-slt", path]
      , toolRead = \name path -> run "7z" ["e", "-so", path, T.unpack name]
      }
  , Tool
      { toolName = "bsdtar"
      , toolCheck = \path -> run_ "sh" ["-c", "bsdtar -xOf \"$0\" > /dev/null", path]
      , toolExtract = \path target -> run_ "bsdtar" ["-xf", path, "-C", target]
      , toolList = \path -> textLines <$> run "bsdtar" ["-tf", path]
      , toolRead = \name path -> run "bsdtar" ["-xOf", path, T.unpack name]
      }
  , Tool
      { toolName = "Python"
      , toolCheck = \path -> python "sys.exit(z.testzip())" [path]
      , toolExtract = \path target -> python "z.extractall(sys.argv[2])" [path, target]
      , toolList = \path -> textLines <$> run "python3" (script "print('\\n'.join(z.namelist()))" [path])
      , toolRead = \name path ->
          run "python3" (script "sys.stdout.buffer.write(z.read(sys.argv[2]))" [path, T.unpack name])
      }
  ]
  where
    textLines = T.lines . decodeUtf8
    python code arguments = run_ "python3" (script code arguments)
    script code arguments =
      ["-I", "-X", "utf8", "-c", "import sys, zipfile; z = zipfile.ZipFile(sys.argv[1]); " ++ code] ++ arguments

    -- unzip warns about a zip without files, with exit code 1.
    unzip' arguments = do
      (code, output, errors) <- execute "unzip" arguments
      let isEmpty = code == ExitFailure 1 && "zipfile is empty" `isInfixOf` (BSC.unpack output ++ errors)
      unless (code == ExitSuccess || isEmpty) $ failed "unzip" arguments code output errors

run_ :: FilePath -> [String] -> IO ()
run_ program arguments = void (run program arguments)

-- | Runs a program, which has to succeed, and returns its output.
run :: FilePath -> [String] -> IO BS.ByteString
run program arguments = do
  (code, output, errors) <- execute program arguments
  if code == ExitSuccess then return output else failed program arguments code output errors

-- | Shows the end of the output as well, because some programs write their
-- errors there. It can be long, or the data of a file.
failed :: FilePath -> [String] -> ExitCode -> BS.ByteString -> String -> IO a
failed program arguments code output errors =
  assertFailure $
    unlines [unwords (program : arguments) ++ ": " ++ show code, errors, T.unpack (decodeUtf8With lenientDecode end)]
  where
    end = BS.takeEnd 2000 output

-- | Runs a program with UTF-8 and without a time zone. Its output goes through
-- files, so that it can write to both without waiting for a reader.
execute :: FilePath -> [String] -> IO (ExitCode, BS.ByteString, String)
execute program arguments = do
  environment <- filter ((`notElem` ["LC_ALL", "TZ"]) . fst) <$> getEnvironment
  withTemporaryDirectory $ \directory -> do
    let outputFile = directory </> "output"
        errorFile = directory </> "errors"
    code <-
      withBinaryFile outputFile WriteMode $ \output ->
        withBinaryFile errorFile WriteMode $ \errors -> do
          let process =
                (proc program arguments)
                  { env = Just (("LC_ALL", "C.UTF-8") : ("TZ", "UTC") : environment)
                  , std_in = NoStream
                  , std_out = UseHandle output
                  , std_err = UseHandle errors
                  }
          withCreateProcess process $ \_ _ _ handle -> waitForProcess handle
    output <- BS.readFile outputFile
    errors <- BS.readFile errorFile
    return (code, output, T.unpack (decodeUtf8With lenientDecode errors))

--------------------------------------------------------------------------------
-- Directories
--------------------------------------------------------------------------------

-- | The directory for the zips, and how to clean up.
newDirectory :: IO (FilePath, IO ())
newDirectory = do
  keep <- lookupEnv "ZIP_WRITER_KEEP"
  case keep of
    Just directory -> (directory, return ()) <$ createDirectoryIfMissing True directory
    Nothing -> (\directory -> (directory, removeDirectoryRecursive directory)) <$> temporaryDirectory

withTemporaryDirectory :: (FilePath -> IO a) -> IO a
withTemporaryDirectory = bracket temporaryDirectory removeDirectoryRecursive

temporaryDirectory :: IO FilePath
temporaryDirectory = do
  parent <- getTemporaryDirectory
  (path, handle) <- openTempFile parent "zip-writer"
  hClose handle
  removeFile path
  createDirectory path
  return path
