module Main (main) where

import qualified ReadBackTests
import qualified ReadmeTests
import qualified RecordTests
import Test.Tasty (TestTree, defaultMain, testGroup)
import qualified WriterTests

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Codec.Archive.Zip.Writer"
    [ RecordTests.tests
    , WriterTests.tests
    , ReadBackTests.tests
    , ReadmeTests.tests
    ]
