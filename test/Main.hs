module Main (main) where

import qualified RecordTests
import Test.Tasty (TestTree, defaultMain, testGroup)

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "Codec.Archive.Zip.Writer"
    [ RecordTests.tests
    ]
