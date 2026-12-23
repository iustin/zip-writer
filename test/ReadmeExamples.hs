{-# LANGUAGE FlexibleContexts #-}

-- | The examples of the README. A test checks that every example there is in
-- this file, word for word.
module ReadmeExamples
  ( fileEntry
  , saveZip
  , conduitEntry
  , zipConduit
  , streamingEntry
  , zipStream
  , pipesEntry
  , zipProducer
  ) where

import Codec.Archive.Zip.Writer
import Control.Monad ((>=>))
import Control.Monad.Catch (MonadThrow, throwM)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Resource (MonadResource, allocate, release, runResourceT)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Conduit (ConduitT, sealConduitT)
import qualified Data.Conduit as C
import Data.Conduit.Combinators (sourceFile)
import Data.Conduit.List (unconsM)
import Data.Text (Text)
import Data.Time.LocalTime (LocalTime)
import qualified Pipes as P
import qualified Pipes.ByteString as PB
import qualified Pipes.Safe as PS
import qualified Pipes.Safe.Prelude as PS
import qualified Streaming.ByteString as Q
import qualified Streaming.Prelude as S
import System.IO (IOMode (..), hClose, openBinaryFile, withBinaryFile)

-- A plain file handle

-- | A file that is opened when its turn comes. ResourceT closes it if the
-- writer stops early.
fileEntry :: MonadResource m => Text -> LocalTime -> FilePath -> Entry m
fileEntry name time path = entry name time next Nothing
  where
    next opened = do
      (key, handle) <- maybe (allocate (openBinaryFile path ReadMode) hClose) return opened
      piece <- liftIO (BS.hGetSome handle 32768)
      if BS.null piece
        then Nothing <$ release key
        else return (Just (piece, Just (key, handle)))

-- | Writes some files into a zip.
saveZip :: FilePath -> [(Text, LocalTime, FilePath)] -> IO ()
saveZip path files =
  withBinaryFile path WriteMode $ \handle -> do
    result <- runResourceT $
      writeZip (liftIO . BS.hPut handle) [fileEntry name time file | (name, time, file) <- files]
    either throwM return result

-- conduit

conduitEntry :: MonadResource m => Text -> LocalTime -> FilePath -> Entry (ConduitT i o m)
conduitEntry name time path =
  entry name time (lift . unconsM) (sealConduitT (sourceFile path))

-- | The zip as a conduit; errors become exceptions.
zipConduit :: MonadThrow m => [Entry (ConduitT i ByteString m)] -> ConduitT i ByteString m ()
zipConduit = writeZip C.yield >=> either throwM return

-- streaming

streamingEntry :: MonadResource m => Text -> LocalTime -> FilePath -> Entry (S.Stream (S.Of o) m)
streamingEntry name time path =
  entry name time (lift . fmap (either (const Nothing) Just) . Q.unconsChunk) (Q.readFile path)

-- | The zip as a stream; errors become exceptions.
zipStream
  :: MonadThrow m
  => [Entry (S.Stream (S.Of ByteString) m)] -> S.Stream (S.Of ByteString) m ()
zipStream = writeZip S.yield >=> either (lift . throwM) return

-- pipes

pipesEntry :: PS.MonadSafe m => Text -> LocalTime -> FilePath -> Entry (P.Producer o m)
pipesEntry name time path =
  entry name time (lift . fmap (either (const Nothing) Just) . P.next)
    (PS.withBinaryFile path ReadMode PB.fromHandle)

-- | The zip as a producer; errors become exceptions.
zipProducer :: MonadThrow m => [Entry (P.Producer ByteString m)] -> P.Producer ByteString m ()
zipProducer = writeZip P.yield >=> either throwM return
