{-# LANGUAGE OverloadedStrings #-}

-- | Reading the bodies of the operations that stream them. Each reader
-- here takes the action that gives the next chunk, as
-- 'Docker.Engine.Client.streamRead' of the answer, and an empty one at
-- its end: @readFrames (streamRead resp)@.
--
-- A container without a TTY multiplexes its output: 'frames' splits it
-- into what it wrote to stdout and to stderr. Pulling, pushing, building
-- and loading images, and events, answer with one JSON value per line:
-- 'jsonLines' decodes them, and 'progressError' finds the failure a pull
-- or build reports in its stream though its status is 200.
module Docker.Engine.Stream
  ( -- * Multiplexed output
    StdStream (..),
    frames,
    readFrames,

    -- * JSON lines
    jsonLines,
    readJsonLines,
    progressError,

    -- * Bytes
    readAll,
  )
where

import           Control.Exception     (throwIO)
import qualified Data.Aeson            as JSON
import qualified Data.Aeson.KeyMap     as KM
import           Data.Bits             (shiftL, (.|.))
import           Data.ByteString       (ByteString)
import qualified Data.ByteString       as B
import qualified Data.ByteString.Char8 as BC
import           Data.IORef            (newIORef, readIORef, writeIORef)
import           Data.Text             (Text)

import           Docker.Engine.Core    (DockerError (..))

-- | Where a frame of multiplexed output was written. 'Systemerr' carries
-- the daemon's own error, as of a failed exec.
data StdStream = Stdin | Stdout | Stderr | Systemerr
  deriving (Eq, Show)

-- | A reader of the frames of multiplexed output, one per call, Nothing at
-- the end. A frame is an 8-byte header (the stream, three zero bytes, a
-- big-endian length) and that many bytes.
--
-- Only a container without a TTY multiplexes its output: read that of one
-- with @Tty@ set with 'readAll'. A header that is not a frame's, or a
-- stream that ends inside a frame, throws a 'DockerDecodeError'.
frames :: IO ByteString -> IO (IO (Maybe (StdStream, ByteString)))
frames body = do
  buffer <- newIORef B.empty
  let -- Read until n bytes are buffered, concatenating once.
      fill n = do
        have <- readIORef buffer
        if B.length have >= n
          then pure True
          else do
            let go acc len
                  | len >= n = pure (True, acc)
                  | otherwise = do
                      chunk <- body
                      if B.null chunk then pure (False, acc) else go (chunk : acc) (len + B.length chunk)
            (ok, chunks) <- go [] (B.length have)
            writeIORef buffer (B.concat (have : reverse chunks))
            pure ok
      take' n = do
        have <- readIORef buffer
        let (a, b) = B.splitAt n have
        writeIORef buffer b
        pure a
      next = do
        ok <- fill 8
        if not ok
          then do
            rest <- readIORef buffer
            if B.null rest then pure Nothing else broken "it ends inside a frame's header"
          else do
            header <- take' 8
            stream <- maybe (broken ("a frame cannot start with " <> show (B.unpack header) <> "; is it a TTY's output?")) pure (streamOf header)
            let size = B.foldl' (\acc w -> (acc `shiftL` 8) .|. fromIntegral w) (0 :: Int) (B.drop 4 header)
            complete <- fill size
            if not complete
              then broken "it ends inside a frame"
              else do
                payload <- take' size
                pure (Just (stream, payload))
  pure next
  where
    broken = throwIO . DockerDecodeError "a multiplexed stream"
    streamOf header
      | B.take 3 (B.drop 1 header) /= B.replicate 3 0 = Nothing
      | otherwise = case B.index header 0 of
          0 -> Just Stdin
          1 -> Just Stdout
          2 -> Just Stderr
          3 -> Just Systemerr
          _ -> Nothing

-- | Every frame of multiplexed output, in order.
readFrames :: IO ByteString -> IO [(StdStream, ByteString)]
readFrames body = frames body >>= collect

-- | A reader of a body with one JSON value per line, Nothing at the end.
-- Blank lines are skipped, and a line may end with CRLF.
jsonLines :: JSON.FromJSON a => IO ByteString -> IO (IO (Maybe a))
jsonLines body = do
  buffer <- newIORef B.empty
  let next = do
        have <- readIORef buffer
        case BC.elemIndex '\n' have of
          Just i -> do
            let (line, rest) = B.splitAt i have
            writeIORef buffer (B.drop 1 rest)
            if blank line then next else Just <$> decode line
          Nothing -> more [have]
      -- Read chunks until one has a newline, concatenating once.
      more acc = do
        chunk <- body
        if B.null chunk
          then do
            let rest = B.concat (reverse acc)
            writeIORef buffer B.empty
            if blank rest then pure Nothing else Just <$> decode rest
          else
            if BC.elem '\n' chunk
              then writeIORef buffer (B.concat (reverse (chunk : acc))) >> next
              else more (chunk : acc)
  pure next
  where
    blank = B.all (`B.elem` " \r\n\t")
    decode line = either (throwIO . DockerDecodeError "a JSON line") pure (JSON.eitherDecodeStrict line)

-- | Every value of a body with one JSON value per line.
readJsonLines :: JSON.FromJSON a => IO ByteString -> IO [a]
readJsonLines body = jsonLines body >>= collect

-- | The error a progress message reports, as a failed pull or build does
-- with @{"errorDetail": {...}, "error": "..."}@.
progressError :: JSON.Value -> Maybe Text
progressError (JSON.Object o) = case KM.lookup "error" o of
  Just (JSON.String e) -> Just e
  _ -> Nothing
progressError _ = Nothing

-- | The whole of a body.
readAll :: IO ByteString -> IO ByteString
readAll body = B.concat <$> go []
  where
    go acc = do
      chunk <- body
      if B.null chunk then pure (reverse acc) else go (chunk : acc)

collect :: IO (Maybe a) -> IO [a]
collect next = go []
  where
    go acc = next >>= maybe (pure (reverse acc)) (go . (: acc))
