{-# LANGUAGE OverloadedStrings #-}

-- | Reading the bodies of the operations that stream them.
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
import           Network.HTTP.Client   (BodyReader, brConsume, brRead)

import           Docker.Engine.Client  (DockerError (..))

-- | Where a frame of multiplexed output was written.
data StdStream = Stdin | Stdout | Stderr
  deriving (Eq, Show)

-- | A reader of the frames of multiplexed output, one per call, Nothing at
-- the end. A frame is an 8-byte header (the stream, three zero bytes, a
-- big-endian length) and that many bytes.
frames :: BodyReader -> IO (IO (Maybe (StdStream, ByteString)))
frames body = do
  buffer <- newIORef B.empty
  let fill n = do
        have <- readIORef buffer
        if B.length have >= n
          then pure True
          else do
            chunk <- brRead body
            if B.null chunk
              then pure False
              else writeIORef buffer (have <> chunk) >> fill n
      take' n = do
        have <- readIORef buffer
        let (a, b) = B.splitAt n have
        writeIORef buffer b
        pure a
      next = do
        ok <- fill 8
        if not ok
          then pure Nothing
          else do
            header <- take' 8
            let size = B.foldl' (\acc w -> (acc `shiftL` 8) .|. fromIntegral w) (0 :: Int) (B.drop 4 header)
            complete <- fill size
            if not complete
              then throwIO (DockerDecodeError "a multiplexed stream" "it ends inside a frame")
              else do
                payload <- take' size
                pure (Just (streamOf (B.index header 0), payload))
  pure next
  where
    streamOf 0 = Stdin
    streamOf 2 = Stderr
    streamOf _ = Stdout

-- | Every frame of multiplexed output, in order.
readFrames :: BodyReader -> IO [(StdStream, ByteString)]
readFrames body = frames body >>= collect

-- | A reader of a body with one JSON value per line, Nothing at the end.
jsonLines :: JSON.FromJSON a => BodyReader -> IO (IO (Maybe a))
jsonLines body = do
  buffer <- newIORef B.empty
  let next = do
        have <- readIORef buffer
        case BC.elemIndex '\n' have of
          Just i -> do
            let (line, rest) = B.splitAt i have
            writeIORef buffer (B.drop 1 rest)
            if B.all (`B.elem` " \r\t") line then next else Just <$> decode line
          Nothing -> do
            chunk <- brRead body
            if B.null chunk
              then do
                writeIORef buffer B.empty
                if B.all (`B.elem` " \r\n\t") have then pure Nothing else Just <$> decode have
              else writeIORef buffer (have <> chunk) >> next
  pure next
  where
    decode line = either (throwIO . DockerDecodeError "a JSON line") pure (JSON.eitherDecodeStrict line)

-- | Every value of a body with one JSON value per line.
readJsonLines :: JSON.FromJSON a => BodyReader -> IO [a]
readJsonLines body = jsonLines body >>= collect

-- | The error a progress message reports, as a failed pull or build does
-- with @{"errorDetail": {...}, "error": "..."}@.
progressError :: JSON.Value -> Maybe Text
progressError (JSON.Object o) = case KM.lookup "error" o of
  Just (JSON.String e) -> Just e
  _ -> Nothing
progressError _ = Nothing

-- | The whole of a body.
readAll :: BodyReader -> IO ByteString
readAll body = B.concat <$> brConsume body

collect :: IO (Maybe a) -> IO [a]
collect next = go []
  where
    go acc = next >>= maybe (pure (reverse acc)) (go . (: acc))
