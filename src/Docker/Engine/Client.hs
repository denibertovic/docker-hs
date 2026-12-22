{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | A connection to a Docker daemon.
--
-- > client <- clientFromEnv
-- > containers <- containerList client mkContainerListParams {containerListParamsAll = Just True}
--
-- Requests have no timeout, since some wait for as long as a container
-- runs; bound them with "System.Timeout" where that matters.
module Docker.Engine.Client
  ( -- * Clients
    Client,
    unixClient,
    httpClient,
    clientWithManager,
    clientFromEnv,
    clientBaseUrl,
    clientApiVersion,
    withApiVersion,
    defaultSocket,
    defaultApiVersion,

    -- * The environment
    Endpoint (..),
    endpointFromEnv,

    -- * Uploads
    Body,
    bodyBytes,
    bodyFile,
    bodyStream,
    bodyChunked,

    -- * Streamed answers
    StreamResponse,
    streamStatus,
    streamHeaders,
    streamRead,
    Headers,

    -- * Errors
    DockerError (..),
    dockerErrorStatus,
  )
where

import           Control.Exception         (bracketOnError, throwIO, try)
import           Data.ByteString           (ByteString)
import qualified Data.ByteString.Lazy      as BL
import           Data.Int                  (Int64)
import           Data.List                 (isPrefixOf)
import           Data.Maybe                (fromMaybe)
import           Data.Text                 (Text)
import qualified Data.Text                 as T
import           Network.HTTP.Client       (HttpException, Manager,
                                            RequestBody (..),
                                            defaultManagerSettings,
                                            managerRawConnection, newManager,
                                            parseRequest, path, queryString,
                                            socketConnection, streamFile)
import qualified Network.Socket            as S
import           System.Environment        (lookupEnv)

import           Docker.Engine.Core

-- | The scheme and authority of request URLs, as @http://localhost:2375@.
-- Over a unix socket it only names the host header.
clientBaseUrl :: Client -> String
clientBaseUrl = coreBaseUrl

-- | The API version every path starts with, as @v1.44@. The types of
-- "Docker.Engine.Types" are those of 'defaultApiVersion'.
clientApiVersion :: Client -> Text
clientApiVersion = coreApiVersion

-- | The client, asking for another API version, as @v1.45@. A version
-- other than 'defaultApiVersion' may answer with what the types do not
-- expect.
withApiVersion :: Text -> Client -> Client
withApiVersion v c = c {coreApiVersion = v}

-- | The API version the generated types and operations are for.
defaultApiVersion :: Text
defaultApiVersion = "v1.44"

-- | Where the daemon listens unless told otherwise.
defaultSocket :: FilePath
defaultSocket = "/var/run/docker.sock"

-- | A client of the daemon listening on a unix socket. The socket is
-- opened for each connection, so this does not fail if it is missing.
unixClient :: FilePath -> IO Client
unixClient socket = do
  mgr <- newManager defaultManagerSettings {managerRawConnection = pure (\_ _ _ -> connect)}
  clientWithManager mgr "http://docker"
  where
    connect =
      bracketOnError (S.socket S.AF_UNIX S.Stream S.defaultProtocol) S.close $ \s -> do
        S.connect s (S.SockAddrUnix socket)
        socketConnection s 32768

-- | A client of the daemon at a plain HTTP URL, as @http://localhost:2375@.
-- For TLS, give a manager that has it to 'clientWithManager'. A URL that
-- does not parse, or has a path or query, throws a 'DockerConfigError'.
httpClient :: String -> IO Client
httpClient url = do
  mgr <- newManager defaultManagerSettings
  clientWithManager mgr url

-- | A client that makes its connections with the given manager, as one
-- with TLS settings, to the daemon at the URL. A URL that does not parse,
-- or has a path or query, throws a 'DockerConfigError'.
clientWithManager :: Manager -> String -> IO Client
clientWithManager mgr url = do
  parsed <- try (parseRequest base)
  case parsed of
    Left (e :: HttpException) -> bad (show e)
    Right req
      | path req `notElem` ["", "/"] || queryString req /= "" -> bad "it has a path or query"
      | otherwise -> pure (Client mgr req base defaultApiVersion)
  where
    base = reverse (dropWhile (== '/') (reverse url))
    bad why = throwIO (DockerConfigError ("the daemon's URL " <> show url <> " is not one: " <> why))

-- | A body of bytes in memory.
bodyBytes :: BL.ByteString -> Body
bodyBytes = Body . RequestBodyLBS

-- | The bytes of a file, read as they are sent.
bodyFile :: FilePath -> IO Body
bodyFile f = Body <$> streamFile f

-- | A body of the given length, written by giving the action a reader of
-- its chunks, which gives an empty one at its end.
bodyStream :: Int64 -> ((IO ByteString -> IO ()) -> IO ()) -> Body
bodyStream n give = Body (RequestBodyStream n give)

-- | A body of unknown length, sent chunked, as 'bodyStream' writes it.
bodyChunked :: ((IO ByteString -> IO ()) -> IO ()) -> Body
bodyChunked give = Body (RequestBodyStreamChunked give)
-- | Where the environment says the daemon is.
data Endpoint
  = UnixSocket FilePath
  | Http String
  deriving (Eq, Show)

-- | Read the variables the docker CLI reads: @DOCKER_HOST@ (empty is
-- unset), and @DOCKER_TLS_VERIFY@ and @DOCKER_CERT_PATH@, which ask for
-- TLS this function cannot set up. Given a lookup, so that it can be
-- tested; 'clientFromEnv' gives it 'lookupEnv'.
endpointFromEnv :: Monad m => (String -> m (Maybe String)) -> m (Either String Endpoint)
endpointFromEnv look = do
  host <- nonEmpty <$> look "DOCKER_HOST"
  tls <- any (/= Nothing) <$> mapM (fmap nonEmpty . look) ["DOCKER_TLS_VERIFY", "DOCKER_CERT_PATH"]
  pure $ case host of
    _ | tls -> Left "DOCKER_TLS_VERIFY or DOCKER_CERT_PATH is set, but clientFromEnv cannot set up TLS: build a TLS manager and use clientWithManager"
    Nothing -> Right (UnixSocket defaultSocket)
    Just h
      | "unix://" `isPrefixOf` h -> Right (UnixSocket (drop 7 h))
      | "tcp://" `isPrefixOf` h -> Right (Http ("http://" <> drop 6 h))
      | otherwise -> Left ("DOCKER_HOST " <> show h <> " is neither unix:// nor tcp://")
  where
    nonEmpty (Just "") = Nothing
    nonEmpty x = x

-- | The client the environment names, by 'endpointFromEnv', asking for the
-- API version @DOCKER_API_VERSION@ gives, as @1.45@. A version other than
-- 'defaultApiVersion' may answer with what the types do not expect.
clientFromEnv :: IO Client
clientFromEnv = do
  endpoint <- endpointFromEnv lookupEnv >>= either (throwIO . DockerConfigError) pure
  client <- case endpoint of
    UnixSocket path -> unixClient path
    Http url -> httpClient url
  version <- lookupEnv "DOCKER_API_VERSION"
  pure $ case version of
    Just v@(_ : _) -> withApiVersion (T.pack ('v' : fromMaybe v (dropV v))) client
    _ -> client
  where
    dropV ('v' : rest) = Just rest
    dropV _ = Nothing
