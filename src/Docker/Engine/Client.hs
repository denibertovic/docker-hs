{-# LANGUAGE OverloadedStrings #-}

-- | A connection to a Docker daemon.
--
-- > client <- clientFromEnv
-- > containers <- containerList client mkContainerListParams {containerListParamsAll = Just True}
--
-- Requests have no timeout, since some wait for as long as a container
-- runs; bound them with "System.Timeout" where that matters.
module Docker.Engine.Client
  ( -- * Clients
    Client (..),
    unixClient,
    httpClient,
    clientWithManager,
    clientFromEnv,
    defaultSocket,
    defaultApiVersion,

    -- * The environment
    Endpoint (..),
    endpointFromEnv,

    -- * Errors
    DockerError (..),
  )
where

import           Control.Exception            (Exception, bracketOnError,
                                               throwIO)
import           Data.List                    (isPrefixOf)
import           Data.Maybe                   (fromMaybe)
import           Data.Text                    (Text)
import qualified Data.Text                    as T
import           Network.HTTP.Client          (HttpException, Manager,
                                               defaultManagerSettings,
                                               managerRawConnection, newManager)
import           Network.HTTP.Client.Internal (makeConnection)
import qualified Network.Socket               as S
import qualified Network.Socket.ByteString    as SBS
import           System.Environment           (lookupEnv)

-- | A daemon to talk to: how to reach it, and the API version to ask for.
data Client = Client
  { -- | The manager every request goes through.
    clientManager    :: Manager
    -- | The scheme and authority of request URLs, as @http://localhost:2375@.
    -- Over a unix socket it only names the host header.
  , clientBaseUrl    :: String
    -- | The API version every path starts with, as @v1.44@. The types of
    -- "Docker.Engine.Types" are those of 'defaultApiVersion'.
  , clientApiVersion :: Text
  }

instance Show Client where
  show c = "Client " <> show (clientBaseUrl c) <> " " <> show (clientApiVersion c)

-- | The API version the generated types and operations are for.
defaultApiVersion :: Text
defaultApiVersion = "v1.44"

-- | Where the daemon listens unless told otherwise.
defaultSocket :: FilePath
defaultSocket = "/var/run/docker.sock"

-- | A client of the daemon listening on a unix socket.
unixClient :: FilePath -> IO Client
unixClient socket = do
  mgr <- newManager defaultManagerSettings {managerRawConnection = pure (\_ _ _ -> connect)}
  pure (Client mgr "http://docker" defaultApiVersion)
  where
    connect =
      bracketOnError (S.socket S.AF_UNIX S.Stream S.defaultProtocol) S.close $ \s -> do
        S.connect s (S.SockAddrUnix socket)
        makeConnection (SBS.recv s 32768) (SBS.sendAll s) (S.close s)

-- | A client of the daemon at a plain HTTP URL, as @http://localhost:2375@.
-- For TLS, give a manager that has it to 'clientWithManager'.
httpClient :: String -> IO Client
httpClient url = do
  mgr <- newManager defaultManagerSettings
  pure (clientWithManager mgr url)

-- | A client that makes its connections with the given manager, as one
-- with TLS settings, to the daemon at the URL.
clientWithManager :: Manager -> String -> Client
clientWithManager mgr url = Client mgr (stripSlash url) defaultApiVersion
  where
    stripSlash = reverse . dropWhile (== '/') . reverse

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
    Just v@(_ : _) -> client {clientApiVersion = T.pack ('v' : fromMaybe v (dropV v))}
    _ -> client
  where
    dropV ('v' : rest) = Just rest
    dropV _ = Nothing

-- | Every way a request fails, but for exceptions of the caller's own.
-- A pull or build that fails while streaming answers 200: see
-- 'Docker.Engine.Stream.progressError'.
data DockerError
  = -- | The daemon answered with this status and message.
    DockerError
      { dockerErrorStatus  :: Int
      , dockerErrorMessage :: Text
      }
  | -- | The answer did not decode as the type the spec gives it.
    DockerDecodeError
      { dockerDecodeTarget :: String
      , dockerDecodeReason :: String
      }
  | -- | The daemon could not be reached, or the connection broke.
    DockerConnectionError HttpException
  | -- | The client could not be set up as asked, as from the environment.
    DockerConfigError String
  deriving (Show)

instance Exception DockerError
