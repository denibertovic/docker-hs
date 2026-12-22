{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The types "Docker.Engine.Client" exports abstractly, with their
-- constructors, for "Docker.Engine.Internal". Not exposed.
module Docker.Engine.Core
  ( Client (..),
    Body (..),
    Headers,
    StreamResponse (..),
    DockerError (..),
    dockerErrorStatus,
  )
where

import           Control.Exception   (Exception (..), SomeException)
import           Data.ByteString     (ByteString)
import           Data.CaseInsensitive (CI)
import           Data.Text           (Text)
import qualified Data.Text           as T
import           Network.HTTP.Client (Manager, Request, RequestBody)

-- | A daemon to talk to: how to reach it, and the API version to ask for.
-- Build one with 'Docker.Engine.Client.unixClient',
-- 'Docker.Engine.Client.httpClient' or 'Docker.Engine.Client.clientFromEnv'.
data Client = Client
  { coreManager    :: Manager
    -- | The request every one starts from, parsed from the base URL once.
  , coreRequest    :: Request
  , coreBaseUrl    :: String
  , coreApiVersion :: Text
  }

instance Show Client where
  showsPrec d c =
    showParen (d > 10) $
      showString "Client " . showsPrec 11 (coreBaseUrl c) . showString " " . showsPrec 11 (coreApiVersion c)

-- | The body of a request that uploads bytes, as the tar archive of a
-- build context.
newtype Body = Body RequestBody

-- | The headers of an answer, their names case-insensitive.
type Headers = [(CI ByteString, ByteString)]

-- | An answer whose body is read as it comes.
data StreamResponse = StreamResponse
  { -- | Its status, 2xx or 304.
    streamStatus  :: Int
    -- | Its headers.
  , streamHeaders :: Headers
    -- | The next chunk of the body, empty at its end. A connection that
    -- breaks while it reads throws a 'DockerConnectionError'.
  , streamRead    :: IO ByteString
  }

-- | Every way a request fails, but for exceptions of the caller's own.
-- Each names the request, as @GET /v1.44/containers/x/json@. A pull or
-- build that fails while streaming answers 200: see
-- 'Docker.Engine.Stream.progressError'.
data DockerError
  = -- | The daemon answered the request with a status outside 2xx and
    -- 304, and this message.
    DockerStatusError Text Int Text
  | -- | The answer to the request did not decode, for this reason.
    DockerDecodeError Text String
  | -- | The daemon could not be reached, or the connection broke, during
    -- the request. The cause is an @HttpException@ of http-client, or
    -- an @IOException@.
    DockerConnectionError Text SomeException
  | -- | The client could not be set up as asked, as from the environment.
    DockerConfigError String
  deriving (Show)

instance Exception DockerError where
  displayException = \case
    DockerStatusError r code msg -> T.unpack r <> ": the daemon answered " <> show code <> ": " <> T.unpack msg
    DockerDecodeError r why -> T.unpack r <> ": the answer does not decode: " <> why
    DockerConnectionError r e -> T.unpack r <> ": cannot talk to the daemon: " <> displayException e
    DockerConfigError why -> "docker-engine: " <> why

-- | The status the daemon answered with, if it is a 'DockerStatusError'.
dockerErrorStatus :: DockerError -> Maybe Int
dockerErrorStatus (DockerStatusError _ code _) = Just code
dockerErrorStatus _ = Nothing
