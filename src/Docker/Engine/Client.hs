{-# LANGUAGE OverloadedStrings #-}

-- | A connection to a Docker daemon, and the requests
-- "Docker.Engine.Operations" makes over it.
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
    clientFromEnv,
    clientWithManager,
    defaultSocket,
    defaultApiVersion,

    -- * Errors
    DockerError (..),

    -- * Requests
    Req (..),
    QueryValue (..),
    queryParam,
    headerParam,
    jsonBody,
    rawBody,
    requestJson,
    requestMaybeJson,
    requestUnit,
    requestText,
    requestStream,
    withRequest,
  )
where

import           Control.Exception            (Exception, throwIO)
import           Control.Monad                (unless)
import qualified Data.Aeson                   as JSON
import qualified Data.Aeson.KeyMap            as KM
import           Data.ByteString              (ByteString)
import qualified Data.ByteString              as B
import qualified Data.ByteString.Builder      as BB
import qualified Data.ByteString.Char8        as BC
import qualified Data.ByteString.Lazy         as BL
import qualified Data.CaseInsensitive         as CI
import           Data.Int                     (Int64)
import           Data.List                    (isPrefixOf)
import           Data.Map.Strict              (Map)
import           Data.Text                    (Text)
import qualified Data.Text                    as T
import qualified Data.Text.Encoding           as TE
import qualified Data.Text.Encoding.Error     as TE
import           Network.HTTP.Client          (BodyReader, Manager,
                                               RequestBody (..), Response,
                                               brConsume, brRead,
                                               defaultManagerSettings,
                                               managerRawConnection, method,
                                               newManager, parseRequest, path,
                                               queryString, requestBody,
                                               requestHeaders, responseBody,
                                               responseStatus, responseTimeout,
                                               responseTimeoutNone,
                                               withResponse)
import           Network.HTTP.Client.Internal (makeConnection)
import           Network.HTTP.Types           (Header, HeaderName, Method,
                                               QueryItem, encodePathSegments,
                                               renderQuery, statusCode)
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
    connect = do
      s <- S.socket S.AF_UNIX S.Stream S.defaultProtocol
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

-- | The client @DOCKER_HOST@ names: a @unix://@ socket or a @tcp://@
-- address (without TLS), else 'defaultSocket'.
clientFromEnv :: IO Client
clientFromEnv = do
  host <- lookupEnv "DOCKER_HOST"
  case host of
    Nothing -> unixClient defaultSocket
    Just h
      | "unix://" `isPrefixOf` h -> unixClient (drop 7 h)
      | "tcp://" `isPrefixOf` h -> httpClient ("http://" <> drop 6 h)
      | otherwise -> throwIO (DockerUnsupportedHost h)

-- | A request that did not get the answer it expected.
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
  | -- | @DOCKER_HOST@ names a scheme 'clientFromEnv' cannot connect with.
    DockerUnsupportedHost String
  deriving (Eq, Show)

instance Exception DockerError

-- | A request, as the generated operations build it: the path after the
-- API version, as segments to escape.
data Req = Req
  { reqMethod  :: Method
    -- | The segments after the API version, unescaped.
  , reqPath    :: [Text]
  , reqQuery   :: [QueryItem]
    -- | Headers; one named Content-Type replaces the body's own.
  , reqHeaders :: [Header]
    -- | The body and its content type.
  , reqBody    :: Maybe (ByteString, RequestBody)
  }

-- | How a query parameter's value is written.
class QueryValue a where
  queryValues :: a -> [ByteString]

instance QueryValue Text where
  queryValues t = [TE.encodeUtf8 t]

instance QueryValue Bool where
  queryValues b = [if b then "true" else "false"]

instance QueryValue Int where
  queryValues = pure . BC.pack . show

instance QueryValue Int64 where
  queryValues = pure . BC.pack . show

-- | A list repeats the parameter, as @names=a&names=b@.
instance QueryValue a => QueryValue [a] where
  queryValues = concatMap queryValues

-- | Filters are a JSON object of lists, as @{"label":["a=b"]}@.
instance QueryValue (Map Text [Text]) where
  queryValues m = [BL.toStrict (JSON.encode m)]

-- | A query parameter, as the generated operations add one.
queryParam :: QueryValue a => ByteString -> a -> [QueryItem]
queryParam k v = [(k, Just x) | x <- queryValues v]

-- | A header parameter, as @X-Registry-Auth@.
headerParam :: HeaderName -> Text -> [Header]
headerParam k v = [(k, TE.encodeUtf8 v)]

-- | A body of JSON.
jsonBody :: JSON.ToJSON a => a -> (ByteString, RequestBody)
jsonBody a = ("application/json", RequestBodyLBS (JSON.encode a))

-- | A body of bytes, such as the tar archive of a build context.
rawBody :: RequestBody -> (ByteString, RequestBody)
rawBody b = ("application/x-tar", b)

-- | Send a request and give the answer to the action, or throw a
-- 'DockerError' if its status is not 2xx or 304 (not modified, as of
-- starting a running container).
withRequest :: Client -> Req -> (Response BodyReader -> IO a) -> IO a
withRequest client r k = do
  req0 <- parseRequest (clientBaseUrl client)
  let contentType = [("Content-Type", ct) | Just (ct, _) <- [reqBody r], not (any ((== "content-type") . CI.foldedCase . fst) (reqHeaders r))]
      req =
        req0
          { method = reqMethod r
          , path = BL.toStrict (BB.toLazyByteString (encodePathSegments (clientApiVersion client : reqPath r)))
          , queryString = renderQuery True (reqQuery r)
          , requestHeaders = contentType <> reqHeaders r
          , requestBody = maybe mempty snd (reqBody r)
          , responseTimeout = responseTimeoutNone
          }
  withResponse req (clientManager client) $ \resp -> do
    let code = statusCode (responseStatus resp)
    unless ((code >= 200 && code < 300) || code == 304) $ do
      body <- B.concat <$> brConsume (responseBody resp)
      throwIO (DockerError code (errorMessage body))
    k resp
  where
    -- The daemon answers an error as {"message": ...}.
    errorMessage body = case JSON.decodeStrict body of
      Just (JSON.Object o) | Just (JSON.String m) <- KM.lookup "message" o -> m
      _ -> TE.decodeUtf8With TE.lenientDecode body

readBody :: Response BodyReader -> IO ByteString
readBody resp = B.concat <$> brConsume (responseBody resp)

-- | Send a request and decode its JSON answer, or throw a
-- 'DockerDecodeError'.
requestJson :: JSON.FromJSON a => Client -> Req -> IO a
requestJson client r = withRequest client r $ \resp -> do
  body <- readBody resp
  either (throwIO . DockerDecodeError (target r)) pure (JSON.eitherDecodeStrict body)

-- | A JSON answer, or Nothing for an empty one.
requestMaybeJson :: JSON.FromJSON a => Client -> Req -> IO (Maybe a)
requestMaybeJson client r = withRequest client r $ \resp -> do
  body <- readBody resp
  if BC.all (`elem` (" \r\n\t" :: String)) body
    then pure Nothing
    else either (throwIO . DockerDecodeError (target r)) (pure . Just) (JSON.eitherDecodeStrict body)

-- | Send a request and read its answer to the end, ignoring it.
requestUnit :: Client -> Req -> IO ()
requestUnit client r = withRequest client r drain
  where
    drain resp = do
      chunk <- brRead (responseBody resp)
      unless (B.null chunk) (drain resp)

-- | Send a request and read its answer as text.
requestText :: Client -> Req -> IO Text
requestText client r = withRequest client r (fmap (TE.decodeUtf8With TE.lenientDecode) . readBody)

-- | Send a request and give its answer, unread, to the action. The
-- connection closes when the action returns.
requestStream :: Client -> Req -> (Response BodyReader -> IO a) -> IO a
requestStream = withRequest

target :: Req -> String
target r = BC.unpack (reqMethod r) <> " /" <> T.unpack (T.intercalate "/" (reqPath r))
