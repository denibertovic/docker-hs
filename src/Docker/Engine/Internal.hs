{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | The requests "Docker.Engine.Operations" makes. Not part of the stable
-- API: it changes with the generator, without a major version.
module Docker.Engine.Internal
  ( -- * Requests
    Req (..),
    buildRequest,
    QueryValue (..),
    queryParam,
    jsonQueryParam,
    headerParam,
    authHeaderParam,
    jsonBody,
    rawBody,

    -- * Running them
    withRequest,
    requestJson,
    requestList,
    requestMaybeJson,
    requestUnit,
    requestHeadersOnly,
    requestText,
    requestTextHeaders,
    requestStream,

    -- * Decoding
    decodeJson,
    decodeList,
  )
where

import           Control.Exception        (Handler (..), IOException,
                                           SomeException (..), bracket,
                                           catches, throwIO)
import           Control.Monad            (unless)
import qualified Data.Aeson               as JSON
import qualified Data.Aeson.KeyMap        as KM
import           Data.ByteString          (ByteString)
import qualified Data.ByteString          as B
import qualified Data.ByteString.Base64.URL as B64URL
import qualified Data.ByteString.Builder  as BB
import qualified Data.ByteString.Char8    as BC
import qualified Data.ByteString.Lazy     as BL
import qualified Data.CaseInsensitive     as CI
import           Data.Int                 (Int64)
import           Data.Text                (Text)
import qualified Data.Text                as T
import qualified Data.Text.Encoding       as TE
import qualified Data.Text.Encoding.Error as TE
import           Network.HTTP.Client      (HttpException, Request,
                                           RequestBody (..), brRead, method,
                                           path, queryString, requestBody,
                                           responseBody, responseClose,
                                           responseHeaders, responseOpen,
                                           responseStatus, responseTimeout,
                                           responseTimeoutNone)
import qualified Network.HTTP.Client      as HTTP
import           Network.HTTP.Types       (Header, HeaderName, Method,
                                           QueryItem, encodePathSegments,
                                           renderQuery, statusCode)

import           Docker.Engine.Core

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
  , reqBody    :: Maybe (ByteString, Body)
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

-- | A query parameter, as the generated operations add one.
queryParam :: QueryValue a => ByteString -> a -> [QueryItem]
queryParam k v = [(k, Just x) | x <- queryValues v]

-- | A query parameter whose value is JSON, as the filters
-- @{"label":["a=b"]}@ or a build's @buildargs@.
jsonQueryParam :: JSON.ToJSON a => ByteString -> a -> [QueryItem]
jsonQueryParam k v = [(k, Just (BL.toStrict (JSON.encode v)))]

-- | A header parameter.
headerParam :: HeaderName -> Text -> [Header]
headerParam k v = [(k, TE.encodeUtf8 v)]

-- | A header of registry credentials, as @X-Registry-Auth@: JSON in
-- URL-safe base64.
authHeaderParam :: JSON.ToJSON a => HeaderName -> a -> [Header]
authHeaderParam k v = [(k, B64URL.encode (BL.toStrict (JSON.encode v)))]

-- | A body of JSON.
jsonBody :: JSON.ToJSON a => a -> (ByteString, Body)
jsonBody a = ("application/json", Body (RequestBodyLBS (JSON.encode a)))

-- | A body of bytes, such as the tar archive of a build context.
rawBody :: Body -> (ByteString, Body)
rawBody b = ("application/x-tar", b)

-- | The HTTP request of a 'Req', to the client's daemon.
buildRequest :: Client -> Req -> Request
buildRequest client r =
  (coreRequest client)
    { method = reqMethod r
    , path = BL.toStrict (BB.toLazyByteString (encodePathSegments (coreApiVersion client : reqPath r)))
    , queryString = renderQuery True (reqQuery r)
    , HTTP.requestHeaders = contentType <> reqHeaders r
    , requestBody = maybe mempty (\(_, Body b) -> b) (reqBody r)
    , responseTimeout = responseTimeoutNone
    }
  where
    contentType =
      [ ("Content-Type", ct)
        | Just (ct, _) <- [reqBody r],
          not (any ((== "content-type") . CI.foldedCase . fst) (reqHeaders r))
      ]

-- | Send a request and give the answer to the action, or throw a
-- 'DockerStatusError' if its status is not 2xx or 304 (not modified, as
-- of starting a running container). A failure of the connection, while
-- sending or while reading with 'streamRead', is a
-- 'DockerConnectionError'; an exception the action throws otherwise
-- passes through as it is.
withRequest :: Client -> Req -> (StreamResponse -> IO a) -> IO a
withRequest client r k =
  bracket (connection (target client r) (responseOpen req (coreManager client))) responseClose $ \resp -> do
    let code = statusCode (responseStatus resp)
        stream = StreamResponse code (responseHeaders resp) (connection (target client r) (brRead (responseBody resp)))
    unless ((code >= 200 && code < 300) || code == 304) $ do
      body <- readBody stream
      throwIO (DockerStatusError (target client r) code (errorMessage body))
    k stream
  where
    req = buildRequest client r
    -- The daemon answers an error as {"message": ...}.
    errorMessage body = case JSON.decodeStrict body of
      Just (JSON.Object o) | Just (JSON.String m) <- KM.lookup "message" o -> m
      _ -> TE.decodeUtf8With TE.lenientDecode body

-- | Run an action of the connection, throwing its failures as a
-- 'DockerConnectionError'.
connection :: Text -> IO a -> IO a
connection name act =
  act
    `catches` [ Handler (\(e :: HttpException) -> wrap e),
                Handler (\(e :: IOException) -> wrap e)
              ]
  where
    wrap e = throwIO (DockerConnectionError name (SomeException e))

readBody :: StreamResponse -> IO ByteString
readBody s = go []
  where
    go acc = do
      chunk <- streamRead s
      if B.null chunk then pure (B.concat (reverse acc)) else go (chunk : acc)

-- | A JSON answer.
decodeJson :: JSON.FromJSON a => ByteString -> Either String a
decodeJson = JSON.eitherDecodeStrict

-- | A JSON list, where the daemon's null (Go's nil slice) or an empty body
-- is empty.
decodeList :: JSON.FromJSON a => ByteString -> Either String [a]
decodeList body
  | blank body = Right []
  | otherwise = maybe [] id <$> JSON.eitherDecodeStrict body

blank :: ByteString -> Bool
blank = BC.all (`elem` (" \r\n\t" :: String))

decoded :: Client -> Req -> Either String a -> IO a
decoded client r = either (throwIO . DockerDecodeError (target client r)) pure

-- | Send a request and decode its JSON answer.
requestJson :: JSON.FromJSON a => Client -> Req -> IO a
requestJson client r = withRequest client r $ \resp -> readBody resp >>= decoded client r . decodeJson

-- | Send a request and decode its answer as a JSON list, null as empty.
requestList :: JSON.FromJSON a => Client -> Req -> IO [a]
requestList client r = withRequest client r $ \resp -> readBody resp >>= decoded client r . decodeList

-- | A JSON answer, or Nothing for an empty one.
requestMaybeJson :: JSON.FromJSON a => Client -> Req -> IO (Maybe a)
requestMaybeJson client r = withRequest client r $ \resp -> do
  body <- readBody resp
  if blank body then pure Nothing else Just <$> decoded client r (decodeJson body)

-- | Send a request and read its answer to the end, ignoring it.
requestUnit :: Client -> Req -> IO ()
requestUnit client r = withRequest client r drain

-- | Send a request and give the headers of its answer, which are all it
-- says, as of @HEAD /containers/{id}/archive@.
requestHeadersOnly :: Client -> Req -> IO Headers
requestHeadersOnly client r = withRequest client r $ \resp -> streamHeaders resp <$ drain resp

-- | Send a request and read its answer as text.
requestText :: Client -> Req -> IO Text
requestText client r = withRequest client r (fmap text . readBody)

-- | Send a request and read its answer as text, with its headers, as of
-- @GET /_ping@.
requestTextHeaders :: Client -> Req -> IO (Text, Headers)
requestTextHeaders client r = withRequest client r $ \resp -> do
  body <- readBody resp
  pure (text body, streamHeaders resp)

-- | Send a request and give its answer, unread, to the action. The
-- connection closes when the action returns.
requestStream :: Client -> Req -> (StreamResponse -> IO a) -> IO a
requestStream = withRequest

drain :: StreamResponse -> IO ()
drain s = do
  chunk <- streamRead s
  unless (B.null chunk) (drain s)

text :: ByteString -> Text
text = TE.decodeUtf8With TE.lenientDecode

-- | The request as an error names it, as @GET /v1.44/containers/x/json@.
target :: Client -> Req -> Text
target client r = TE.decodeUtf8With TE.lenientDecode (reqMethod r) <> " /" <> T.intercalate "/" (coreApiVersion client : reqPath r)

