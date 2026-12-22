{-# LANGUAGE OverloadedStrings #-}

-- | Tests of "Docker.Engine" that need no daemon: how requests are
-- written, how streams and JSON are read, and the environment.
module Offline (offlineTests) where

import           Control.Exception      (displayException, try)
import qualified Data.Aeson             as JSON
import           Data.ByteString        (ByteString)
import qualified Data.ByteString        as B
import qualified Data.ByteString.Base64.URL as B64URL
import qualified Data.ByteString.Char8  as BC
import           Data.Functor.Identity  (runIdentity)
import           Data.IORef             (atomicModifyIORef', newIORef)
import qualified Data.Map.Strict        as Map
import           Data.Text              (Text)
import qualified Data.List              as L
import           Network.HTTP.Client    (path, queryString, requestHeaders)
import           Test.Tasty
import           Test.Tasty.HUnit

import           Docker.Engine
import           Docker.Engine.Internal

-- | A body that arrives in the given chunks.
chunked :: [ByteString] -> IO (IO ByteString)
chunked chunks = do
  ref <- newIORef chunks
  pure $ atomicModifyIORef' ref $ \xs -> case xs of
    [] -> ([], B.empty)
    (x : rest) -> (rest, x)

-- | Split a body into chunks of n bytes, to cross every boundary.
everyBytes :: Int -> ByteString -> [ByteString]
everyBytes n b
  | B.null b = []
  | otherwise = let (x, rest) = B.splitAt n b in x : everyBytes n rest

frame :: Int -> ByteString -> ByteString
frame stream payload =
  B.pack [fromIntegral stream, 0, 0, 0, byte 24, byte 16, byte 8, byte 0] <> payload
  where
    size = B.length payload
    byte s = fromIntegral (size `div` (2 ^ (s :: Int)) `mod` 256)

failsToDecode :: IO a -> Assertion
failsToDecode act = do
  r <- try act
  case r of
    Left (DockerDecodeError _ _) -> pure ()
    Left e -> assertFailure ("another error: " ++ show e)
    Right _ -> assertFailure "it decoded"

offlineTests :: TestTree
offlineTests =
  testGroup
    "Docker.Engine without a daemon"
    [ testGroup
        "frames"
        [ testCase "split across every byte" $ do
            let body = frame 1 "hello\n" <> frame 2 "oops" <> frame 1 (B.replicate 70000 120)
            r <- chunked (everyBytes 1 body) >>= readFrames
            map fst r @?= [Stdout, Stderr, Stdout]
            map (B.length . snd) r @?= [6, 4, 70000]
        , testCase "the daemon's own errors" $ do
            r <- chunked [frame 3 "exec failed"] >>= readFrames
            r @?= [(Systemerr, "exec failed")]
        , testCase "an empty body has none" $
            (chunked [] >>= readFrames) >>= (@?= [])
        , testCase "a stream that ends inside a header" $
            failsToDecode (chunked [frame 1 "a", B.take 3 (frame 1 "b")] >>= readFrames)
        , testCase "a stream that ends inside a frame" $
            failsToDecode (chunked [B.take 10 (frame 1 "hello")] >>= readFrames)
        , testCase "a TTY's output is not frames" $
            failsToDecode (chunked ["hello world\n"] >>= readFrames)
        ]
    , testGroup
        "JSON lines"
        [ testCase "split, with CRLF, blank lines, and no final newline" $ do
            let body = "{\"a\":1}\r\n\n{\"a\":2}\n  \n{\"a\":3}"
            r <- chunked (everyBytes 3 body) >>= readJsonLines
            r @?= ([JSON.object ["a" JSON..= (n :: Int)] | n <- [1, 2, 3]] :: [JSON.Value])
        , testCase "a line that is not JSON" $
            failsToDecode (chunked ["{\"a\":1}\nnope\n"] >>= (readJsonLines :: IO ByteString -> IO [JSON.Value]))
        , testCase "a progress error" $ do
            let messages = [JSON.object ["status" JSON..= ("Pulling" :: String)], JSON.object ["errorDetail" JSON..= JSON.object [], "error" JSON..= ("not found" :: String)]]
            map progressError messages @?= [Nothing, Just "not found"]
        ]
    , testGroup
        "JSON"
        [ testCase "a list answered as null or nothing is empty" $ do
            decodeList "null" @?= (Right [] :: Either String [Int])
            decodeList " \n" @?= (Right [] :: Either String [Int])
            decodeList "[1,2]" @?= (Right [1, 2] :: Either String [Int])
        , testCase "a required list sent as null is empty" $ do
            let summary = "{\"Id\":\"sha256:1\",\"ParentId\":\"\",\"RepoTags\":null,\"RepoDigests\":null,\"Created\":0,\"Size\":0,\"SharedSize\":-1,\"Labels\":null,\"Containers\":0}"
            case JSON.eitherDecodeStrict summary of
              Left e -> assertFailure e
              Right s -> do
                imageSummaryRepoTags s @?= []
                imageSummaryLabels s @?= Map.empty
        , testCase "an enum value the spec does not list" $ do
            JSON.eitherDecode "\"sometimes\"" @?= Right (RestartPolicyNameOther "sometimes")
            JSON.encode (RestartPolicyNameOther "sometimes") @?= "\"sometimes\""
            JSON.encode RestartPolicyNameUnlessStopped @?= "\"unless-stopped\""
        , testCase "an enum value built as Other equals the listed one" $ do
            RestartPolicyNameOther "always" @?= RestartPolicyNameAlways
            restartPolicyNameFromText "always" @?= RestartPolicyNameAlways
            assertBool "Other keeps what it is not" (RestartPolicyNameOther "sometimes" /= RestartPolicyNameAlways)
            restartPolicyNameToText (RestartPolicyNameOther "x") @?= "x"
            JSON.decode (JSON.encode (RestartPolicyNameOther "always")) @?= Just RestartPolicyNameAlways
        , testCase "an absent optional field is left out" $
            JSON.encode (mkRestartPolicy {restartPolicyMaximumRetryCount = Just 3}) @?= "{\"MaximumRetryCount\":3}"
        ]
    , testGroup
        "requests"
        [ testCase "query values" $ do
            queryParam "all" True @?= [("all", Just "true")]
            queryParam "limit" (3 :: Int) @?= [("limit", Just "3")]
            queryParam "names" ["a", "b c" :: Text] @?= [("names", Just "a"), ("names", Just "b c")]
            jsonQueryParam "filters" (Map.fromList [("label", ["a=b"])] :: Map.Map Text [Text]) @?= [("filters", Just "{\"label\":[\"a=b\"]}")]
            jsonQueryParam "cachefrom" ["a:1", "b:2" :: Text] @?= [("cachefrom", Just "[\"a:1\",\"b:2\"]")]
        , testCase "registry credentials are base64 JSON" $ do
            let auth = mkAuthConfig {authConfigUsername = Just "me", authConfigPassword = Just "s3cr?t>"}
                [(name, value)] = authHeaderParam "X-Registry-Auth" auth
            name @?= "X-Registry-Auth"
            -- URL-safe: no + or /.
            assertBool ("url-safe " ++ show value) (not (BC.any (`elem` ("+/" :: String)) value))
            (B64URL.decode value >>= JSON.eitherDecodeStrict) @?= Right auth
        , testCase "a path segment with a slash is escaped" $ do
            client <- localClient
            let req = buildRequest client (Req "GET" ["images", "docker-hs/test:latest", "json"] [] [] Nothing)
            path req @?= "/v1.44/images/docker-hs%2Ftest:latest/json"
        , testCase "the query is escaped" $ do
            client <- localClient
            let req = buildRequest client (Req "GET" ["images", "json"] (jsonQueryParam "filters" (Map.fromList [("reference", ["a/b c+d"])] :: Map.Map Text [Text])) [] Nothing)
            queryString req @?= "?filters=%7B%22reference%22%3A%5B%22a%2Fb%20c%2Bd%22%5D%7D"
        , testCase "a body's content type, or the one a header gives" $ do
            client <- localClient
            let json = buildRequest client (Req "POST" ["containers", "create"] [] [] (Just (jsonBody mkRestartPolicy)))
            lookup "Content-Type" (requestHeaders json) @?= Just "application/json"
            let tar = buildRequest client (Req "POST" ["build"] [] [("Content-type", "application/tar")] (Just (rawBody (bodyBytes ""))))
            [v | (k, v) <- requestHeaders tar, k == "Content-Type"] @?= ["application/tar"]
        ]
    , testGroup
        "errors"
        [ testCase "a URL that is not one is a config error" $ do
            mapM_
              ( \u -> do
                  r <- try (httpClient u)
                  case r of
                    Left (DockerConfigError _) -> pure ()
                    Left e -> assertFailure (u <> ": another error: " <> show e)
                    Right c -> assertFailure (u <> ": made " <> show c)
              )
              ["not a url", "http://localhost:2375/v1.44", "http://localhost:2375?x=1"]
        , testCase "a URL with a trailing slash is one" $ do
            c <- httpClient "http://localhost:2375/"
            clientBaseUrl c @?= "http://localhost:2375"
        , testCase "a missing socket is a connection error naming the request" $ do
            c <- unixClient "/nonexistent/docker-engine.sock"
            r <- try (systemPing c)
            case r of
              Left e@(DockerConnectionError name _) -> do
                name @?= "GET /v1.44/_ping"
                assertBool (displayException e) ("GET /v1.44/_ping: " `L.isPrefixOf` displayException e)
              Left e -> assertFailure ("another error: " <> show e)
              Right _ -> assertFailure "pinged a socket that does not exist"
        , testCase "the status of an error" $ do
            dockerErrorStatus (DockerStatusError "GET /x" 404 "no") @?= Just 404
            dockerErrorStatus (DockerConfigError "no") @?= Nothing
        , testCase "another API version" $ do
            c <- withApiVersion "v1.45" <$> localClient
            clientApiVersion c @?= "v1.45"
            path (buildRequest c (Req "GET" ["_ping"] [] [] Nothing)) @?= "/v1.45/_ping"
        ]
    , testGroup
        "the environment"
        [ testCase "DOCKER_HOST" $ do
            env [] @?= Right (UnixSocket defaultSocket)
            env [("DOCKER_HOST", "")] @?= Right (UnixSocket defaultSocket)
            env [("DOCKER_HOST", "unix:///run/user/1000/docker.sock")] @?= Right (UnixSocket "/run/user/1000/docker.sock")
            env [("DOCKER_HOST", "tcp://10.0.0.1:2375")] @?= Right (Http "http://10.0.0.1:2375")
            assertBool "ssh is refused" (isLeft (env [("DOCKER_HOST", "ssh://me@host")]))
        , testCase "TLS is refused, not ignored" $ do
            assertBool "DOCKER_TLS_VERIFY" (isLeft (env [("DOCKER_HOST", "tcp://h:2376"), ("DOCKER_TLS_VERIFY", "1")]))
            assertBool "DOCKER_CERT_PATH" (isLeft (env [("DOCKER_CERT_PATH", "/certs")]))
            env [("DOCKER_TLS_VERIFY", "")] @?= Right (UnixSocket defaultSocket)
        ]
    ]
  where
    localClient = httpClient "http://localhost:2375"
    env vars = runIdentity (endpointFromEnv (\k -> pure (lookup k vars)))
    isLeft = either (const True) (const False)
