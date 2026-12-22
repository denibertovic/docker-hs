{-# LANGUAGE OverloadedStrings #-}

-- | Integration tests of "Docker.Engine" against a running daemon: the
-- generated operations reach their endpoints, and what the daemon answers
-- decodes as the generated types.
module Engine (engineTests) where

import           Control.Exception     (bracket, throwIO, try)
import qualified Data.Aeson            as JSON
import qualified Data.ByteString.Char8 as BC
import qualified Data.Map.Strict       as Map
import           Data.Maybe            (mapMaybe)
import qualified Data.Text             as T
import           Test.Tasty
import           Test.Tasty.HUnit

import qualified Codec.Archive.Tar      as Tar
import qualified Codec.Archive.Tar.Entry as Tar
import           Network.HTTP.Client   (HttpException (..))

import           Docker.Engine

engineTests :: IO Client -> TestTree
engineTests getClient =
  testGroup
    "Docker.Engine against the daemon"
    [ testCase "ping" $ do
        c <- getClient
        (body, headers) <- systemPing c
        body @?= "OK"
        assertBool ("an Api-Version header in " ++ show headers) (lookup "Api-Version" headers /= Nothing)
    , testCase "version and info" $ do
        c <- getClient
        v <- systemVersion c
        assertBool "an API version" (systemVersionApiVersion v /= Nothing)
        _ <- systemInfo c
        pure ()
    , testCase "list and inspect" $ do
        c <- getClient
        _ <- containerList c mkContainerListParams {containerListParamsAll = Just True}
        images <- imageList c mkImageListParams
        assertBool "the test image is listed" (any (elem "docker-hs/test:latest" . imageSummaryRepoTags) images)
        -- An image name with a slash is one path segment, escaped.
        image <- imageInspect c "docker-hs/test:latest"
        assertBool "its tag" (maybe False (elem "docker-hs/test:latest") (imageInspectRepoTags image))
        _ <- imageHistory c "docker-hs/test:latest"
        _ <- networkList c mkNetworkListParams
        bridge <- networkInspect c "bridge" mkNetworkInspectParams
        networkName bridge @?= Just "bridge"
        _ <- volumeList c mkVolumeListParams
        _ <- systemDataUsage c mkSystemDataUsageParams
        pure ()
    , testCase "an unknown container is a 404" $ do
        c <- getClient
        r <- try (containerInspect c "docker-engine-no-such-container" mkContainerInspectParams)
        case r of
          Left (DockerStatusError _ code _) -> code @?= 404
          Left e -> assertFailure ("another error: " ++ show e)
          Right _ -> assertFailure "inspected a container that does not exist"
    , testCase "run a container and read its output" $ do
        c <- getClient
        withContainer c $ \cid -> do
          containerStart c cid mkContainerStartParams
          status <- containerWait c cid mkContainerWaitParams
          containerWaitResponseStatusCode status @?= 0
          -- Stopping a stopped container is a 304, which is no error.
          containerStop c cid mkContainerStopParams
          out <- containerLogs c cid mkContainerLogsParams {containerLogsParamsStdout = Just True, containerLogsParamsStderr = Just True}
            (readFrames . streamRead)
          out @?= [(Stdout, "123\n")]
          info <- containerInspect c cid mkContainerInspectParams
          let config = containerInspectResponseConfig info
          (config >>= containerConfigLabels >>= Map.lookup "test") @?= Just "docker-engine"
    , testCase "the callback's own exception passes through" $ do
        c <- getClient
        withContainer c $ \cid -> do
          containerStart c cid mkContainerStartParams
          _ <- containerWait c cid mkContainerWaitParams
          r <- try $ containerLogs c cid mkContainerLogsParams {containerLogsParamsStdout = Just True}
            (\_ -> throwIO (InvalidUrlException "mine" "thrown by the callback"))
          case r of
            Left (InvalidUrlException "mine" _) -> pure ()
            Left e -> assertFailure ("changed into " ++ show e)
            Right () -> assertFailure "the exception was lost"
    , testCase "a running container without changes has an empty list of them" $ do
        c <- getClient
        withContainerRunning c ["sleep", "30"] $ \cid -> do
          -- The daemon answers null, not [].
          containerChanges c cid >>= (@?= [])
    , testCase "the stat of a path in a container is in a header" $ do
        c <- getClient
        withContainer c $ \cid -> do
          headers <- containerArchiveInfo c cid (mkContainerArchiveInfoParams "/etc/hostname")
          assertBool ("a path stat in " ++ show headers) (lookup "X-Docker-Container-Path-Stat" headers /= Nothing)
    , testCase "filter containers by label" $ do
        c <- getClient
        withContainer c $ \cid -> do
          found <- containerList c mkContainerListParams
            { containerListParamsAll = Just True
            , containerListParamsFilters = Just (Map.fromList [("label", ["test=docker-engine"])])
            }
          map containerSummaryId found @?= [Just cid]
    , testCase "create and remove a network" $ do
        c <- getClient
        created <- networkCreate c (mkNetworkCreateRequest "docker-engine-test")
          { networkCreateRequestLabels = Just (Map.fromList [("test", "docker-engine")]) }
        nid <- maybe (assertFailure "no network id") pure (networkCreateResponseId created)
        network <- networkInspect c nid mkNetworkInspectParams
        networkLabels network @?= Just (Map.fromList [("test", "docker-engine")])
        networkDelete c nid
    , testCase "pull an image, reading its progress" $ do
        c <- getClient
        messages <- imageCreate c Nothing mkImageCreateParams
          { imageCreateParamsFromImage = Just "hello-world"
          , imageCreateParamsTag = Just "latest"
          }
          (readJsonLines . streamRead)
        assertBool "some progress" (not (null messages))
        mapMaybe progressError (messages :: [JSON.Value]) @?= []
    , testCase "build an image with build args and labels" $ do
        c <- getClient
        let dockerfile = "FROM docker-hs/test:latest\nARG GREETING\nLABEL greeting=$GREETING\n"
            tag = "docker-engine-test/build:latest"
        context <- either (assertFailure . show) pure (Tar.toTarPath False "Dockerfile")
        let archive = Tar.write [Tar.fileEntry context dockerfile]
        messages <- imageBuild c (Just (bodyBytes archive)) mkImageBuildParams
          { imageBuildParamsT = Just tag
          , imageBuildParamsBuildargs = Just (Map.fromList [("GREETING", "hello")])
          , imageBuildParamsLabels = Just (Map.fromList [("test", "docker-engine")])
          , imageBuildParamsRm = Just True
          }
          (readJsonLines . streamRead)
        mapMaybe progressError (messages :: [JSON.Value]) @?= []
        image <- imageInspect c tag
        let labels = imageInspectConfig image >>= imageConfigLabels
        (labels >>= Map.lookup "greeting") @?= Just "hello"
        (labels >>= Map.lookup "test") @?= Just "docker-engine"
        _ <- imageDelete c tag mkImageDeleteParams
        pure ()
    , testCase "a failed pull reports its error in the stream" $ do
        c <- getClient
        r <- try $ imageCreate c Nothing mkImageCreateParams
          { imageCreateParamsFromImage = Just "docker-engine-test/no-such-image"
          , imageCreateParamsTag = Just "latest"
          }
          (readJsonLines . streamRead)
        case r of
          -- The daemon may refuse before streaming, or stream the error.
          Left (DockerStatusError _ _ _) -> pure ()
          Left e -> assertFailure ("another error: " ++ show e)
          Right messages -> assertBool "an error in the stream" (not (null (mapMaybe progressError (messages :: [JSON.Value]))))
    ]

-- | Create a container of the test image, which echoes $TEST, labelled,
-- and remove it afterwards.
withContainer :: Client -> (T.Text -> IO a) -> IO a
withContainer c = withContainerOf c Nothing

-- | Create a container of the test image running a command, start it, and
-- remove it afterwards.
withContainerRunning :: Client -> [T.Text] -> (T.Text -> IO a) -> IO a
withContainerRunning c cmd k = withContainerOf c (Just cmd) $ \cid -> do
  containerStart c cid mkContainerStartParams
  k cid

withContainerOf :: Client -> Maybe [T.Text] -> (T.Text -> IO a) -> IO a
withContainerOf c cmd = bracket create remove
  where
    create = containerCreateResponseId <$> containerCreate c
      mkContainerCreateRequest
        { containerCreateRequestImage = Just "docker-hs/test:latest"
        , containerCreateRequestCmd = cmd
        , containerCreateRequestEnv = Just ["TEST=123"]
        , containerCreateRequestLabels = Just (Map.fromList [("test", "docker-engine")])
        }
      mkContainerCreateParams
    remove cid = containerDelete c cid mkContainerDeleteParams {containerDeleteParamsForce = Just True}
