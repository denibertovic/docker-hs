{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Integration tests that the generated "Docker.Engine.Types" decode
-- what a running daemon answers, and that a request built from them is
-- one the daemon accepts.
module EngineTypes (engineTypeTests, socketManager) where

import           Control.Exception            (bracket)
import qualified Data.Aeson                   as JSON
import qualified Data.ByteString.Char8        as BC
import qualified Data.ByteString.Lazy         as BL
import qualified Data.Map.Strict              as Map
import           Data.Proxy                   (Proxy (..))
import qualified Data.Text                    as T
import           Data.Typeable                (Typeable, typeRep)
import           Network.HTTP.Client          (Manager, RequestBody (..),
                                               defaultManagerSettings, httpLbs,
                                               managerRawConnection, method,
                                               newManager, parseRequest,
                                               requestBody, requestHeaders,
                                               responseBody, responseStatus)
import           Network.HTTP.Client.Internal (makeConnection)
import           Network.HTTP.Types           (statusCode)
import qualified Network.Socket               as S
import qualified Network.Socket.ByteString    as SBS
import           Test.Tasty
import           Test.Tasty.HUnit

import           Docker.Engine.Types

-- | A manager whose every connection goes to the daemon's socket.
socketManager :: FilePath -> IO Manager
socketManager path =
  newManager
    defaultManagerSettings
      { managerRawConnection = pure $ \_ _ _ -> do
          s <- S.socket S.AF_UNIX S.Stream S.defaultProtocol
          S.connect s (S.SockAddrUnix path)
          makeConnection (SBS.recv s 8096) (SBS.sendAll s) (S.close s)
      }

data Daemon = Daemon Manager

call :: Daemon -> BC.ByteString -> String -> Maybe JSON.Value -> IO (Int, BL.ByteString)
call (Daemon mgr) verb path body = do
  req0 <- parseRequest ("http://docker/v1.44" ++ path)
  let req = req0
        { method = verb
        , requestHeaders = [("Content-Type", "application/json")]
        , requestBody = maybe mempty (RequestBodyLBS . JSON.encode) body
        }
  r <- httpLbs req mgr
  pure (statusCode (responseStatus r), responseBody r)

-- | GET a path and decode the answer as the given type.
decodes :: forall a. (JSON.FromJSON a, Typeable a) => Daemon -> String -> Proxy a -> IO a
decodes d path _ = do
  (code, body) <- call d "GET" path Nothing
  assertEqual ("status of GET " ++ path) 200 code
  case JSON.eitherDecode body of
    Right a -> pure a
    Left e -> assertFailure ("GET " ++ path ++ " as " ++ show (typeRep (Proxy :: Proxy a)) ++ ": " ++ e)

engineTypeTests :: IO Manager -> TestTree
engineTypeTests getManager =
  testGroup
    "Generated types against the daemon"
    [ get "/version" (Proxy :: Proxy SystemVersion)
    , get "/info" (Proxy :: Proxy SystemInfo)
    , get "/containers/json?all=true" (Proxy :: Proxy [ContainerSummary])
    , get "/images/json" (Proxy :: Proxy [ImageSummary])
    , get "/images/docker-hs/test:latest/json" (Proxy :: Proxy ImageInspect)
    , get "/images/docker-hs/test:latest/history" (Proxy :: Proxy [ImageHistoryResponseItem])
    , get "/networks" (Proxy :: Proxy [Network])
    , get "/networks/bridge" (Proxy :: Proxy Network)
    , get "/volumes" (Proxy :: Proxy VolumeListResponse)
    , get "/system/df" (Proxy :: Proxy SystemDataUsageResponse)
    , testCase "create, inspect and remove a container" $ do
        d <- Daemon <$> getManager
        withContainer d $ \cid -> do
          info <- decodes d ("/containers/" ++ T.unpack cid ++ "/json") (Proxy :: Proxy ContainerInspectResponse)
          assertEqual "inspected id" (Just cid) (containerInspectResponseId info)
          let env = containerInspectResponseConfig info >>= containerConfigEnv
          assertBool ("the env it was created with, in " ++ show env) (maybe False ("TEST=123" `elem`) env)
          let labels = containerInspectResponseConfig info >>= containerConfigLabels
          assertEqual "its label" (Just "docker-engine") (labels >>= Map.lookup "test")
    ]
  where
    get path p = testCase ("GET " ++ path) $ do
      d <- Daemon <$> getManager
      _ <- decodes d path p
      pure ()

-- | Create a container from a request the generated types build, and
-- remove it afterwards.
withContainer :: Daemon -> (T.Text -> IO a) -> IO a
withContainer d = bracket create remove
  where
    request =
      mkContainerCreateRequest
        { containerCreateRequestImage = Just "docker-hs/test:latest"
        , containerCreateRequestEnv = Just ["TEST=123"]
        , containerCreateRequestLabels = Just (Map.fromList [("test", "docker-engine")])
        , containerCreateRequestHostConfig = Just mkHostConfig {hostConfigAutoRemove = Just False}
        }
    create = do
      (code, body) <- call d "POST" "/containers/create" (Just (JSON.toJSON request))
      assertEqual ("status of create: " ++ show body) 201 code
      either (assertFailure . ("create response: " ++)) (pure . containerCreateResponseId) (JSON.eitherDecode body)
    remove cid = call d "DELETE" ("/containers/" ++ T.unpack cid ++ "?force=true") Nothing
