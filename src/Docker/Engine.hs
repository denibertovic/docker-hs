-- | A client of the Docker Engine API v1.44.
--
-- > import Docker.Engine
-- >
-- > main :: IO ()
-- > main = do
-- >   client <- clientFromEnv
-- >   created <- containerCreate client
-- >     mkContainerCreateRequest
-- >       { containerCreateRequestImage = Just "alpine:3"
-- >       , containerCreateRequestCmd = Just ["echo", "hello"]
-- >       }
-- >     mkContainerCreateParams
-- >   let cid = containerCreateResponseId created
-- >   containerStart client cid mkContainerStartParams
-- >   _ <- containerWait client cid mkContainerWaitParams
-- >   output <- containerLogs client cid mkContainerLogsParams {containerLogsParamsStdout = Just True}
-- >     (readFrames . responseBody)
-- >   print output
-- >   containerDelete client cid mkContainerDeleteParams
--
-- The operations ("Docker.Engine.Operations") and the types
-- ("Docker.Engine.Types") are generated from the API's Swagger definition;
-- "Docker.Engine.Client" connects to the daemon and "Docker.Engine.Stream"
-- reads streamed answers.
module Docker.Engine
  ( module Docker.Engine.Client
  , module Docker.Engine.Operations
  , module Docker.Engine.Stream
  , module Docker.Engine.Types
  , responseBody
  , ResponseHeaders
  ) where

import           Docker.Engine.Client
import           Docker.Engine.Operations
import           Docker.Engine.Stream
import           Docker.Engine.Types
import           Network.HTTP.Client      (responseBody)
import           Network.HTTP.Types       (ResponseHeaders)
