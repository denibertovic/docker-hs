{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Generates "Docker.Engine.Types" and "Docker.Engine.Operations" from the
-- Docker Engine API's Swagger 2.0 definition.
--
-- > docker-engine-codegen spec/v1.44.yaml src/Docker/Engine
module Main (main) where

import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Yaml as Y
import Operations
import Schema
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath ((</>))

main :: IO ()
main =
  getArgs >>= \case
    [specPath, outDir] -> do
      spec <- either (die . Y.prettyPrintParseException) pure =<< Y.decodeFileEither specPath
      let version = "v" <> fromMaybe "" (field "info" spec >>= text "version")
          source = T.pack specPath
          decls = typeDecls spec
          ops = operations spec decls
      checkNames decls (concatMap operationNames ops)
      TIO.writeFile (outDir </> "Types.hs") (renderTypesModule version source decls)
      TIO.writeFile (outDir </> "Operations.hs") (renderOperationsModule version source ops)
      putStrLn (outDir <> ": " <> show (Map.size decls) <> " types, " <> show (length ops) <> " operations")
    _ -> die "usage: docker-engine-codegen SPEC OUT-DIR"
