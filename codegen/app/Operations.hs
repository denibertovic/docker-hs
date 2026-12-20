{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The operations of the Docker Engine API's Swagger 2.0 definition, and
-- the module "Docker.Engine.Operations" that makes each one a function.
--
-- An operation's path parameters are its first arguments, then its body,
-- then a record of its query and header parameters, if it has any. What
-- it returns follows from its response: the decoded body, '()' for none,
-- the text of a plain-text answer, or, for a stream, the result of a
-- callback given the body to read.
module Operations
  ( Op (..),
    operations,
    renderOperationsModule,
    operationNames,
  )
where

import Control.Monad.State.Strict (evalState)
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Schema

data Op = Op
  { opId :: Text,
    opMethod :: Text,
    opPath :: Text,
    opDoc :: Maybe Text,
    -- | The path, a literal or the index of a path argument per segment.
    opSegments :: [Either Text Int],
    opPathArgs :: [(Text, Maybe Text)],
    opBody :: Maybe Body,
    -- | The query and header parameters.
    opParams :: [Param],
    opResult :: Result
  }

data Location = Query | Header
  deriving (Eq)

-- | A query or header parameter: where it goes, the function of
-- "Docker.Engine.Internal" that writes it, and its field of the
-- operation's parameters record.
data Param = Param
  { paramLocation :: Location,
    paramEncoder :: Text,
    paramField :: Field
  }

-- | Parameters the spec types as strings that hold JSON, or base64 JSON,
-- with the type they hold and how to write it.
encodedParams :: Map.Map Text (Ty, Text)
encodedParams =
  Map.fromList
    [ ("filters", (TMap (TList TText), "jsonQueryParam")),
      ("cachefrom", (TList TText, "jsonQueryParam")),
      ("buildargs", (TMap TText, "jsonQueryParam")),
      ("labels", (TMap TText, "jsonQueryParam")),
      ("outputs", (TList TValue, "jsonQueryParam")),
      ("X-Registry-Auth", (TRef "AuthConfig", "authHeaderParam")),
      ("X-Registry-Config", (TMap (TRef "AuthConfig"), "authHeaderParam"))
    ]

data Body = Body
  { bodyRequired :: Bool,
    bodyDoc :: Maybe Text,
    -- | Nothing for a body of bytes, such as a tar archive.
    bodyTy :: Maybe Ty
  }

data Result
  = -- | A JSON body, decoded.
    RJson Ty
  | -- | A JSON body, or Nothing where the operation can answer with none.
    RMaybeJson Ty
  | -- | No body worth reading.
    RUnit
  | -- | A plain-text body.
    RText
  | -- | No body, but headers that say what the operation answers, as
    -- @X-Docker-Container-Path-Stat@.
    RHeaders
  | -- | A plain-text body and headers that say more, as those of a ping.
    RTextHeaders
  | -- | A body to stream to a callback.
    RStream

-- | Operations that stream a body the spec describes as JSON or as
-- nothing: progress messages, events, stats. The spec cannot say so.
streaming :: Set.Set Text
streaming =
  Set.fromList
    [ "ContainerStats",
      "ImageBuild",
      "ImageCreate",
      "ImageLoad",
      "ImagePush",
      "PluginPull",
      "PluginPush",
      "PluginUpgrade",
      "SystemEvents"
    ]

-- | Operations that are not plain HTTP: a websocket, and the hijacked
-- connection of a build session.
skipped :: Set.Set Text
skipped = Set.fromList ["ContainerAttachWebsocket", "Session"]

-- | Media types of a body that is a stream of bytes.
byteStreams :: [Text]
byteStreams =
  [ "application/vnd.docker.raw-stream",
    "application/vnd.docker.multiplexed-stream",
    "application/octet-stream",
    "application/x-tar"
  ]

-- | Every operation of the spec, given the declarations of its types.
operations :: Value -> Map.Map Text Decl -> [Op]
operations spec decls = mapMaybe op (specOperations spec)
  where
    defs = definitions spec
    -- The type of an inline schema, under the name 'typeDecls' gave it.
    tyOf hint s = evalState (schemaTy defs hint s) decls
    globalProduces = strings "produces" spec
    op (oid, o)
      | oid `Set.member` skipped = Nothing
      | otherwise =
          Just
            Op
              { opId = oid,
                opMethod = fromMaybe "GET" (text "x-method" o),
                opPath = path,
                opDoc = doc,
                opSegments = segments,
                opPathArgs = pathArgs,
                opBody = body,
                opParams = params,
                opResult = result
              }
      where
        path = fromMaybe "" (text "x-path" o)
        ps = case field "parameters" o of
          Just (Array a) -> V.toList a
          _ -> []
        doc = case (text "summary" o, description o) of
          (Just s, Just d) -> Just (s <> "\n\n" <> d)
          (s, d) -> maybe s Just d
        pathParams = [(n, p) | p <- ps, text "in" p == Just "path", Just n <- [text "name" p]]
        templ = filter (not . T.null) (T.splitOn "/" path)
        pathNames = mapMaybe (\seg -> T.stripSuffix "}" =<< T.stripPrefix "{" seg) templ
        segments =
          [ maybe (Left seg) Right (lookup seg [("{" <> n <> "}", i) | (i, n) <- zip [1 ..] pathNames])
            | seg <- templ
          ]
        pathArgs = [(n, lookup n pathParams >>= description) | n <- pathNames]
        body = case [p | p <- ps, text "in" p == Just "body"] of
          (p : _) ->
            let s = fromMaybe (Object mempty) (field "schema" p)
                isBytes = text "type" s == Just "string"
             in Just
                  Body
                    { bodyRequired = bool "required" p,
                      bodyDoc = description p,
                      bodyTy = if isBytes then Nothing else Just (tyOf (fromMaybe (oid <> "Request") (text "title" s)) s)
                    }
          [] -> Nothing
        prefix = lowerFirst (oid <> "Params")
        params =
          [ Param loc enc (Field name (prefix <> pascal name) (if bool "required" p then ty else TMaybe ty) (description p))
            | p <- ps,
              Just loc <- [location p],
              Just name <- [text "name" p],
              let (ty, enc) = paramTy loc name p
          ]
        produces = case strings "produces" o of
          [] -> globalProduces
          xs -> xs
        responses = case field "responses" o of
          Just (Object rs) -> [(K.toText k, r) | (k, r) <- sortOn fst (KM.toList rs), "2" `T.isPrefixOf` K.toText k]
          _ -> []
        schemas = [s | (_, r) <- responses, Just s <- [field "schema" r]]
        withHeaders = any (\(_, r) -> isJust (field "headers" r)) responses
        result = case result0 of
          RUnit | withHeaders -> RHeaders
          RText | withHeaders -> RTextHeaders
          r -> r
        result0
          | oid `Set.member` streaming || any (`elem` byteStreams) produces = RStream
          | otherwise = case schemas of
              [] -> RUnit
              (s : _)
                | text "type" s == Just "string" ->
                    if "application/json" `elem` produces then RJson TText else RText
                | otherwise ->
                    let t = tyOf (fromMaybe (oid <> "Response") (text "title" s)) s
                     in if length schemas < length responses then RMaybeJson t else RJson t
    location p = case text "in" p of
      Just "query" -> Just Query
      Just "header" -> Just Header
      _ -> Nothing
    paramTy loc name p
      | Just e <- Map.lookup name encodedParams = e
      | loc == Header = (TText, "headerParam")
      | otherwise = case text "type" p of
          Just "boolean" -> (TBool, "queryParam")
          Just "integer" -> (if text "format" p == Just "int64" then TInt64 else TInt, "queryParam")
          Just "array" -> (TList TText, "queryParam")
          _ -> (TText, "queryParam")

strings :: Text -> Value -> [Text]
strings k v = case field k v of
  Just (Array a) -> [s | String s <- V.toList a]
  _ -> []

-- | The value-level names an operation declares, to check against those
-- of the types.
operationNames :: Op -> [Text]
operationNames o =
  funName o
    : if null (opParams o)
      then []
      else paramsName o : ("mk" <> paramsName o) : map (fieldName . paramField) (opParams o)

funName :: Op -> Text
funName = lowerFirst . opId

paramsName :: Op -> Text
paramsName o = opId o <> "Params"

-- Rendering --------------------------------------------------------------------

renderOp :: Op -> [Text]
renderOp o =
  paramsDecl
    <> (if isJust (opDoc o) then haddock "" (opDoc o) <> ["--", "-- " <> route] else ["-- | " <> route])
    <> [funName o <> " ::", "  Client ->"]
    <> concat [haddock "  " (Just (n <> ": " <> fromMaybe "" d)) <> ["  Text ->"] | (n, d) <- opPathArgs o]
    <> maybe [] bodyArg (opBody o)
    <> (if hasParams then ["  " <> paramsName o <> " ->"] else [])
    <> resultTy
    <> [T.unwords ([funName o, "client"] <> pathVars <> ["body" | isJust (opBody o)] <> ["params" | hasParams] <> ["k" | streams]) <> " ="]
    <> ["  " <> runner <> " client"]
    <> [ "    Req",
         "      { reqMethod = " <> quote (opMethod o),
         "      , reqPath = [" <> T.intercalate ", " (map segment (opSegments o)) <> "]"
       ]
    <> list "reqQuery" [param (paramEncoder p) (paramField p) | p <- opParams o, paramLocation p == Query]
    <> list "reqHeaders" [param (paramEncoder p) (paramField p) | p <- opParams o, paramLocation p == Header]
    <> [ "      , reqBody = " <> maybe "Nothing" bodyExpr (opBody o),
         "      }"
       ]
    <> ["    k" | streams]
  where
    route = "@" <> opMethod o <> " " <> T.replace "/" "\\/" (opPath o) <> "@"
    hasParams = not (null (opParams o))
    -- A field of the request that concatenates a list, one item a line.
    list name items = case items of
      [] -> ["      , " <> name <> " = []"]
      (i : is) ->
        ["      , " <> name <> " =", "          concat", "            [ " <> i]
          <> map ("            , " <>) is
          <> ["            ]"]
    streams = case opResult o of
      RStream -> True
      _ -> False
    pathVars = ["p" <> T.pack (show i) | i <- [1 .. length (opPathArgs o)]]
    segment = either quote (\i -> "p" <> T.pack (show i))
    paramsDecl
      | hasParams =
          renderRecord
            (paramsName o)
            (Just ("The query and header parameters of '" <> funName o <> "'."))
            (map paramField (opParams o))
      | otherwise = []
    bodyArg b =
      haddock "  " (bodyDoc b)
        <> ["  " <> (if bodyRequired b then id else ("Maybe " <>) . paren) (maybe "RequestBody" renderTy (bodyTy b)) <> " ->"]
    paren t = if " " `T.isInfixOf` t then "(" <> t <> ")" else t
    bodyExpr b =
      let enc = maybe "rawBody" (const "jsonBody") (bodyTy b)
       in if bodyRequired b then "Just (" <> enc <> " body)" else enc <> " <$> body"
    param f fld = case fieldTy fld of
      TMaybe _ -> "maybe [] (" <> f <> " " <> quote (fieldKey fld) <> ") (" <> fieldName fld <> " params)"
      _ -> f <> " " <> quote (fieldKey fld) <> " (" <> fieldName fld <> " params)"
    (runner, resultTy) = case opResult o of
      RJson t@(TList _) -> ("requestList", ["  IO " <> paren (renderTy t)])
      RJson t -> ("requestJson", ["  IO " <> paren (renderTy t)])
      RMaybeJson t -> ("requestMaybeJson", ["  IO (Maybe " <> paren (renderTy t) <> ")"])
      RUnit -> ("requestUnit", ["  IO ()"])
      RText -> ("requestText", ["  IO Text"])
      RHeaders -> ("requestHeadersOnly", ["  -- | The headers of the answer.", "  IO ResponseHeaders"])
      RTextHeaders -> ("requestTextHeaders", ["  -- | The answer, and its headers.", "  IO (Text, ResponseHeaders)"])
      RStream -> ("requestStream", ["  -- | Given the status and headers of the answer, and its body to read.", "  (Response BodyReader -> IO a) ->", "  IO a"])

renderOperationsModule :: Text -> Text -> [Op] -> Text
renderOperationsModule version source ops =
  T.unlines $
    generatedHeader source
      <> [ "{-# LANGUAGE DeriveGeneric #-}",
           "{-# LANGUAGE OverloadedStrings #-}",
           "{-# OPTIONS_GHC -Wno-unused-imports #-}",
           "",
           "-- | Every operation of the Docker Engine API " <> version <> " as a function,",
           "-- named after its operation id. Its path parameters come first, then",
           "-- its body, then a record of its query and header parameters, built from",
           "-- @mk...Params@ with record update syntax. An answer outside 2xx (and",
           "-- 304) is thrown as a 'DockerError'. A list the daemon answers as null",
           "-- is empty. An operation that streams its answer hands it to a",
           "-- callback; \"Docker.Engine.Stream\" reads it. The hijacked operations",
           "-- ('containerAttach', 'execStart') only read: their input cannot be",
           "-- written.",
           "module Docker.Engine.Operations where",
           "",
           "import Data.Aeson (Value)",
           "import Data.Int (Int64)",
           "import Data.Map.Strict (Map)",
           "import Data.Text (Text)",
           "import GHC.Generics (Generic)",
           "import Network.HTTP.Client (BodyReader, RequestBody, Response)",
           "import Network.HTTP.Types (ResponseHeaders)",
           "",
           "import Docker.Engine.Client",
           "import Docker.Engine.Internal",
           "import Docker.Engine.Types",
           ""
         ]
      <> concat [renderOp o <> [""] | o <- ops]
