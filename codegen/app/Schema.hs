{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The types of the Docker Engine API's Swagger 2.0 definition, and the
-- module "Docker.Engine.Types" that declares them.
--
-- Every schema under @definitions@ becomes a declaration, and so does
-- every inline object schema of a request body or a response, named by
-- its @title@ or else by its operation. An object becomes a record whose
-- fields are prefixed with the type's name; a field the schema does not
-- require is a 'Maybe', since the daemon leaves out empty values. A string
-- enum becomes a sum type with one more constructor for a value this
-- version of the spec does not list. Nested inline schemas are named by
-- the path that leads to them.
module Schema where

import Control.Monad (forM, forM_, unless)
import Control.Monad.State.Strict (State, execState, gets, modify')
import Data.Aeson (Value (..))
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isAlphaNum, isDigit, isUpper, toLower, toUpper)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import System.Exit (die)

-- Model ----------------------------------------------------------------------

data Ty
  = TText
  | TBool
  | TInt
  | TInt32
  | TInt64
  | TWord8
  | TWord16
  | TWord32
  | TWord64
  | TDouble
  | TValue
  | TRef Text
  | TList Ty
  | TMap Ty
  | TMaybe Ty
  deriving (Eq, Show)

data Field = Field
  { fieldKey :: Text,
    fieldName :: Text,
    fieldTy :: Ty,
    fieldDoc :: Maybe Text
  }

data Decl
  = Record (Maybe Text) [Field]
  | Enum (Maybe Text) [(Text, Text)]
  | Synonym (Maybe Text) Ty

-- | The declarations made so far, by name.
type Gen = State (Map.Map Text Decl)

-- | The spec's @definitions@, to resolve the references of an @allOf@.
type Defs = KM.KeyMap Value

-- Schemas --------------------------------------------------------------------

field :: Text -> Value -> Maybe Value
field k (Object o) = KM.lookup (K.fromText k) o
field _ _ = Nothing

text :: Text -> Value -> Maybe Text
text k v = case field k v of
  Just (String s) -> Just s
  _ -> Nothing

bool :: Text -> Value -> Bool
bool k v = field k v == Just (Bool True)

refName :: Value -> Maybe Text
refName v = T.stripPrefix "#/definitions/" =<< text "$ref" v

properties :: Value -> [(Text, Value)]
properties v = case field "properties" v of
  Just (Object o) -> sortOn fst [(K.toText k, s) | (k, s) <- KM.toList o]
  _ -> []

required :: Value -> Set.Set Text
required v = case field "required" v of
  Just (Array a) -> Set.fromList [s | String s <- V.toList a]
  _ -> Set.empty

allOf :: Value -> Maybe [Value]
allOf v = case field "allOf" v of
  Just (Array a) -> Just (V.toList a)
  _ -> Nothing

description :: Value -> Maybe Text
description v = T.strip <$> text "description" v

-- | Declare a name, or fail if it is taken by a different declaration.
-- An inline schema can take the name of a definition with the same
-- content, as @Mount@'s @Type@ does of @MountType@: the two are one type,
-- and the definition's documentation is kept.
declare :: Text -> Decl -> Gen ()
declare name d =
  gets (Map.lookup name) >>= \case
    Nothing -> modify' (Map.insert name d)
    Just old
      | sameShape old d -> pure ()
      | otherwise -> error ("two different schemas are named " <> T.unpack name)

sameShape :: Decl -> Decl -> Bool
sameShape (Enum _ a) (Enum _ b) = Set.fromList a == Set.fromList b
sameShape (Synonym _ a) (Synonym _ b) = a == b
sameShape (Record _ a) (Record _ b) = map shape a == map shape b
  where
    shape f = (fieldKey f, fieldName f, fieldTy f)
sameShape _ _ = False

-- | The type of a schema, declaring the types it needs under names that
-- start with the hint.
schemaTy :: Defs -> Text -> Value -> Gen Ty
schemaTy defs hint v
  | Just r <- refName v = pure (TRef r)
  | Just parts <- allOf v = case loneRef parts of
      -- Swagger 2.0 cannot put a description beside a $ref, so the spec
      -- wraps the reference in an allOf to document it: it is the
      -- referenced type.
      Just r -> pure (TRef r)
      Nothing -> TRef hint <$ allOfDecl defs hint v parts
  | otherwise = case text "type" v of
      Just "array" -> TList <$> schemaTy defs (hint <> "Item") (fromMaybe (Object mempty) (field "items" v))
      Just "string"
        | Just (Array vs) <- field "enum" v -> do
            declare hint (Enum (description v) (enumConstructors hint [s | String s <- V.toList vs]))
            pure (TRef hint)
        | otherwise -> pure TText
      Just "integer" -> pure $ case text "format" v of
        Just "int32" -> TInt32
        Just "int64" -> TInt64
        Just "uint8" -> TWord8
        Just "uint16" -> TWord16
        Just "uint32" -> TWord32
        Just "uint64" -> TWord64
        _ -> TInt
      Just "number" -> pure TDouble
      Just "boolean" -> pure TBool
      t
        | t `elem` [Just "object", Nothing], not (null (properties v)) -> do
            fields <- recordFields defs hint (properties v) (required v)
            TRef hint <$ declare hint (Record (description v) fields)
        | t `elem` [Just "object", Nothing], Just ap <- field "additionalProperties" v ->
            case ap of
              Bool True -> pure (TMap TValue)
              Object o | KM.null o -> pure (TMap TValue)
              Object _ -> TMap <$> nullable ap <$> schemaTy defs (hint <> "Value") ap
              _ -> pure TValue
        | otherwise -> pure TValue

-- | A type made a 'Maybe' when the schema says it may be null.
nullable :: Value -> Ty -> Ty
nullable v t
  | bool "x-nullable" v = maybeTy t
  | otherwise = t

maybeTy :: Ty -> Ty
maybeTy t@(TMaybe _) = t
maybeTy t = TMaybe t

-- | The one reference of an @allOf@ that adds no properties of its own.
loneRef :: [Value] -> Maybe Text
loneRef parts = case mapMaybe refName parts of
  [r] | all (\p -> refName p == Just r || null (properties p)) parts -> Just r
  _ -> Nothing

-- | An @allOf@: the properties of every part, each part's @required@
-- kept, with a referenced part read from the definitions.
-- A property that comes from a referenced part keeps the types the
-- definition named for it, as @HostConfig@'s @Ulimits@ from @Resources@
-- are @ResourcesUlimitsItem@, so that the two records share them.
allOfDecl :: Defs -> Text -> Value -> [Value] -> Gen ()
allOfDecl defs hint v parts = do
  let flat = concatMap (expand hint) parts
      owned = Map.toList (Map.fromList [(k, (owner, s)) | (owner, p) <- flat, (k, s) <- properties p])
      req = Set.unions (map (required . snd) flat)
  fields <- forM owned $ \(k, (owner, s)) -> recordField defs owner hint req (k, s)
  declare hint (Record (description v) fields)
  where
    resolve p = fromMaybe p (refName p >>= \r -> KM.lookup (K.fromText r) defs)
    -- A part, with the definition it comes from; a referenced allOf is
    -- its own parts.
    expand owner p =
      let owner' = fromMaybe owner (refName p)
          r = resolve p
       in maybe [(owner', r)] (concatMap (expand owner')) (allOf r)

recordFields :: Defs -> Text -> [(Text, Value)] -> Set.Set Text -> Gen [Field]
recordFields defs hint props req = forM props (recordField defs hint hint req)

-- | A field of a record named by the second name, whose nested types are
-- named by the first.
recordField :: Defs -> Text -> Text -> Set.Set Text -> (Text, Value) -> Gen Field
recordField defs owner hint req (k, s) = do
  t <- schemaTy defs (owner <> pascal k) s
  let t'
        | k `Set.member` req = nullable s t
        | otherwise = maybeTy t
  pure (Field k (lowerFirst hint <> pascal k) t' (description s))

enumConstructors :: Text -> [Text] -> [(Text, Text)]
enumConstructors hint vs = [(hint <> conName s, s) | s <- vs]
  where
    conName "" = "Empty"
    conName s = pascal s

-- | Capitalise every run of letters and digits and drop what is between.
pascal :: Text -> Text
pascal = T.concat . map upperFirst . filter (not . T.null) . T.split (not . isAlphaNum)

upperFirst :: Text -> Text
upperFirst t = case T.uncons t of
  Just (c, rest) -> T.cons (toUpper c) rest
  Nothing -> t

-- | Lower the leading capitals of a type name to make a field prefix, but
-- keep the last of a run that starts a word: @IPAM@ gives @ipam@,
-- @IPAMConfig@ gives @ipamConfig@, @TLSInfo@ gives @tlsInfo@.
lowerFirst :: Text -> Text
lowerFirst t =
  let (caps, rest) = T.span isUpper t
   in case (T.length caps, T.uncons rest) of
        (n, Just (c, _)) | n > 1, not (isDigit c) -> T.map toLower (T.init caps) <> T.takeEnd 1 caps <> rest
        _ -> T.map toLower caps <> rest

-- The spec ----------------------------------------------------------------------

-- | Every type declaration of the spec.
typeDecls :: Value -> Map.Map Text Decl
typeDecls spec = flip execState Map.empty $ do
  forM_ (sortOn fst (KM.toList defs)) $ \(k, s) -> topLevel (K.toText k) s
  forM_ operations $ \(opId, op) -> do
    forM_ (bodies op) $ \s -> inline (fromMaybe (opId <> "Request") (text "title" s)) s
    forM_ (responses op) $ \s -> inline (fromMaybe (opId <> "Response") (text "title" s)) s
  -- A definition keeps its own documentation, even where an inline schema
  -- of the same shape was declared under its name first.
  forM_ (KM.toList defs) $ \(k, s) -> modify' (Map.adjust (withDoc (description s)) (K.toText k))
  where
    withDoc doc = \case
      Record _ fs -> Record doc fs
      Enum _ cs -> Enum doc cs
      Synonym _ t -> Synonym doc t
    defs = definitions spec
    operations = specOperations spec
    -- A definition always gets its own name, whatever its schema is.
    topLevel name s = do
      t <- schemaTy defs name s
      unless (t == TRef name) (declare name (Synonym (description s) t))
    -- An inline schema of an operation needs a name only if it declares one.
    inline name s = () <$ schemaTy defs name s
    bodies op =
      [ s
        | Just (Array ps) <- [field "parameters" op],
          p <- V.toList ps,
          text "in" p == Just "body",
          Just s <- [field "schema" p],
          declares s
      ]
    responses op =
      [ s
        | Just (Object rs) <- [field "responses" op],
          (_, r) <- sortOn fst (KM.toList rs),
          Just s <- [field "schema" r],
          declares s
      ]
    -- Whether an inline schema has anything to name: an object, an allOf,
    -- or an array of them.
    declares s
      | Just _ <- refName s = False
      | Just _ <- allOf s = True
      | text "type" s == Just "array" = maybe False declares (field "items" s)
      | otherwise = not (null (properties s)) || (text "type" s == Just "string" && field "enum" s /= Nothing)

definitions :: Value -> Defs
definitions spec = case field "definitions" spec of
  Just (Object o) -> o
  _ -> mempty

-- | Every operation, by its id, with its path and method.
specOperations :: Value -> [(Text, Value)]
specOperations spec =
  sortOn
    fst
    [ (opId, withPath)
      | Just (Object paths) <- [field "paths" spec],
        (path, Object ops) <- KM.toList paths,
        (verb, Object op) <- KM.toList ops,
        Just opId <- [text "operationId" (Object op)],
        let withPath = Object (KM.insert "x-path" (String (K.toText path)) (KM.insert "x-method" (String (T.toUpper (K.toText verb))) op))
    ]

-- Checks ------------------------------------------------------------------------

-- | Fail on two declarations of one value-level name: record fields,
-- constructors and the operations' names share one namespace, that of
-- "Docker.Engine".
checkNames :: Map.Map Text Decl -> [Text] -> IO ()
checkNames decls others = do
  let names =
        others
          <> concat
          [ case d of
              Record _ fs -> n : ("mk" <> n) : map fieldName fs
              Enum _ cs -> (n <> "Other") : enumToText n : enumFromText n : map fst cs
              Synonym _ _ -> []
            | (n, d) <- Map.toList decls
          ]
      dups = Map.keys (Map.filter (> (1 :: Int)) (Map.fromListWith (+) [(x, 1) | x <- names]))
  unless (null dups) (die ("names declared twice: " <> T.unpack (T.intercalate ", " dups)))
  let known = Map.keysSet decls
      refs = Set.fromList (concat [tyRefs d | d <- Map.elems decls])
      missing = Set.toList (refs `Set.difference` known)
  unless (null missing) (die ("references to undeclared types: " <> T.unpack (T.intercalate ", " missing)))
  where
    tyRefs = \case
      Record _ fs -> concatMap (refsOf . fieldTy) fs
      Enum _ _ -> []
      Synonym _ t -> refsOf t
    refsOf = \case
      TRef r -> [r]
      TList t -> refsOf t
      TMap t -> refsOf t
      TMaybe t -> refsOf t
      _ -> []

-- Rendering -----------------------------------------------------------------------

renderTy :: Ty -> Text
renderTy = \case
  TText -> "Text"
  TBool -> "Bool"
  TInt -> "Int"
  TInt32 -> "Int32"
  TInt64 -> "Int64"
  TWord8 -> "Word8"
  TWord16 -> "Word16"
  TWord32 -> "Word32"
  TWord64 -> "Word64"
  TDouble -> "Double"
  TValue -> "Value"
  TRef r -> r
  TList t -> "[" <> renderTy t <> "]"
  TMap t -> "Map Text " <> atom t
  TMaybe t -> "Maybe " <> atom t
  where
    atom t@(TMap _) = "(" <> renderTy t <> ")"
    atom t@(TMaybe _) = "(" <> renderTy t <> ")"
    atom t = renderTy t

-- | A Haddock comment, its markup escaped, at an indentation.
haddock :: Text -> Maybe Text -> [Text]
haddock _ Nothing = []
haddock indent (Just d) = case T.lines (escape d) of
  [] -> []
  (l : ls) -> (indent <> "-- | " <> l) : map (\x -> T.stripEnd (indent <> "-- " <> x)) ls
  where
    escape = T.concatMap (\c -> if c `elem` ("\\/'\"`@<$#" :: String) then T.pack ['\\', c] else T.singleton c)

renderDecl :: Text -> Decl -> [Text]
renderDecl name = \case
  Synonym doc t -> haddock "" doc <> ["type " <> name <> " = " <> renderTy t]
  Enum doc cs ->
    haddock "" doc
      <> ["data " <> name]
      <> zipWith (\i (c, _) -> "  " <> (if i == (0 :: Int) then "= " else "| ") <> c) [0 ..] cs
      <> [ "  | -- | A value this version of the API does not list. Built with",
           "    -- '" <> fromText <> "', it is never one that it does, and '==' compares",
           "    -- the values' text, so that one built directly equals the listed",
           "    -- constructor.",
           "    " <> name <> "Other Text",
           "  deriving (Show, Generic)",
           ""
         ]
      <> ["instance Eq " <> name <> " where", "  a == b = " <> toText <> " a == " <> toText <> " b", ""]
      <> ["-- | The value as the API writes it.", toText <> " :: " <> name <> " -> Text", toText <> " x = case x of"]
      <> ["  " <> c <> " -> " <> quote v | (c, v) <- cs]
      <> ["  " <> name <> "Other other -> other", ""]
      <> ["-- | The value the API writes as the text, '" <> name <> "Other' if it is not listed.", fromText <> " :: Text -> " <> name, fromText <> " t = case t of"]
      <> ["  " <> quote v <> " -> " <> c | (c, v) <- cs]
      <> ["  other -> " <> name <> "Other other", ""]
      <> ["instance FromJSON " <> name <> " where", "  parseJSON = withText " <> quote name <> " (pure . " <> fromText <> ")", ""]
      <> ["instance ToJSON " <> name <> " where", "  toJSON = String . " <> toText]
    where
      toText = enumToText name
      fromText = enumFromText name
  Record doc fs ->
    renderRecord name doc fs
      <> ["instance FromJSON " <> name <> " where", "  parseJSON = withObject " <> quote name <> " $ \\o ->", "    " <> name]
      <> zipWith (\i f -> "      " <> (if i == (0 :: Int) then "<$> " else "<*> ") <> "o " <> getter f) [0 ..] fs
      <> ["", "instance ToJSON " <> name <> " where", "  toJSON x =", "    object $", "      catMaybes"]
      <> zipWith (\i f -> "        " <> (if i == (0 :: Int) then "[ " else ", ") <> setter f) [0 ..] fs
      <> ["        ]"]
  where
    getter f = case fieldTy f of
      TMaybe _ -> ".:? " <> quote (fieldKey f)
      -- The daemon is written in Go, which encodes an empty slice or map
      -- as null even where the spec requires the field: read that as empty.
      TList _ -> ".:? " <> quote (fieldKey f) <> " .!= mempty"
      TMap _ -> ".:? " <> quote (fieldKey f) <> " .!= mempty"
      _ -> ".: " <> quote (fieldKey f)
    setter f = case fieldTy f of
      TMaybe _ -> "(" <> quote (fieldKey f) <> " .=) <$> " <> fieldName f <> " x"
      _ -> "Just (" <> quote (fieldKey f) <> " .= " <> fieldName f <> " x)"

-- | A record's declaration and its @mk@ function, without instances.
renderRecord :: Text -> Maybe Text -> [Field] -> [Text]
renderRecord name doc fs =
  haddock "" doc
    <> ["data " <> name <> " = " <> name]
    <> concat (zipWith renderField [0 ..] fs)
    <> ["  }", "  deriving (Eq, Show, Generic)", ""]
    <> renderMk
  where
    -- A value with the required fields given and every other one Nothing,
    -- to build a request from with record update syntax.
    renderMk =
      let req = [f | f <- fs, not (isMaybe (fieldTy f))]
          args = ["x" <> T.pack (show i) | i <- [1 .. length req]]
          value f = maybe "Nothing" id (lookup (fieldName f) (zip (map fieldName req) args))
       in [ "-- | A '" <> name <> "' with " <> (if null req then "every field 'Nothing'." else "the required fields given and the others 'Nothing'."),
            "mk" <> name <> " :: " <> T.concat [renderTy (fieldTy f) <> " -> " | f <- req] <> name,
            T.unwords (("mk" <> name) : args) <> " ="
          ]
            <> ["  " <> name]
            <> zipWith (\i f -> "    " <> (if i == (0 :: Int) then "{ " else ", ") <> fieldName f <> " = " <> value f) [0 ..] fs
            <> ["    }", ""]
    isMaybe (TMaybe _) = True
    isMaybe _ = False
    renderField :: Int -> Field -> [Text]
    renderField i f =
      let lead = if i == 0 then "  { " else "  , "
          fdoc = haddock "    " (fieldDoc f)
       in case fdoc of
            [] -> [lead <> fieldName f <> " :: " <> renderTy (fieldTy f)]
            (d : ds) -> [lead <> T.stripStart d] <> ds <> ["    " <> fieldName f <> " :: " <> renderTy (fieldTy f)]

-- | The names of an enum's conversions to and from text.
enumToText, enumFromText :: Text -> Text
enumToText n = lowerFirst n <> "ToText"
enumFromText n = lowerFirst n <> "FromText"

quote :: Text -> Text
quote t = "\"" <> T.concatMap (\c -> if c `elem` ("\\\"" :: String) then T.pack ['\\', c] else T.singleton c) t <> "\""

renderTypesModule :: Text -> Text -> Map.Map Text Decl -> Text
renderTypesModule version source decls =
  T.unlines $
    generatedHeader source
      <> [ "{-# LANGUAGE DeriveGeneric #-}",
           "{-# LANGUAGE OverloadedStrings #-}",
           "{-# LANGUAGE StrictData #-}",
           "{-# OPTIONS_GHC -Wno-unused-imports #-}",
           "",
           "-- | The types of the Docker Engine API " <> version <> ", as its Swagger",
           "-- definition gives them. A field the definition does not require is a",
           "-- 'Maybe', and a required list or map that the daemon sends as null is",
           "-- read as empty. A string enum has a constructor for values it does not",
           "-- list, and conversions to and from its text. Fields are strict.",
           "module Docker.Engine.Types where",
           "",
           "import Data.Aeson (FromJSON (..), ToJSON (..), Value (..), object, withObject, withText, (.!=), (.:), (.:?), (.=))",
           "import Data.Int (Int32, Int64)",
           "import Data.Map.Strict (Map)",
           "import Data.Maybe (catMaybes)",
           "import Data.Text (Text)",
           "import Data.Word (Word16, Word32, Word64, Word8)",
           "import GHC.Generics (Generic)",
           ""
         ]
      <> concat [renderDecl n d <> [""] | (n, d) <- Map.toList decls]

generatedHeader :: Text -> [Text]
generatedHeader source =
  [ "-- This module is generated by docker-engine-codegen from " <> source <> ".",
    "-- Do not edit it: change the generator or the spec, then run `make generate`.",
    "--",
    "-- The spec is part of the Moby project, under the Apache License 2.0;",
    "-- see spec/LICENSE.",
    ""
  ]
