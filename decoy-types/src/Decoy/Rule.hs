{-# LANGUAGE DeriveTraversable #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DerivingStrategies #-}
module Decoy.Rule
  ( -- * Types
    RuleF(..)
  , Rule
  , RuleId(..)
  , RuleWithId
  , RuleSpec
  , Response(..)
  , ResponseBody(..)
  , RequestF(..)
  , Request
  , RequestSpec
  , JsonPathOpts(..)
  , BodyRule(..)
  , CaptureRequest(..)
  , KeyValRule(..)
  , KeyValRules
  , PathPart(..)
  , NoId(..)
  -- * Instantiating rules
  , mkRuleSpec
  , compileRule
  , initRuleId
  , compileRequest
  , mkRequestSpec
  -- * Rule modifiers
  , setUrlPath
  , addQueryRule
  , setQueryRules
  , addHeaderRule
  , setHeaderRules
  , setReqMethod
  , setReqContentType
  , addBodyRule
  , setBodyRules
  , setCaptureRequest
  , setBody
  , setRespContentType
  , setStatusCode
  ) where

import           Data.Aeson
import           Control.Monad (unless)
import           Data.Bifunctor (first)
import           Data.Foldable (for_)
import qualified Data.JSONPath as JP
import qualified Data.Map.Strict as M
import           Data.Maybe
import           Data.Scientific (Scientific)
import qualified Data.Text as T
import qualified Text.Megaparsec as P
import qualified Text.Mustache as Stache
import qualified Text.Regex.TDFA.ReadRegex as Regex

-- | Identifier assigned to a rule by a server instance
--
-- @since 0.1.0.0
newtype RuleId = MkRuleId Int
  deriving (Enum, Eq, Ord)
  deriving newtype (ToJSON, FromJSON, Show)

-- | Rule ID to seed a server with
initRuleId :: RuleId
initRuleId = MkRuleId 1

data NoId = NoId deriving (Show, Eq)

-- | A rule that has had an ID assigned by the server
--
-- @since 0.1.0.0
type RuleWithId = RuleF KeyValRules
                        [PathPart]
                        [JP.JSONPathElement]
                        RuleId
                        Stache.Template

-- | A rule that has been fully instantiated and can be added to a server instance.
--
-- @since 0.1.0.0
type Rule = RuleF KeyValRules
                  [PathPart]
                  [JP.JSONPathElement]
                  NoId
                  Stache.Template

-- | A specification for a rule. Construct this using 'mkRuleSpec' and convert
-- to a 'Rule' using 'compileRule'.
--
-- @since 0.1.0.0
type RuleSpec = RuleF [KeyValRule]
                      T.Text
                      T.Text
                      NoId
                      T.Text

-- | Base type for a rule, which can either be a 'Rule' or 'RuleSpec'.
--
-- @since 0.1.0.0
data RuleF keyValRules urlPath jsonPath ruleId template = MkRule
  { request :: RequestF keyValRules urlPath jsonPath
  , response :: Response template
  , ruleId :: ruleId
  } deriving (Show, Eq, Functor)

-- | Specifies the parameters for matching against a request.
--
-- @since 0.1.0.0
type RequestSpec = RequestF [KeyValRule] T.Text T.Text
type Request = RequestF KeyValRules [PathPart] [JP.JSONPathElement]

-- | Builds a request matcher from a url path
--
-- __Examples:__
-- @
-- mkRequestSpec "users/:userId/delete"
-- @
--
-- @since 0.1.0.0
mkRequestSpec :: T.Text -> RequestSpec
mkRequestSpec urlPath =
  MkRequest
    { reqPath = urlPath
    , reqQueryRules = mempty
    , reqMethod = mempty
    , reqContentType = mempty
    , reqHeaderRules = mempty
    , reqBodyRules = mempty
    , reqCaptureRequest = Nothing
    }

-- | Request portion of a rule.
--
-- @since 0.1.0.0
data RequestF keyValRules urlPath jsonPath = MkRequest
  { reqPath :: urlPath
  , reqQueryRules :: keyValRules
  , reqMethod :: Maybe T.Text
  , reqContentType :: Maybe T.Text
  , reqHeaderRules :: keyValRules
  , reqBodyRules :: [BodyRule jsonPath]
  , reqCaptureRequest :: Maybe (CaptureRequest jsonPath)
    -- ^ If specified, requests matching this rule are retained by the server
    -- so they can be retrieved later. For a modifier's 'ByRequest' matcher,
    -- requests are captured whenever the modifier is applied.
  } deriving (Show, Eq, Functor, Foldable, Traversable)

type KeyValRules = M.Map T.Text (Maybe T.Text) -- TODO ignore vs require no value

-- | Specifies a query param or header that must be present for a rule to match
-- and optionally whether a specific value must be mapped to that param.
--
-- @since 0.1.0.0
data KeyValRule = MkKeyValRule
  { keyName :: T.Text
  , expectedValue :: Maybe T.Text
  } deriving (Show, Eq)

-- | The options used to match against paths in a JSON request body.
--
-- @since 0.1.0.0
data JsonPathOpts jsonPath = MkJsonPathOpts
  { jsonPath :: jsonPath
    -- ^ a JSON path which must match at least one element of the request body.
  , allMatch :: Bool
    -- ^ If True, all elements matched by the given JSON path must satisfy the rule.
    -- If False, at least one element must satisfy the rule.
  } deriving (Show, Eq, Functor, Foldable, Traversable)

-- | Allows a rule to match against the contents of the request body.
--
-- @since 0.1.0.0
data BodyRule jsonPath = MkBodyRule
  { jsonPathOpts :: Maybe (JsonPathOpts jsonPath)
    -- ^ For JSON request bodies, specify a JSON path to where the regex should
    -- be matched
  , regex :: T.Text
    -- ^ A regular expression that must be matched against
  } deriving (Show, Eq, Functor, Foldable, Traversable)

-- | Specifies that requests matching a rule should be retained by the server
-- so that they can be retrieved later, such as for making assertions in tests.
-- See 'Decoy.CapturedRequest.CapturedRequest' for what is retained.
--
-- @since 0.1.0.0
data CaptureRequest jsonPath = MkCaptureRequest
  { endpointIdentifier :: T.Text
    -- ^ Identifier used to retrieve the captured requests.
  , pathToKey :: Maybe jsonPath
    -- ^ An optional JSON path into the JSON representation of the captured
    -- request, e.g. @$.body.userId@ or @$.query.id@. The value(s) at this path
    -- are used as lookup keys for retrieving specific captured requests.
  } deriving (Show, Eq, Functor, Foldable, Traversable)

-- | The response portion of a rule.
--
-- @since 0.1.0.0
data Response template = MkResponse
  { respBody :: ResponseBody template
  , respContentType :: Maybe T.Text
    -- ^ If specified, the request's @Accept@ header must accept this content
    -- type. Requests without an @Accept@ header, or that accept @*/*@ or a
    -- matching @type/*@, also match.
  , respStatusCode :: Maybe Word
    -- ^ Specifies a status code for the response. @200@ is used if @Nothing@.
    -- Must be between 100 and 599.
  , respDelayMillis :: Maybe Scientific
    -- ^ Number of milliseconds to artificially delay the response by. Must
    -- not be negative.
  } deriving (Show, Eq, Functor, Foldable, Traversable)

-- | The response body that will be returned if a rule matches.
--
-- @since 0.1.0.0
data ResponseBody t
  = File FilePath -- ^ A static file
  | Template t -- ^ A mustache template
  | NoBody
  deriving (Show, Eq, Functor, Foldable, Traversable)

data PathPart
  = Static T.Text
  | PathParam T.Text
  deriving (Show, Eq)

pathFromText :: T.Text -> [PathPart]
pathFromText txt = map parsePart . handleEmpty
                 $ T.split (== '/') (dropSlashes txt)
  where
    dropSlashes "//" = "/"
    dropSlashes x =
      let ss = fromMaybe x $ T.stripSuffix "/" x
       in fromMaybe ss $ T.stripPrefix "/" ss
    handleEmpty [""] = []
    handleEmpty x = x
    parsePart p =
      case T.stripPrefix ":" p of
        Nothing -> Static p
        Just r -> PathParam r

-- | A helper for instantiating a 'RuleSpec' given a URL path and a
-- 'ResponseBody'.
--
-- __Examples:__
--
-- @
-- mkRuleSpec "users/:userId/delete" (Template "User {{path.userId}} deleted")
-- mkRuleSpec "items" (File "./items.json")
-- @
--
-- @since 0.1.0.0
mkRuleSpec :: T.Text -> ResponseBody T.Text -> RuleSpec
mkRuleSpec urlPath body =
  MkRule
    { request = mkRequestSpec urlPath
    , response = MkResponse
        { respBody = body
        , respContentType = Nothing
        , respStatusCode = Nothing
        , respDelayMillis = Nothing
        }
    , ruleId = NoId
    }

-- | Set the URL path of a 'RuleSpec'.
--
-- @since 0.1.0.0
setUrlPath :: T.Text -> RuleSpec -> RuleSpec
setUrlPath p r = r { request = (request r) { reqPath = p } }

-- | Add a rule for query string arguments.
--
-- __Examples:__
--
-- @
-- addQueryRule (MkKeyValRule "key" Nothing) $ mkRuleSpec "some/path" (Template "body")
-- @
-- creates a rule that matches a request to @some/path?key@
-- @
-- addQueryRule (MkKeyValRule "key" (Just "val")) $ mkRuleSpec "some/path" (Template "body")
-- @
-- creates a rule that matches a request to @some/path?key=val@
--
-- @since 0.1.0.0
addQueryRule
  :: KeyValRule
  -> RuleSpec
  -> RuleSpec
addQueryRule q r = r { request = (request r) { reqQueryRules = q : reqQueryRules (request r) } }

-- | Replace all query rules within a rule.
--
-- @since 0.1.0.0
setQueryRules :: [KeyValRule] -> RuleSpec -> RuleSpec
setQueryRules q r = r { request = (request r) { reqQueryRules = q } }

-- | Add a request header rule.
--
-- __Examples:__
--
-- @
-- addHeaderRule (MkKeyValRule "key" Nothing) $ mkRuleSpec "some/path" (Template "body")
-- @
-- creates a rule that matches if the request has a header called @key@ and any value
-- @
-- addHeaderRule (MkKeyValRule "key" (Just "val")) $ mkRuleSpec "some/path" (Template "body")
-- @
-- creates a rule that matches if the request has a header called @key@ which must have
-- the value @val@.
--
-- @since 0.1.0.0
addHeaderRule
  :: KeyValRule
  -> RuleSpec
  -> RuleSpec
addHeaderRule h r = r { request = (request r) { reqHeaderRules = h : reqHeaderRules (request r) } }

-- | Replace all header rules within a rule.
--
-- @since 0.1.0.0
setHeaderRules :: [KeyValRule] -> RuleSpec -> RuleSpec
setHeaderRules h r = r { request = (request r) { reqHeaderRules = h } }

-- | Specifies the request method that must be used for a rule to match.
--
-- __Example:__
--
-- @
-- setReqMethod "POST" $ mkRuleSpec "some/path" (Template "body")
-- @
--
-- @since 0.1.0.0
setReqMethod :: T.Text -> RuleF a b c d e -> RuleF a b c d e
setReqMethod m r = r { request = (request r) { reqMethod = Just m } }

-- | Set a content type that must be contained in the @Content-Type@ header
-- of a request for the rule to match.
--
-- __Example:__
--
-- @
-- setReqContentType "json" $ mkRuleSpec "some/path" (Template "body")
-- @
--
-- @since 0.1.0.0
setReqContentType :: T.Text -> RuleF a b c d e -> RuleF a b c d e
setReqContentType c r = r { request = (request r) { reqContentType = Just c } }

-- | Add a body rule which must match against the request body for the endpoint
-- rule to match.
--
-- __Examples:__
--
-- @
-- addBodyRule 'MkBodyRule' { jsonPathOpts = Nothing, regex = "^a regex.*" } someRule
-- @
--
-- @
-- addBodyRule 'MkBodyRule'
--   { jsonPathOpts = MkJsonPathOpts
--     { jsonPath = "$.path.to.field"
--     , allMatch = True
--     }
--   , regex = "^a regex.*"
--   } someRule
-- @
--
-- @since 0.1.0.0
addBodyRule :: BodyRule T.Text -> RuleSpec -> RuleSpec
addBodyRule b r = r { request = (request r) { reqBodyRules = b : reqBodyRules (request r) } }

-- | Replace all request body rules in an endpoint rule.
--
-- @since 0.1.0.0
setBodyRules :: [BodyRule T.Text] -> RuleSpec -> RuleSpec
setBodyRules b r = r { request = (request r) { reqBodyRules = b } }

-- | Retain requests that match a rule so that they can be retrieved later.
--
-- __Example:__
--
-- @
-- setCaptureRequest (MkCaptureRequest "createUser" (Just "$.body.userId")) someRule
-- @
--
-- @since 0.1.0.0
setCaptureRequest :: CaptureRequest T.Text -> RuleSpec -> RuleSpec
setCaptureRequest c r = r { request = (request r) { reqCaptureRequest = Just c } }

-- | Replace the response body of a rule.
--
-- @since 0.1.0.0
setBody :: ResponseBody T.Text -> RuleSpec -> RuleSpec
setBody b r = r { response = (response r) { respBody = b } }

-- | Set the content type of the response. The request's @Accept@ header must
-- accept this content type for the rule to match.
--
-- __Example:__
--
-- @
-- setRespContentType "text/plain" $ mkRuleSpec "some/path" (Template "body")
-- @
--
-- @since 0.1.0.0
setRespContentType :: T.Text -> RuleF a b c d e -> RuleF a b c d e
setRespContentType c r = r { response = (response r) { respContentType = Just c } }

-- | Set the status code of the response returned if the given rule matches.
--
-- __Example:__
--
-- @
-- setStatusCode 500 $ mkRuleSpec "some/path" (Template "body")
-- @
--
-- @since 0.1.0.0
setStatusCode :: Word -> RuleF a b c d e -> RuleF a b c d e
setStatusCode c r = r { response = (response r) { respStatusCode = Just c } }

-- | Attempts to convert a 'RuleSpec' to a 'Rule'. It will return a @Left@ if
-- the rule is invalid in some way.
--
-- @since 0.1.0.0
compileRule :: RuleSpec -> Either String Rule
compileRule rs = do
  body <- traverse (first show . Stache.compileTemplate "") $ response rs
  req <- compileRequest $ request rs

  for_ (respStatusCode body) $ \sc ->
    unless (sc >= 100 && sc <= 599) . Left $
      "Invalid status code: " <> show sc <> ". Must be between 100 and 599."
  for_ (respDelayMillis body) $ \d ->
    unless (d >= 0 && d <= maxDelayMillis) . Left $
      "Invalid delayMillis: " <> show d <> ". Must be between 0 and "
        <> show maxDelayMillis <> "."

  Right MkRule
    { response = body
    , request = req
    , ruleId = NoId
    }

-- | Maximum response delay. Keeps the delay in microseconds within the
-- bounds of 'Int'.
maxDelayMillis :: Scientific
maxDelayMillis = fromIntegral (maxBound :: Int) / 1000

-- | Validates and converts a 'RequestSpec' to a 'Request'.
compileRequest :: RequestSpec -> Either String Request
compileRequest rs = do
  for_ (reqBodyRules rs) $ \br ->
    first (\e -> "Invalid regex " <> show (regex br) <> ": " <> show e)
      . Regex.parseRegex $ T.unpack (regex br)
  req <- traverse (first P.errorBundlePretty . P.runParser (JP.jsonPath P.eof) "") rs
  pure req { reqPath = pathFromText $ reqPath req
           , reqQueryRules =
               M.fromList $ (\q -> (keyName q, expectedValue q))
                        <$> reqQueryRules req
           , reqHeaderRules =
               M.fromList $ (\q -> (keyName q, expectedValue q))
                        <$> reqHeaderRules req
           }

instance FromJSON RuleSpec where
  parseJSON = withObject "rule" $ \o ->
    MkRule
    <$> o .: "request"
    <*> o .: "response"
    <*> pure NoId

instance FromJSON (Response T.Text) where
  parseJSON = withObject "response" $ \o -> do
    ty <- o .: "type"
    val <- o .:? "body"
    MkResponse
      <$> ( case ty :: String of
              "file" -> maybe (fail "no body") (pure . File) val
              "template" -> maybe (fail "no body") (pure . Template . T.pack) val
              "no_body" -> pure NoBody
              _ -> fail $ "invalid response body type: " <> ty
          )
      <*> o .:? "contentType"
      <*> o .:? "statusCode"
      <*> o .:? "delayMillis"

instance FromJSON RequestSpec where
  parseJSON = withObject "request" $ \o ->
    MkRequest
    <$> o .: "path"
    <*> o .:? "queryRules" .!= []
    <*> o .:? "method"
    <*> o .:? "contentType"
    <*> o .:? "headerRules" .!= []
    <*> o .:? "bodyRules" .!= []
    <*> o .:? "captureRequest"

instance FromJSON (JsonPathOpts T.Text) where
  parseJSON = withObject "JSON path opts" $ \o ->
    MkJsonPathOpts
    <$> o .: "jsonPath"
    <*> o .:? "allMatch" .!= True

instance FromJSON (BodyRule T.Text) where
  parseJSON = withObject "body rule" $ \o ->
    MkBodyRule
    <$> o .:? "jsonPathOpts"
    <*> o .: "regex"

instance FromJSON KeyValRule where
  parseJSON = withObject "query rule" $ \o ->
    MkKeyValRule
    <$> o .: "key"
    <*> o .:? "expectedValue"

instance ToJSON RuleSpec where
  toJSON rs = object
    [ "request" .= request rs
    , "response" .= response rs
    ]

instance ToJSON (Response T.Text) where
  toJSON r = object
    [ "type" .= (case respBody r of
                  Template{} -> ("template" :: T.Text)
                  File{} -> "file"
                  NoBody -> "no_body"
                )
    , "body" .= (case respBody r of
                  Template t -> Just t
                  File f -> Just $ T.pack f
                  NoBody -> Nothing
                )
    , "contentType" .= respContentType r
    , "statusCode" .= respStatusCode r
    , "delayMillis" .= respDelayMillis r
    ]

instance ToJSON RequestSpec where
  toJSON r = object
    [ "path" .= reqPath r
    , "queryRules" .= reqQueryRules r
    , "method" .= reqMethod r
    , "contentType" .= reqContentType r
    , "headerRules".= reqHeaderRules r
    , "bodyRules" .= reqBodyRules r
    , "captureRequest" .= reqCaptureRequest r
    ]

instance ToJSON (BodyRule T.Text) where
  toJSON r = object
    [ "jsonPathOpts" .= jsonPathOpts r
    , "regex" .= regex r
    ]

instance ToJSON KeyValRule where
  toJSON r = object
    [ "key" .= keyName r
    , "expectedValue" .= expectedValue r
    ]

instance ToJSON (JsonPathOpts T.Text) where
  toJSON o = object
    [ "jsonPath" .= jsonPath o
    , "allMatch" .= allMatch o
    ]

instance FromJSON (CaptureRequest T.Text) where
  parseJSON = withObject "capture request" $ \o ->
    MkCaptureRequest
    <$> o .: "endpointIdentifier"
    <*> o .:? "pathToKey"

instance ToJSON (CaptureRequest T.Text) where
  toJSON c = object
    [ "endpointIdentifier" .= endpointIdentifier c
    , "pathToKey" .= pathToKey c
    ]
