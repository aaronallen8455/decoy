{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}

module Decoy.Router
  ( Router
  , mkRouter
  , emptyRouter
  , addRouterRules
  , addRouterRule
  , removeRouterRules
  , removeRouterRule
  , matchPath
  , pathParamsFor
  , matchEndpoint
  , matchRequest
  , MatchedEndpoint(..)
  , RequestInfo(..)
  , QueryParams
  , renderTemplate
  ) where

import           Control.Applicative ((<|>), empty)
import           Control.Monad
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import qualified Data.CaseInsensitive as CI
import           Data.Foldable
import qualified Data.JSONPath as JP
import qualified Data.Map.Strict as M
import           Data.Maybe
import           Data.Scientific (Scientific)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import           Data.These (These(..))
import qualified Data.Zip as Zip
import qualified Network.HTTP.Types as Http
import qualified Text.Mustache as Stache
import qualified Text.Regex.TDFA as Regex

import           Decoy.Rule

data Router = RouterNode
  { staticPaths :: M.Map T.Text Router
  , paramPath :: Maybe Router
  , endpoints :: [Endpoint]
  } deriving Show

emptyRouter :: Router
emptyRouter = RouterNode M.empty Nothing []

mkRouter :: [RuleWithId] -> Router
mkRouter rules = addRouterRules rules emptyRouter

data Endpoint = MkEndpoint
  { epPathParamNames :: [T.Text]
  , epRule :: RuleWithId
  } deriving Show

addRouterRules :: [RuleWithId] -> Router -> Router
addRouterRules rules router = foldr addRouterRule router rules

addRouterRule :: RuleWithId -> Router -> Router
addRouterRule rule = go [] (reqPath $ request rule) where
  go pathParams (Static pathPart : rest) router =
    let inner = fromMaybe emptyRouter . M.lookup pathPart $ staticPaths router
        r = go pathParams rest inner
     in router { staticPaths = M.insert pathPart r $ staticPaths router }
  go pathParams (PathParam paramName : rest) router =
    let inner = fromMaybe emptyRouter $ paramPath router
        r = go (paramName : pathParams) rest inner
     in router { paramPath = Just r }
  go pathParams [] router =
    router { endpoints = MkEndpoint
              { epPathParamNames = pathParams
              , epRule = rule
              } : endpoints router
           }

removeRouterRules :: [(RuleId, [PathPart])] -> Router -> Router
removeRouterRules rules router = foldr (uncurry removeRouterRule) router rules

removeRouterRule :: RuleId -> [PathPart] -> Router -> Router
removeRouterRule rId = go where
  go [] router =
    let matches r = ruleId r == rId
     in router { endpoints = filter (not . matches . epRule) $ endpoints router }
  go (Static path : rest) router =
    router { staticPaths = M.alter (fmap $ go rest) path
                         $ staticPaths router
           }
  go (PathParam _ : rest) router =
    router { paramPath = go rest <$> paramPath router }

data MatchedEndpoint = MkMatchedEndpoint
  { responseBody :: ResponseBody T.Text
  , contentType :: Maybe T.Text
  , statusCode :: Maybe Word
  , pathParams :: M.Map T.Text T.Text
  , matchedRuleId :: RuleId
  , delayMillis :: Maybe Scientific
  , recordRequests :: Maybe (RecordRequests [JP.JSONPathElement])
  }

-- | Extract path params from a request path given a path pattern. Assumes
-- that the path has already been matched using 'matchPath'.
pathParamsFor :: [PathPart] -> [T.Text] -> M.Map T.Text T.Text
pathParamsFor rulePath reqPath =
  M.fromList [ (name, part) | (PathParam name, part) <- zip rulePath reqPath ]

matchPath
  :: [PathPart]
  -> [T.Text]
  -> Bool
matchPath rulePath reqPath
  = length rulePath == length reqPath
    && and (zipWith checkPart rulePath reqPath)
  where
    checkPart (Static p) x = p == x
    checkPart (PathParam _) _ = True

-- | The parts of an incoming request that rules are matched against.
data RequestInfo = MkRequestInfo
  { riQuery :: QueryParams
    -- ^ Query params, using the first value of repeated params
  , riQueryAll :: M.Map T.Text [Maybe T.Text]
    -- ^ All values of each query param, in order
  , riRawBody :: LBS.ByteString
  , riJsonBody :: Maybe Aeson.Value
  , riHeaders :: Http.RequestHeaders
  , riMethod :: Http.Method
  }

matchEndpoint
  :: RequestInfo
  -> Router
  -> [T.Text]
  -> Maybe MatchedEndpoint
matchEndpoint reqInfo = go [] where
  go params router (part : rest) = static <|> wildcard where
    static = do
      r <- M.lookup part (staticPaths router)
      go params r rest
    wildcard = do
      r <- paramPath router
      go (part : params) r rest
  go params router [] = asum $ do
    ep <- endpoints router

    guard $ matchRequest reqInfo (request $ epRule ep)
    guard $ matchResponse (riHeaders reqInfo) (response $ epRule ep)

    let pathParams = M.fromList $ zip (epPathParamNames ep) params
        resp = response (epRule ep)
    pure $ Just MkMatchedEndpoint
      { responseBody = renderTemplate pathParams (riQuery reqInfo) (riJsonBody reqInfo)
                   <$> respBody resp
      , contentType = respContentType resp
      , statusCode = respStatusCode resp
      , pathParams
      , matchedRuleId = ruleId $ epRule ep
      , delayMillis = respDelayMillis resp
      , recordRequests = reqRecordRequests . request $ epRule ep
      }

matchRequest :: RequestInfo -> Request -> Bool
matchRequest reqInfo req = isJust $ do
  guard $ matchQuery (reqQueryRules req) (riQueryAll reqInfo)

  guard $ matchHeaders (reqHeaderRules req) (riHeaders reqInfo)

  for_ (reqContentType req) $ \ct ->
    maybe empty (guard . (ct `T.isInfixOf`) . TE.decodeUtf8Lenient)
      $ lookup Http.hContentType (riHeaders reqInfo)

  for_ (reqMethod req) $ \m ->
    guard $ T.toUpper m == T.toUpper (TE.decodeUtf8Lenient $ riMethod reqInfo)

  guard $ matchBody (reqBodyRules req) (riRawBody reqInfo) (riJsonBody reqInfo)

matchResponse
  :: Http.RequestHeaders
  -> Response Stache.Template
  -> Bool
matchResponse reqHeaders resp =
  case (respContentType resp, lookup Http.hAccept reqHeaders) of
    (Just ct, Just accept) -> acceptsContentType ct accept
    _ -> True

-- | Whether an @Accept@ header value accepts the given content type. The
-- content type matches if it is contained in the header (for backwards
-- compatibility) or if the header contains a matching @*/*@ or @type/*@
-- media range.
acceptsContentType :: T.Text -> BS.ByteString -> Bool
acceptsContentType ct acceptBS =
    ct `T.isInfixOf` accept || any rangeMatches mediaRanges
  where
    accept = TE.decodeUtf8Lenient acceptBS
    mediaRanges = T.toLower . T.strip . T.takeWhile (/= ';') <$> T.splitOn "," accept
    ctType = T.toLower . T.strip $ T.takeWhile (/= '/') ct
    rangeMatches range = case T.splitOn "/" range of
      ["*", "*"] -> True
      [ty, "*"] -> ty == ctType
      _ -> False

matchBody :: [BodyRule [JP.JSONPathElement]] -> LBS.ByteString -> Maybe Aeson.Value -> Bool
matchBody bodyRules rawBody mBodyJson = all match bodyRules where
  match rule = case jsonPathOpts rule of
    Nothing -> rawBody Regex.=~ regex rule
    Just opts | Just bodyJson <- mBodyJson
              , let op = if allMatch opts
                            then (\p xs -> all p xs && not (null xs))
                            else any
      -> (`op` JP.executeJSONPath (jsonPath opts) bodyJson) $ \case
          Aeson.String txt -> txt Regex.=~ regex rule
          other -> Aeson.encode other Regex.=~ regex rule
    _ -> False

-- | A query rule matches if any of the values for the param satisfy it.
matchQuery :: KeyValRules -> M.Map T.Text [Maybe T.Text] -> Bool
matchQuery queryRules queryMap = and $ (`map` M.toList queryRules) $
  \(name, mVal) ->
    case M.lookup name queryMap of
      Nothing -> False
      Just qvs -> case mVal of
        Nothing -> True
        Just expected -> Just expected `elem` qvs

matchHeaders :: KeyValRules -> Http.RequestHeaders -> Bool
matchHeaders headerRules reqHeaders
    = and
    $ Zip.alignWith checkRule
        (fmap TE.encodeUtf8 <$> M.mapKeys (CI.mk . TE.encodeUtf8) headerRules)
        (M.fromList reqHeaders)
  where
    checkRule (This _) = False
    checkRule (That _) = True
    checkRule (These mExpected actual) =
      maybe (const True) (==) mExpected actual

type QueryParams = M.Map T.Text (Maybe T.Text)
type PathArgs = M.Map T.Text T.Text

renderTemplate
  :: PathArgs
  -> QueryParams
  -> Maybe Aeson.Value
  -> Stache.Template
  -> T.Text
renderTemplate pathArgs queryMap mReqJson template =
    Stache.substitute template vars
  where
    vars = M.fromList
      [ ("path" :: T.Text, Aeson.toJSON pathArgs)
      , ("query", Aeson.toJSON queryMap)
      , ("body", fromMaybe Aeson.Null mReqJson)
      ]
